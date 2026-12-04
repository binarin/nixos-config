//! The operations of the daemon and the client: placing a desk, summoning a
//! slot, moving a column to one, moving a workspace to another monitor and
//! switching projects.

use anyhow::{Result, anyhow};

use crate::layouts::{Layouts, config_path};
use crate::niri::{DeskAction, Direction, Snapshot, run_actions};
use crate::placement::{
    DeskOutputs, plan_create, plan_moved, plan_placement, plan_summon, plan_switch,
};
use crate::projects::{ProjectMemory, parse_workspace_name};
use crate::routing::{Decision, RouteInput, Slot, moved_preference, route};
use crate::state::{Desk, Preferences, SessionState};

/// Places the named workspaces on the desk and records the desk. With
/// `dry_run` only prints the actions and leaves the state alone.
pub fn place_desk(desk: &Desk, snapshot: &Snapshot, dry_run: bool) -> Result<()> {
    let outputs =
        DeskOutputs::resolve(desk, snapshot).ok_or_else(|| anyhow!("no output {}", desk.main))?;
    let mut state = SessionState::load();
    let placement = plan_placement(
        &outputs,
        snapshot,
        &Layouts::load(&config_path()),
        &Preferences::load(),
        &mut state,
    );
    state.desk = Some(desk.clone());
    run_actions(&placement.actions, dry_run)?;
    if !dry_run {
        state.save()?;
    }
    run_actions(placement.refocus.as_slice(), dry_run)
}

/// The present outputs of the desk kanshi last reported.
fn known_desk(state: &SessionState, snapshot: &Snapshot) -> Option<DeskOutputs> {
    state
        .desk
        .as_ref()
        .and_then(|desk| DeskOutputs::resolve(desk, snapshot))
}

/// Without a known desk a slot stays where it is, or is created on the
/// focused output.
fn focus_or_create_here(name: &str, snapshot: &Snapshot) -> Result<()> {
    log::info!("no desk known, {name} in place");
    let focused_output = snapshot
        .focused_workspace()
        .and_then(|ws| ws.output.as_deref());
    let actions = match (snapshot.workspace(name), focused_output) {
        (None, Some(output)) => plan_create(name, output, snapshot, true)?,
        _ => vec![DeskAction::FocusWorkspace {
            workspace: name.to_string(),
        }],
    };
    run_actions(&actions, false)
}

/// Where the slot goes, and the preference to record for it.
fn route_slot(
    project: &str,
    slot: Slot,
    snapshot: &Snapshot,
    desk: &DeskOutputs,
    prefs: &Preferences,
    pinned: &[String],
) -> Decision {
    let ws = snapshot.workspace(&slot.workspace_name(project));
    route(&RouteInput {
        slot,
        screens: &desk.screens(snapshot),
        focused_output: snapshot
            .focused_workspace()
            .and_then(|ws| ws.output.as_deref()),
        preference: prefs.get(project, slot),
        on_output: ws.and_then(|ws| ws.output.as_deref()),
        pinned,
    })
}

/// Shows the project's slot where it belongs and focuses it, creating its
/// workspace there if there is none; `pinned` are the connectors of the
/// pinned outputs.
pub fn summon(project: &str, slot: Slot, snapshot: &Snapshot, pinned: &[String]) -> Result<()> {
    let name = slot.workspace_name(project);
    let mut state = SessionState::load();
    let Some(desk) = known_desk(&state, snapshot) else {
        return focus_or_create_here(&name, snapshot);
    };
    let mut prefs = Preferences::load();
    let decision = route_slot(project, slot, snapshot, &desk, &prefs, pinned);
    log::info!("slot {slot}: {name} to {}", decision.target_output);
    if let Some(description) = &decision.record_preference
        && prefs.set(project, slot, description)
    {
        log::info!("{name} now prefers {description}");
        prefs.save()?;
    }

    let Some(ws) = snapshot.workspace(&name) else {
        return run_actions(
            &plan_create(&name, &decision.target_output, snapshot, true)?,
            false,
        );
    };
    let layouts = Layouts::load(&config_path());
    let actions = plan_summon(ws, &decision.target_output, snapshot, &layouts, &mut state);
    let moved = ws.output.as_deref() != Some(decision.target_output.as_str());
    run_actions(&actions, false)?;
    if moved {
        state.save()?;
    }
    Ok(())
}

/// Moves the focused column to the project's slot, creating its workspace
/// where the slot would be shown if there is none. Records no preference.
pub fn move_column(
    project: &str,
    slot: Slot,
    snapshot: &Snapshot,
    pinned: &[String],
) -> Result<()> {
    let name = slot.workspace_name(project);
    if !snapshot.windows.iter().any(|w| w.is_focused) {
        return Ok(());
    }
    let mut actions = Vec::new();
    if snapshot.workspace(&name).is_none() {
        let target = match known_desk(&SessionState::load(), snapshot) {
            Some(desk) => {
                route_slot(project, slot, snapshot, &desk, &Preferences::load(), pinned)
                    .target_output
            }
            None => snapshot
                .focused_workspace()
                .and_then(|ws| ws.output.clone())
                .ok_or_else(|| anyhow!("no focused output"))?,
        };
        actions.extend(plan_create(&name, &target, snapshot, false)?);
    }
    actions.push(DeskAction::MoveColumnToWorkspace { workspace: name });
    run_actions(&actions, false)
}

/// Moves the focused workspace to the neighbouring monitor and resizes its
/// columns for the new width. A slot 6-0 moved to an extra screen of the
/// desk that is not pinned now prefers that screen.
pub fn move_workspace(direction: Direction, before: &Snapshot, pinned: &[String]) -> Result<()> {
    let ws = before
        .focused_workspace()
        .ok_or_else(|| anyhow!("no focused workspace"))?;
    DeskAction::MoveFocusedWorkspace { direction }.run()?;
    let after = Snapshot::query()?;
    let dst = after
        .workspaces
        .iter()
        .find(|w| w.id == ws.id)
        .and_then(|w| w.output.clone());
    let (Some(src), Some(dst)) = (ws.output.as_deref(), dst) else {
        return Ok(());
    };
    if src == dst {
        return Ok(());
    }

    let mut state = SessionState::load();
    let layouts = Layouts::load(&config_path());
    run_actions(
        &plan_moved(ws, src, &dst, before, &layouts, &mut state),
        false,
    )?;
    state.save()?;

    let (Some(desk), Some((project, slot))) = (
        known_desk(&state, &after),
        ws.name.as_deref().and_then(parse_workspace_name),
    ) else {
        return Ok(());
    };
    let mut prefs = Preferences::load();
    if let Some(description) = moved_preference(slot, &dst, &desk.screens(&after), pinned)
        && prefs.set(project, slot, &description)
    {
        log::info!("{project}/{slot} now prefers {description}");
        prefs.save()?;
    }
    Ok(())
}

/// Shows the project on every non-pinned screen: the slots it last showed
/// there, the extra screens first and main last.
pub fn switch_project(
    project: &str,
    memory: &ProjectMemory,
    snapshot: &Snapshot,
    pinned: &[String],
) -> Result<()> {
    let mut state = SessionState::load();
    let prefs = Preferences::load();
    let Some(desk) = known_desk(&state, snapshot) else {
        let slot = memory.last_main_slot(project);
        return focus_or_create_here(&slot.workspace_name(project), snapshot);
    };
    let shown_on_pinned: Vec<Slot> = snapshot
        .workspaces
        .iter()
        .filter(|ws| ws.is_active && ws.output.as_ref().is_some_and(|o| pinned.contains(o)))
        .filter_map(|ws| parse_workspace_name(ws.name.as_deref()?))
        .filter(|(p, _)| *p == project)
        .map(|(_, slot)| slot)
        .collect();
    let targets = memory.switch_targets(
        project,
        &desk.screens(snapshot),
        pinned,
        &prefs,
        &shown_on_pinned,
    );
    log::info!("project {project}: {targets:?}");
    let layouts = Layouts::load(&config_path());
    let actions = plan_switch(project, &targets, snapshot, &layouts, &mut state)?;
    run_actions(&actions, false)?;
    state.save()
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use super::*;
    use crate::niri::tests::{output, workspace};

    const DELL: &str = "Invalid Vendor Codename - RTK Display demoset-1";
    const LAPTOP: &str = "LG Display 0x06B1 0x002127A1";
    const PORTABLE: &str = "Unknown Unknown Unknown";

    /// furfur on the dock: home/1 focused on the Dell, the laptop showing
    /// home/0 with home/7 hidden below it, the portable showing home/9.
    fn dock() -> (Snapshot, DeskOutputs) {
        let outputs = HashMap::from([
            (
                "DP-3".to_string(),
                output(
                    "Invalid Vendor Codename -",
                    "RTK Display",
                    Some("demoset-1"),
                    0,
                    0,
                    4096,
                ),
            ),
            (
                "eDP-1".to_string(),
                output("LG Display", "0x06B1", Some("0x002127A1"), 2128, 1728, 1440),
            ),
            (
                "DP-1".to_string(),
                output("Unknown", "Unknown", None, 528, 1728, 1600),
            ),
        ]);
        let mut focused = workspace(1, "home/1", "DP-3", true);
        focused.is_focused = true;
        let snapshot = Snapshot {
            outputs,
            workspaces: vec![
                focused,
                workspace(2, "home/0", "eDP-1", true),
                workspace(3, "home/7", "eDP-1", false),
                workspace(4, "home/9", "DP-1", true),
            ],
            windows: vec![],
        };
        let desk = Desk {
            main: DELL.into(),
            laptop: Some(LAPTOP.into()),
            third: Some(PORTABLE.into()),
        };
        let outputs = DeskOutputs::resolve(&desk, &snapshot).unwrap();
        (snapshot, outputs)
    }

    #[test]
    fn slot_hidden_on_an_extra_screen_is_shown_there() {
        let (mut snapshot, desk) = dock();
        let slot = Slot::parse("7").unwrap();
        let mut prefs = Preferences::default();
        prefs.set("home", slot, PORTABLE);
        let decision = route_slot("home", slot, &snapshot, &desk, &prefs, &[]);
        assert_eq!(decision.target_output, "eDP-1");
        assert_eq!(decision.record_preference, None);

        // Summoned from the portable: still not pulled over.
        snapshot.workspaces[0].is_focused = false;
        snapshot.workspaces[3].is_focused = true;
        let decision = route_slot("home", slot, &snapshot, &desk, &prefs, &[]);
        assert_eq!(decision.target_output, "eDP-1");
        assert_eq!(decision.record_preference, None);

        // On a pinned laptop it goes by the preference.
        let pinned = ["eDP-1".to_string()];
        let decision = route_slot("home", slot, &snapshot, &desk, &prefs, &pinned);
        assert_eq!(decision.target_output, "DP-1");
    }
}
