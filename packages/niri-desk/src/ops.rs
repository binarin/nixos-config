//! The operations of the daemon and the client: placing a desk, summoning a
//! slot, moving a column to one and switching projects.

use anyhow::{Result, anyhow};

use crate::layouts::{Layouts, config_path};
use crate::niri::{DeskAction, Snapshot, run_actions};
use crate::placement::{DeskOutputs, plan_create, plan_placement, plan_summon, plan_switch};
use crate::projects::{ProjectMemory, parse_workspace_name};
use crate::routing::{Decision, RouteInput, Slot, route};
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
        visible_on: ws
            .filter(|ws| ws.is_active)
            .and_then(|ws| ws.output.as_deref()),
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
