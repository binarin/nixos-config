//! The operations both the daemon and the client run: placing a desk and
//! summoning a slot.

use anyhow::{Result, anyhow};

use crate::layouts::{Layouts, config_path};
use crate::niri::{DeskAction, Snapshot, run_actions};
use crate::placement::{DeskOutputs, plan_placement, plan_summon};
use crate::routing::{RouteInput, Slot, route};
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

/// Shows the slot's workspace where it belongs and focuses it; `pinned` are
/// the connectors of the pinned outputs.
pub fn summon(slot: Slot, snapshot: &Snapshot, pinned: &[String]) -> Result<()> {
    let name = slot.workspace_name();
    let focus_only = || {
        run_actions(
            &[DeskAction::FocusWorkspace {
                workspace: name.into(),
            }],
            false,
        )
    };
    let Some(ws) = snapshot.workspace(name) else {
        return focus_only();
    };
    let mut state = SessionState::load();
    let Some(desk) = state
        .desk
        .as_ref()
        .and_then(|desk| DeskOutputs::resolve(desk, snapshot))
    else {
        log::info!("no desk known, focusing {name} in place");
        return focus_only();
    };

    let screens = desk.screens(snapshot);
    let mut prefs = Preferences::load();
    let focused_output = snapshot
        .focused_workspace()
        .and_then(|ws| ws.output.as_deref());
    let visible_on = ws.output.as_deref().filter(|_| ws.is_active);
    let decision = route(&RouteInput {
        slot,
        screens: &screens,
        focused_output,
        preference: prefs.get(slot),
        visible_on,
        pinned,
    });
    log::info!("slot {slot}: {name} to {}", decision.target_output);
    if let Some(description) = &decision.record_preference
        && prefs.set(slot, description)
    {
        log::info!("slot {slot} now prefers {description}");
        prefs.save()?;
    }

    let layouts = Layouts::load(&config_path());
    let actions = plan_summon(ws, &decision.target_output, snapshot, &layouts, &mut state);
    let moved = ws.output.as_deref() != Some(decision.target_output.as_str());
    run_actions(&actions, false)?;
    if moved {
        state.save()?;
    }
    Ok(())
}
