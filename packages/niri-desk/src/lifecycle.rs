//! Keeping workspace names in order: the names from before projects become
//! `home/n` in place, and project workspaces are unnamed once they are empty
//! and not shown, so niri removes them.
//!
//! niri unnames a workspace whose declared name left config.kdl on a config
//! reload, and creates newly declared names as empty workspaces. So when
//! config.kdl moves from the old names to `home/n` while the daemon runs, the
//! old workspaces are found by the ids remembered from before the reload, and
//! a freshly declared empty `home/n` gives its name up to them.

use std::collections::{HashMap, HashSet};

use niri_ipc::Workspace;

use crate::niri::{DeskAction, Snapshot};
use crate::projects::{HOME, legacy_slot, parse_workspace_name};
use crate::routing::Slot;

/// The workspaces that carry a name from before projects, by id, with the
/// slot it stood for; kept across niri config reloads that unname them.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct LegacyWorkspaces(HashMap<u64, Slot>);

impl LegacyWorkspaces {
    /// Notes the workspaces named the old way and forgets the ones that are
    /// gone or have got another name.
    pub fn update<'a>(&mut self, workspaces: impl IntoIterator<Item = &'a Workspace>) {
        let mut present = HashSet::new();
        for ws in workspaces {
            if let Some(name) = ws.name.as_deref() {
                match legacy_slot(name) {
                    Some(slot) => self.0.insert(ws.id, slot),
                    None => self.0.remove(&ws.id),
                };
            }
            present.insert(ws.id);
        }
        self.0.retain(|id, _| present.contains(id));
    }

    fn slot(&self, ws: &Workspace) -> Option<Slot> {
        match ws.name.as_deref() {
            Some(name) => legacy_slot(name),
            None => self.0.get(&ws.id).copied(),
        }
    }
}

/// The actions that rename old workspaces to `home/n` and unname empty
/// project workspaces that are not shown. `declared` are the workspace names
/// in config.kdl, lowercased: niri keeps those, so they are left alone.
pub fn plan_reconcile(
    snapshot: &Snapshot,
    legacy: &LegacyWorkspaces,
    declared: &HashSet<String>,
) -> Vec<DeskAction> {
    let has_windows = |ws: &Workspace| {
        snapshot
            .windows
            .iter()
            .any(|w| w.workspace_id == Some(ws.id))
    };
    let idle = |ws: &Workspace| !ws.is_active && !has_windows(ws);
    // niri compares names case-insensitively.
    let mut by_name: HashMap<String, &Workspace> = snapshot
        .workspaces
        .iter()
        .filter_map(|ws| Some((ws.name.as_ref()?.to_lowercase(), ws)))
        .collect();

    let mut workspaces: Vec<&Workspace> = snapshot.workspaces.iter().collect();
    workspaces.sort_by_key(|ws| ws.id);
    let mut actions = Vec::new();
    let mut unnamed: HashSet<u64> = HashSet::new();
    let mut renamed: HashSet<u64> = HashSet::new();

    for ws in &workspaces {
        let Some(slot) = legacy.slot(ws) else {
            continue;
        };
        if idle(ws) {
            if ws.name.is_some() {
                actions.push(DeskAction::UnsetWorkspaceName { id: ws.id });
                unnamed.insert(ws.id);
            }
            continue;
        }
        let name = slot.workspace_name(HOME);
        match by_name.get(&name).copied() {
            Some(holder) if holder.id == ws.id => continue,
            Some(holder) if idle(holder) && !renamed.contains(&holder.id) => {
                actions.push(DeskAction::UnsetWorkspaceName { id: holder.id });
                unnamed.insert(holder.id);
            }
            Some(_) => {
                log::warn!(
                    "workspace {} ({}) keeps its name: {name} is in use",
                    ws.id,
                    ws.name.as_deref().unwrap_or("unnamed")
                );
                continue;
            }
            None => {}
        }
        actions.push(DeskAction::SetWorkspaceName {
            id: ws.id,
            name: name.clone(),
        });
        renamed.insert(ws.id);
        by_name.insert(name, ws);
    }

    for ws in &workspaces {
        let Some(name) = ws.name.as_deref() else {
            continue;
        };
        let touched = unnamed.contains(&ws.id) || renamed.contains(&ws.id);
        if !touched
            && parse_workspace_name(name).is_some()
            && !declared.contains(&name.to_lowercase())
            && idle(ws)
        {
            actions.push(DeskAction::UnsetWorkspaceName { id: ws.id });
        }
    }
    actions
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::niri::tests::{window, workspace};

    fn unnamed(id: u64, output: &str, is_active: bool) -> Workspace {
        let mut ws = workspace(id, "", output, is_active);
        ws.name = None;
        ws
    }

    fn rename(id: u64, name: &str) -> DeskAction {
        DeskAction::SetWorkspaceName {
            id,
            name: name.into(),
        }
    }

    fn unname(id: u64) -> DeskAction {
        DeskAction::UnsetWorkspaceName { id }
    }

    fn declared(names: &[&str]) -> HashSet<String> {
        names.iter().map(|n| n.to_string()).collect()
    }

    /// The old config's workspaces on the dock: terminal shown and empty,
    /// emacs and browser with windows, comms and aux-0 empty and hidden.
    fn before_projects() -> Snapshot {
        Snapshot {
            outputs: HashMap::new(),
            workspaces: vec![
                workspace(1, "terminal", "DP-3", true),
                workspace(2, "emacs", "DP-3", false),
                workspace(4, "browser", "DP-3", false),
                workspace(5, "comms", "DP-3", false),
                workspace(10, "aux-0", "eDP-1", false),
                unnamed(11, "eDP-1", true),
            ],
            windows: vec![window(100, 2, 1, 500.0), window(101, 4, 1, 500.0)],
        }
    }

    #[test]
    fn old_names_become_home_slots_in_place_at_startup() {
        let snapshot = before_projects();
        let mut legacy = LegacyWorkspaces::default();
        legacy.update(&snapshot.workspaces);
        // The old config declares the old names.
        let old_config = declared(&["terminal", "emacs", "browser", "comms", "aux-0"]);
        assert_eq!(
            plan_reconcile(&snapshot, &legacy, &old_config),
            vec![
                rename(1, "home/1"),
                rename(2, "home/2"),
                rename(4, "home/4"),
                unname(5),
                unname(10),
            ]
        );
    }

    #[test]
    fn workspaces_unnamed_by_a_config_reload_get_their_home_names() {
        let mut legacy = LegacyWorkspaces::default();
        legacy.update(&before_projects().workspaces);
        // niri reloaded the new config: it unnamed the old workspaces,
        // dropped the empty hidden ones and created home/2 and home/4 empty.
        let mut snapshot = before_projects();
        snapshot.workspaces = vec![
            workspace(20, "home/2", "DP-3", false),
            workspace(21, "home/4", "DP-3", false),
            unnamed(1, "DP-3", true),
            unnamed(2, "DP-3", false),
            unnamed(4, "DP-3", false),
            unnamed(11, "eDP-1", true),
        ];
        legacy.update(&snapshot.workspaces);
        let new_config = declared(&["home/2", "home/4"]);
        assert_eq!(
            plan_reconcile(&snapshot, &legacy, &new_config),
            vec![
                rename(1, "home/1"),
                unname(20),
                rename(2, "home/2"),
                unname(21),
                rename(4, "home/4"),
            ]
        );
    }

    #[test]
    fn renamed_workspaces_are_forgotten_and_left_alone() {
        let mut legacy = LegacyWorkspaces::default();
        legacy.update(&before_projects().workspaces);
        let mut snapshot = before_projects();
        snapshot.workspaces = vec![
            workspace(1, "home/1", "DP-3", true),
            workspace(2, "home/2", "DP-3", false),
            workspace(4, "home/4", "DP-3", false),
            unnamed(11, "eDP-1", true),
        ];
        legacy.update(&snapshot.workspaces);
        assert_eq!(legacy, LegacyWorkspaces::default());
        assert!(plan_reconcile(&snapshot, &legacy, &declared(&["home/2"])).is_empty());
    }

    #[test]
    fn old_name_recreated_by_a_reload_of_the_old_config_is_dropped() {
        let snapshot = Snapshot {
            outputs: HashMap::new(),
            workspaces: vec![
                workspace(30, "emacs", "DP-3", false),
                workspace(2, "home/2", "DP-3", true),
            ],
            windows: vec![window(100, 2, 1, 500.0)],
        };
        let mut legacy = LegacyWorkspaces::default();
        legacy.update(&snapshot.workspaces);
        assert_eq!(
            plan_reconcile(&snapshot, &legacy, &declared(&["emacs"])),
            vec![unname(30)]
        );
    }

    #[test]
    fn old_workspace_with_windows_keeps_its_name_when_home_slot_is_in_use() {
        let snapshot = Snapshot {
            outputs: HashMap::new(),
            workspaces: vec![
                workspace(2, "emacs", "DP-3", false),
                workspace(40, "home/2", "DP-3", true),
            ],
            windows: vec![window(100, 2, 1, 500.0)],
        };
        let mut legacy = LegacyWorkspaces::default();
        legacy.update(&snapshot.workspaces);
        assert!(plan_reconcile(&snapshot, &legacy, &declared(&[])).is_empty());
    }

    #[test]
    fn empty_project_workspaces_are_unnamed_when_not_shown() {
        let snapshot = Snapshot {
            outputs: HashMap::new(),
            workspaces: vec![
                // Shown: kept.
                workspace(1, "work/1", "DP-3", true),
                // Hidden with a window: kept.
                workspace(2, "work/2", "DP-3", false),
                // Hidden and empty: unnamed.
                workspace(3, "work/3", "DP-3", false),
                workspace(9, "Home/7", "eDP-1", false),
                // Declared in config.kdl: kept.
                workspace(4, "home/4", "DP-3", false),
                // Not a project workspace: kept.
                workspace(5, "scratch", "DP-3", false),
            ],
            windows: vec![window(100, 2, 1, 500.0)],
        };
        assert_eq!(
            plan_reconcile(
                &snapshot,
                &LegacyWorkspaces::default(),
                &declared(&["home/4"])
            ),
            vec![unname(3), unname(9)]
        );
    }
}
