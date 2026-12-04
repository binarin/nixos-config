//! Moving named workspaces to the outputs of a desk, and resizing their
//! columns when they land on an output of a different width.
//!
//! A column moved to an output of a different width goes back to the width
//! it had the last time it was on an output this wide, or else to about the
//! same width in logical pixels, snapped to the nearest preset column width
//! of the new output. Output widths are remembered between runs, so this also
//! covers workspaces niri itself moved when an output went away.

use std::collections::{BTreeMap, HashMap, HashSet};

use anyhow::{Result, anyhow};
use niri_ipc::Workspace;

use crate::layouts::{Layouts, WIDTH_TOLERANCE, proportion_of, snap};
use crate::niri::{DeskAction, Snapshot, connector, description, geometry};
use crate::projects::placement_slot;
use crate::routing::{Role, Screen, Slot};
use crate::state::{Desk, Preferences, SessionState};

/// The connectors of a desk's outputs that are present.
#[derive(Debug, Clone, PartialEq)]
pub struct DeskOutputs {
    pub main: String,
    pub laptop: Option<String>,
    pub third: Option<String>,
}

impl DeskOutputs {
    /// None when the main output is not there.
    pub fn resolve(desk: &Desk, snapshot: &Snapshot) -> Option<DeskOutputs> {
        let main = connector(&snapshot.outputs, &desk.main)?;
        let extra = |name: &Option<String>| {
            name.as_deref()
                .and_then(|name| connector(&snapshot.outputs, name))
                .filter(|conn| *conn != main)
        };
        let laptop = extra(&desk.laptop);
        let third = extra(&desk.third).filter(|conn| Some(conn) != laptop.as_ref());
        Some(DeskOutputs {
            main,
            laptop,
            third,
        })
    }

    pub fn screens(&self, snapshot: &Snapshot) -> Vec<Screen> {
        [
            (Some(&self.main), Role::Main),
            (self.laptop.as_ref(), Role::Laptop),
            (self.third.as_ref(), Role::Third),
        ]
        .into_iter()
        .filter_map(|(conn, role)| {
            let conn = conn?;
            Some(Screen {
                connector: conn.clone(),
                description: description(snapshot.outputs.get(conn)?),
                role,
                shows_empty: snapshot.shows_empty(conn),
            })
        })
        .collect()
    }

    /// Where desk placement puts a named workspace: slot 0 of every project
    /// on the laptop, slot 9 on the third screen, everything else on main;
    /// missing screens mean main. A slot preference of its project for a
    /// screen of this desk wins.
    pub fn placement_target(&self, name: &str, snapshot: &Snapshot, prefs: &Preferences) -> String {
        let Some((project, slot)) = placement_slot(name) else {
            return self.main.clone();
        };
        let preferred = Some(slot)
            .filter(|slot| slot.is_aux())
            .and_then(|slot| prefs.get(project, slot))
            .and_then(|pref| {
                self.screens(snapshot)
                    .into_iter()
                    .find(|s| s.description == pref)
            });
        if let Some(screen) = preferred {
            return screen.connector;
        }
        let role_output = match slot.digit() {
            0 => self.laptop.as_ref(),
            9 => self.third.as_ref(),
            _ => None,
        };
        role_output.unwrap_or(&self.main).clone()
    }
}

/// `set-window-width` proportions for the columns of a workspace moving from
/// `src` to `dst`; records the columns' current proportions in `state`.
pub fn column_resizes(
    ws: &Workspace,
    src: &str,
    dst: &str,
    snapshot: &Snapshot,
    layouts: &Layouts,
    state: &mut SessionState,
) -> Vec<(u64, f64)> {
    let (Some(name), Some(src_width), Some(new_width)) =
        (ws.name.as_ref(), snapshot.width(src), snapshot.width(dst))
    else {
        return vec![];
    };
    let old_width = state.workspaces.get(name).copied().unwrap_or(src_width);
    let (old, new) = (f64::from(old_width), f64::from(new_width));
    if (new - old).abs() <= WIDTH_TOLERANCE * old {
        return vec![];
    }
    let src_settings = layouts.for_output(src, &snapshot.outputs[src]);
    let dst_settings = layouts.for_output(dst, &snapshot.outputs[dst]);

    // One window per column: the top one.
    let mut columns: BTreeMap<usize, (usize, &niri_ipc::Window)> = BTreeMap::new();
    for win in &snapshot.windows {
        if win.workspace_id != Some(ws.id) {
            continue;
        }
        if let Some((column, row)) = win.layout.pos_in_scrolling_layout {
            let top = columns.entry(column).or_insert((row, win));
            if row < top.0 {
                *top = (row, win);
            }
        }
    }

    columns
        .values()
        .map(|(_, win)| {
            // niri keeps proportions when it moves a workspace, so this is
            // also the proportion on the output it was last placed on.
            let p = proportion_of(
                win.layout.tile_size.0,
                f64::from(src_width),
                src_settings.gaps,
            );
            let seen = state.windows.entry(win.id.to_string()).or_default();
            seen.insert(old_width.to_string(), p);
            let new_p = seen
                .get(&new_width.to_string())
                .copied()
                .unwrap_or_else(|| {
                    let px = p * (old - src_settings.gaps) - src_settings.gaps;
                    snap(
                        proportion_of(px, new, dst_settings.gaps),
                        &dst_settings,
                        new,
                    )
                });
            (win.id, new_p)
        })
        .collect()
}

#[derive(Debug, Clone, PartialEq)]
pub struct Placement {
    pub actions: Vec<DeskAction>,
    /// Focus back where it was, after the state is saved.
    pub refocus: Option<DeskAction>,
}

/// Moves every named workspace to its desk output, keeping the declared
/// order with named workspaces first, and resizes the moved columns. Updates
/// `state` to what it is after the actions ran.
pub fn plan_placement(
    desk: &DeskOutputs,
    snapshot: &Snapshot,
    layouts: &Layouts,
    prefs: &Preferences,
    state: &mut SessionState,
) -> Placement {
    // Named workspaces in the order they are declared in config.kdl, which
    // is the order niri gave them their ids.
    let mut named: Vec<(&Workspace, &String)> = snapshot
        .workspaces
        .iter()
        .filter_map(|ws| Some((ws, ws.name.as_ref()?)))
        .collect();
    named.sort_by_key(|(ws, _)| ws.id);
    let targets: HashMap<&str, String> = named
        .iter()
        .map(|(_, name)| (name.as_str(), desk.placement_target(name, snapshot, prefs)))
        .collect();
    let target = |name: &str| targets[name].clone();

    let mut resizes = Vec::new();
    for (ws, name) in &named {
        let Some(src) = ws
            .output
            .as_deref()
            .filter(|s| snapshot.outputs.contains_key(*s))
        else {
            continue;
        };
        resizes.extend(column_resizes(
            ws,
            src,
            &target(name),
            snapshot,
            layouts,
            state,
        ));
    }

    let mut actions = Vec::new();
    for (ws, name) in &named {
        if ws.output.as_deref() != Some(target(name).as_str()) {
            actions.push(DeskAction::MoveWorkspaceToMonitor {
                workspace: name.to_string(),
                output: target(name),
            });
        }
    }
    let mut next_index: HashMap<String, usize> = HashMap::new();
    for (_, name) in &named {
        let index = next_index.entry(target(name)).or_insert(1);
        actions.push(DeskAction::MoveWorkspaceToIndex {
            workspace: name.to_string(),
            index: *index,
        });
        *index += 1;
    }
    for (id, proportion) in resizes {
        actions.push(DeskAction::SetWindowWidth { id, proportion });
    }

    state.workspaces = named
        .iter()
        .filter_map(|(_, name)| Some((name.to_string(), snapshot.width(&target(name))?)))
        .collect();
    state.outputs = Some(geometry(&snapshot.outputs));
    let alive: HashSet<String> = snapshot.windows.iter().map(|w| w.id.to_string()).collect();
    state.windows.retain(|id, _| alive.contains(id));

    let refocus = snapshot
        .focused_workspace()
        .and_then(|focused| match &focused.name {
            Some(name) => Some(DeskAction::FocusWorkspace {
                workspace: name.clone(),
            }),
            None => focused
                .output
                .as_ref()
                .filter(|o| snapshot.outputs.contains_key(*o))
                .map(|o| DeskAction::FocusMonitor { output: o.clone() }),
        });
    Placement { actions, refocus }
}

/// Shows the workspace on `target` and focuses it, resizing its columns if
/// it moves to an output of a different width. Updates `state`.
pub fn plan_summon(
    ws: &Workspace,
    target: &str,
    snapshot: &Snapshot,
    layouts: &Layouts,
    state: &mut SessionState,
) -> Vec<DeskAction> {
    let Some(name) = ws.name.clone() else {
        return vec![];
    };
    let mut actions = Vec::new();
    if let Some(src) = ws.output.as_deref().filter(|src| *src != target) {
        let resizes = if snapshot.outputs.contains_key(src) {
            column_resizes(ws, src, target, snapshot, layouts, state)
        } else {
            vec![]
        };
        actions.push(DeskAction::MoveWorkspaceToMonitor {
            workspace: name.clone(),
            output: target.to_string(),
        });
        for (id, proportion) in resizes {
            actions.push(DeskAction::SetWindowWidth { id, proportion });
        }
        if let Some(width) = snapshot.width(target) {
            state.workspaces.insert(name.clone(), width);
        }
    }
    actions.push(DeskAction::FocusWorkspace { workspace: name });
    actions
}

/// Resizes the columns of a workspace niri moved from `src` to `dst`, as
/// `snapshot` had them before the move. Updates `state`.
pub fn plan_moved(
    ws: &Workspace,
    src: &str,
    dst: &str,
    snapshot: &Snapshot,
    layouts: &Layouts,
    state: &mut SessionState,
) -> Vec<DeskAction> {
    let resizes = column_resizes(ws, src, dst, snapshot, layouts, state);
    if let (Some(name), Some(width)) = (&ws.name, snapshot.width(dst)) {
        state.workspaces.insert(name.clone(), width);
    }
    resizes
        .into_iter()
        .map(|(id, proportion)| DeskAction::SetWindowWidth { id, proportion })
        .collect()
}

/// Creates the workspace `name` on `target` by naming the empty workspace at
/// its bottom. With `focus` it is shown and focused; otherwise only named,
/// for a column to move there.
pub fn plan_create(
    name: &str,
    target: &str,
    snapshot: &Snapshot,
    focus: bool,
) -> Result<Vec<DeskAction>> {
    let bottom = snapshot
        .bottom_workspace(target)
        .filter(|ws| ws.name.is_none() && !snapshot.has_windows(ws))
        .ok_or_else(|| anyhow!("no empty workspace at the bottom of {target}"))?;
    let set_name = DeskAction::SetWorkspaceName {
        id: bottom.id,
        name: name.to_string(),
    };
    if !focus {
        return Ok(vec![set_name]);
    }
    // niri adds a new empty workspace below a named last one only on the
    // focused output.
    Ok(vec![
        DeskAction::FocusMonitor {
            output: target.to_string(),
        },
        set_name,
        DeskAction::FocusWorkspace {
            workspace: name.to_string(),
        },
    ])
}

/// Shows the project's slot on each output in turn, moving its workspace
/// there or creating it; focus ends on the last output.
pub fn plan_switch(
    project: &str,
    targets: &[(String, Slot)],
    snapshot: &Snapshot,
    layouts: &Layouts,
    state: &mut SessionState,
) -> Result<Vec<DeskAction>> {
    let mut actions = Vec::new();
    for (output, slot) in targets {
        let name = slot.workspace_name(project);
        match snapshot.workspace(&name) {
            Some(ws) => actions.extend(plan_summon(ws, output, snapshot, layouts, state)),
            None => actions.extend(plan_create(&name, output, snapshot, true)?),
        }
    }
    Ok(actions)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::niri::tests::{output, window, workspace};

    const DELL: &str = "Invalid Vendor Codename - RTK Display demoset-1";
    const LAPTOP: &str = "LG Display 0x06B1 0x002127A1";
    const PORTABLE: &str = "Unknown Unknown Unknown";

    fn dock_desk() -> Desk {
        Desk {
            main: DELL.into(),
            laptop: Some(LAPTOP.into()),
            third: Some(PORTABLE.into()),
        }
    }

    /// furfur on the dock: Dell 4096 wide, portable 1600, laptop 1440; all
    /// named workspaces still on the Dell, as after docking.
    fn dock_snapshot() -> Snapshot {
        let mut outputs = HashMap::new();
        outputs.insert(
            "DP-3".to_string(),
            output(
                "Invalid Vendor Codename -",
                "RTK Display",
                Some("demoset-1"),
                0,
                0,
                4096,
            ),
        );
        outputs.insert(
            "eDP-1".to_string(),
            output("LG Display", "0x06B1", Some("0x002127A1"), 2128, 1728, 1440),
        );
        outputs.insert(
            "DP-1".to_string(),
            output("Unknown", "Unknown", None, 528, 1728, 1600),
        );
        let names = [
            "home/1", "home/2", "home/3", "home/4", "home/5", "home/6", "home/7", "home/8",
            "home/9", "home/0",
        ];
        let mut workspaces: Vec<Workspace> = names
            .iter()
            .enumerate()
            .map(|(i, name)| workspace(i as u64 + 1, name, "DP-3", i == 0))
            .collect();
        workspaces[0].is_focused = true;
        // An unnamed workspace on the laptop.
        let mut unnamed = workspace(20, "", "eDP-1", true);
        unnamed.name = None;
        workspaces.push(unnamed);
        Snapshot {
            outputs,
            workspaces,
            windows: vec![
                // home/0: a 1/3 column and a 2/3 column on the Dell (gaps 16).
                window(100, 10, 1, 1344.0),
                window(101, 10, 2, (4096.0 - 16.0) * 0.6666 - 16.0),
                // A second window in the first column.
                window(102, 10, 1, 1344.0),
            ],
        }
    }

    fn layouts() -> Layouts {
        Layouts::load(std::path::Path::new("/nonexistent"))
    }

    fn mv(workspace: &str, output: &str) -> DeskAction {
        DeskAction::MoveWorkspaceToMonitor {
            workspace: workspace.into(),
            output: output.into(),
        }
    }

    fn index(workspace: &str, index: usize) -> DeskAction {
        DeskAction::MoveWorkspaceToIndex {
            workspace: workspace.into(),
            index,
        }
    }

    #[test]
    fn resolves_desk_outputs() {
        let snapshot = dock_snapshot();
        let desk = DeskOutputs::resolve(&dock_desk(), &snapshot).unwrap();
        assert_eq!(
            desk,
            DeskOutputs {
                main: "DP-3".into(),
                laptop: Some("eDP-1".into()),
                third: Some("DP-1".into()),
            }
        );
        let laptop_only = Desk {
            main: LAPTOP.into(),
            laptop: None,
            third: None,
        };
        let desk = DeskOutputs::resolve(&laptop_only, &snapshot).unwrap();
        assert_eq!((desk.laptop, desk.third), (None, None));
        let gone = Desk {
            main: "HDMI-A-1".into(),
            laptop: None,
            third: None,
        };
        assert!(DeskOutputs::resolve(&gone, &snapshot).is_none());
    }

    #[test]
    fn placement_targets_as_before() {
        let snapshot = dock_snapshot();
        let prefs = Preferences::default();
        let desk = DeskOutputs::resolve(&dock_desk(), &snapshot).unwrap();
        let t = |name| desk.placement_target(name, &snapshot, &prefs);
        assert_eq!(t("home/0"), "eDP-1");
        assert_eq!(t("home/9"), "DP-1");
        for name in ["home/1", "home/5", "home/6", "home/7", "home/8", "scratch"] {
            assert_eq!(t(name), "DP-3");
        }
        // Without laptop and third everything goes to main.
        let no_extras = DeskOutputs {
            main: "DP-3".into(),
            laptop: None,
            third: None,
        };
        assert_eq!(
            no_extras.placement_target("home/0", &snapshot, &prefs),
            "DP-3"
        );
        assert_eq!(
            no_extras.placement_target("home/9", &snapshot, &prefs),
            "DP-3"
        );
    }

    #[test]
    fn placement_follows_present_preferences() {
        let snapshot = dock_snapshot();
        let mut prefs = Preferences::default();
        prefs.set("home", Slot::parse("7").unwrap(), PORTABLE);
        prefs.set("home", Slot::parse("0").unwrap(), "Some Absent Screen");
        // Preferences only apply to slots 6-0.
        prefs.set("home", Slot::parse("1").unwrap(), PORTABLE);
        let desk = DeskOutputs::resolve(&dock_desk(), &snapshot).unwrap();
        assert_eq!(desk.placement_target("home/7", &snapshot, &prefs), "DP-1");
        assert_eq!(desk.placement_target("home/0", &snapshot, &prefs), "eDP-1");
        assert_eq!(desk.placement_target("home/1", &snapshot, &prefs), "DP-3");
        // Each project has its own preferences; a slot 0 goes to the laptop.
        prefs.set("work", Slot::parse("9").unwrap(), LAPTOP);
        assert_eq!(desk.placement_target("work/7", &snapshot, &prefs), "DP-3");
        assert_eq!(desk.placement_target("work/9", &snapshot, &prefs), "eDP-1");
        assert_eq!(desk.placement_target("work/0", &snapshot, &prefs), "eDP-1");
        assert_eq!(desk.placement_target("work/2", &snapshot, &prefs), "DP-3");
        // Names from before projects are home's slots.
        assert_eq!(desk.placement_target("aux-7", &snapshot, &prefs), "DP-1");
        assert_eq!(desk.placement_target("aux-9", &snapshot, &prefs), "DP-1");
        assert_eq!(desk.placement_target("terminal", &snapshot, &prefs), "DP-3");
    }

    #[test]
    fn switch_moves_or_creates_each_screens_slot() {
        let mut snapshot = dock_snapshot();
        // Empty bottom workspaces: the Dell's after the named ones, the
        // portable's alone.
        snapshot.workspaces[10].idx = 1;
        let mut dell_bottom = workspace(21, "", "DP-3", false);
        dell_bottom.name = None;
        dell_bottom.idx = 11;
        let mut portable_bottom = workspace(22, "", "DP-1", true);
        portable_bottom.name = None;
        snapshot.workspaces.extend([dell_bottom, portable_bottom]);
        let slot = |s| Slot::parse(s).unwrap();
        let targets = vec![
            ("eDP-1".to_string(), slot("0")),
            ("DP-1".to_string(), slot("7")),
            ("DP-3".to_string(), slot("2")),
        ];
        let mut state = SessionState::default();
        // home/0 and home/7 move from the Dell, home/2 is focused there.
        let actions = plan_switch("home", &targets, &snapshot, &layouts(), &mut state).unwrap();
        let mut expected = vec![mv("home/0", "eDP-1")];
        expected.extend(
            actions
                .iter()
                .filter(|a| matches!(a, DeskAction::SetWindowWidth { .. }))
                .cloned(),
        );
        expected.extend([
            DeskAction::FocusWorkspace {
                workspace: "home/0".into(),
            },
            mv("home/7", "DP-1"),
            DeskAction::FocusWorkspace {
                workspace: "home/7".into(),
            },
            DeskAction::FocusWorkspace {
                workspace: "home/2".into(),
            },
        ]);
        assert_eq!(actions, expected);

        // A fresh project: every slot is created on its screen.
        let actions = plan_switch("work", &targets, &snapshot, &layouts(), &mut state).unwrap();
        let create = |output: &str, id, name: &str| {
            vec![
                DeskAction::FocusMonitor {
                    output: output.into(),
                },
                DeskAction::SetWorkspaceName {
                    id,
                    name: name.into(),
                },
                DeskAction::FocusWorkspace {
                    workspace: name.into(),
                },
            ]
        };
        assert_eq!(
            actions,
            [
                create("eDP-1", 20, "work/0"),
                create("DP-1", 22, "work/7"),
                create("DP-3", 21, "work/2"),
            ]
            .concat()
        );
    }

    #[test]
    fn create_names_the_bottom_workspace_of_the_target() {
        let mut snapshot = dock_snapshot();
        // The laptop: home/0 (with windows) on top, then the empty one.
        snapshot.workspaces[9].output = Some("eDP-1".into());
        snapshot.workspaces[10].idx = 2;
        assert_eq!(
            plan_create("work/0", "eDP-1", &snapshot, true).unwrap(),
            vec![
                DeskAction::FocusMonitor {
                    output: "eDP-1".into()
                },
                DeskAction::SetWorkspaceName {
                    id: 20,
                    name: "work/0".into()
                },
                DeskAction::FocusWorkspace {
                    workspace: "work/0".into()
                },
            ]
        );
        assert_eq!(
            plan_create("work/0", "eDP-1", &snapshot, false).unwrap(),
            vec![DeskAction::SetWorkspaceName {
                id: 20,
                name: "work/0".into()
            }]
        );
        // The bottom of the laptop is not empty: no workspace to name.
        snapshot.workspaces[10].idx = 0;
        assert!(plan_create("work/0", "eDP-1", &snapshot, true).is_err());
        assert!(plan_create("work/0", "HDMI-A-1", &snapshot, true).is_err());
    }

    #[test]
    fn plans_dock_placement() {
        let snapshot = dock_snapshot();
        let desk = DeskOutputs::resolve(&dock_desk(), &snapshot).unwrap();
        let mut state = SessionState::default();
        state.windows.insert("999".into(), BTreeMap::new());
        let placement = plan_placement(
            &desk,
            &snapshot,
            &layouts(),
            &Preferences::default(),
            &mut state,
        );

        let mut expected = vec![mv("home/9", "DP-1"), mv("home/0", "eDP-1")];
        for (i, name) in [
            "home/1", "home/2", "home/3", "home/4", "home/5", "home/6", "home/7", "home/8",
        ]
        .iter()
        .enumerate()
        {
            expected.push(index(name, i + 1));
        }
        expected.push(index("home/9", 1));
        expected.push(index("home/0", 1));
        // Default presets (1/3, 1/2, 2/3) and gaps 16 on the laptop: 1344 px
        // is (1344 + 16) / (1440 - 16) = 0.955 of it, snapped to 2/3; the
        // 2704 px column is wider than the laptop, also snapped to 2/3.
        expected.push(DeskAction::SetWindowWidth {
            id: 100,
            proportion: 2.0 / 3.0,
        });
        expected.push(DeskAction::SetWindowWidth {
            id: 101,
            proportion: 2.0 / 3.0,
        });
        assert_eq!(placement.actions, expected);
        assert_eq!(
            placement.refocus,
            Some(DeskAction::FocusWorkspace {
                workspace: "home/1".into()
            })
        );

        assert_eq!(state.workspaces["home/0"], 1440);
        assert_eq!(state.workspaces["home/9"], 1600);
        assert_eq!(state.workspaces["home/1"], 4096);
        assert!(!state.windows.contains_key("999"));
        let seen = &state.windows["100"];
        assert!((seen["4096"] - 1.0 / 3.0).abs() < 1e-9);
        assert_eq!(
            state.outputs.as_ref().unwrap()["eDP-1"],
            (2128, 1728, 1440, 1000, 1.0)
        );
    }

    #[test]
    fn placement_restores_remembered_widths() {
        let snapshot = dock_snapshot();
        let desk = DeskOutputs::resolve(&dock_desk(), &snapshot).unwrap();
        let mut state = SessionState::default();
        state
            .windows
            .insert("100".into(), BTreeMap::from([("1440".to_string(), 0.97)]));
        let placement = plan_placement(
            &desk,
            &snapshot,
            &layouts(),
            &Preferences::default(),
            &mut state,
        );
        assert!(placement.actions.contains(&DeskAction::SetWindowWidth {
            id: 100,
            proportion: 0.97
        }));
    }

    #[test]
    fn small_width_changes_leave_columns_alone() {
        let snapshot = dock_snapshot();
        let ws = snapshot.workspace("home/0").unwrap();
        let mut state = SessionState::default();
        // Last placed on an output 1500 wide; the laptop is 1440, within 5%.
        state.workspaces.insert("home/0".into(), 1500);
        assert!(column_resizes(ws, "DP-3", "eDP-1", &snapshot, &layouts(), &mut state).is_empty());
    }

    #[test]
    fn column_width_math_matches_python() {
        // Dell 4096 (gaps 16) to laptop 1440 (gaps 6, presets 0.5, 0.6666,
        // 0.97), a 1/3 column: 1344 px, which is (1344 + 6) / (1440 - 6) =
        // 0.9414 of the laptop, snapped to 0.97.
        let mut snapshot = dock_snapshot();
        snapshot.windows.truncate(1);
        let ws = snapshot.workspace("home/0").unwrap().clone();
        let layouts = Layouts::from_text(
            r#"output "LG Display 0x06B1 0x002127A1" {
                layout {
                    gaps 6
                    preset-column-widths {
                        proportion 0.5
                        proportion 0.6666
                        proportion 0.97
                    }
                }
            }"#,
        );
        let laptop = snapshot.outputs["eDP-1"].clone();
        assert_eq!(layouts.for_output("eDP-1", &laptop).gaps, 6.0);
        let mut state = SessionState::default();
        let resizes = column_resizes(&ws, "DP-3", "eDP-1", &snapshot, &layouts, &mut state);
        assert_eq!(resizes, vec![(100, 0.97)]);

        // And back: the remembered 1/3 for 4096 wins over the snap.
        let mut back = snapshot.clone();
        back.windows[0].layout.tile_size.0 = (1440.0 - 6.0) * 0.97 - 6.0;
        state.workspaces.insert("home/0".into(), 1440);
        let resizes = column_resizes(&ws, "eDP-1", "DP-3", &back, &layouts, &mut state);
        assert_eq!(resizes.len(), 1);
        assert!((resizes[0].1 - 1.0 / 3.0).abs() < 1e-9);
        assert!((state.windows["100"]["1440"] - 0.97).abs() < 1e-9);
    }

    #[test]
    fn moved_workspace_gets_its_columns_resized() {
        let snapshot = dock_snapshot();
        let ws = snapshot.workspace("home/0").unwrap();
        let mut state = SessionState::default();
        let actions = plan_moved(ws, "DP-3", "eDP-1", &snapshot, &layouts(), &mut state);
        assert_eq!(
            actions,
            vec![
                DeskAction::SetWindowWidth {
                    id: 100,
                    proportion: 2.0 / 3.0,
                },
                DeskAction::SetWindowWidth {
                    id: 101,
                    proportion: 2.0 / 3.0,
                },
            ]
        );
        assert_eq!(state.workspaces["home/0"], 1440);
    }

    #[test]
    fn summon_moves_resizes_and_focuses() {
        let snapshot = dock_snapshot();
        let ws = snapshot.workspace("home/0").unwrap();
        let mut state = SessionState::default();
        let actions = plan_summon(ws, "eDP-1", &snapshot, &layouts(), &mut state);
        assert_eq!(actions[0], mv("home/0", "eDP-1"));
        assert!(matches!(
            actions[1],
            DeskAction::SetWindowWidth { id: 100, .. }
        ));
        assert!(matches!(
            actions[2],
            DeskAction::SetWindowWidth { id: 101, .. }
        ));
        assert_eq!(
            actions[3],
            DeskAction::FocusWorkspace {
                workspace: "home/0".into()
            }
        );
        assert_eq!(state.workspaces["home/0"], 1440);

        // Already there: just focus.
        let actions = plan_summon(ws, "DP-3", &snapshot, &layouts(), &mut state);
        assert_eq!(
            actions,
            vec![DeskAction::FocusWorkspace {
                workspace: "home/0".into()
            }]
        );
    }
}
