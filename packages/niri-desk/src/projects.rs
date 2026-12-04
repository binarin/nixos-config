//! Projects: every slot exists once per project as the workspace
//! `PROJECT/n`; `Mod+F1..F12` switch the current project, which the slot keys
//! act on. `home` is on F1 and is the project without the daemon.

use std::collections::{BTreeMap, HashMap};

use anyhow::{Result, bail};
use niri_ipc::Workspace;
use serde_json::{Value, json};

use crate::niri::{Snapshot, description};
use crate::routing::{Role, Screen, Slot};
use crate::state::Preferences;

/// The project on `Mod+F1`, and the one the keys use without the daemon.
pub const HOME: &str = "home";

/// Function keys there are for projects.
const PROJECT_KEYS: usize = 12;

/// Slots main shows on a project switch, the last-used one first.
const MAIN_SLOTS: [u8; 5] = [1, 2, 3, 4, 5];

/// Order in which a project switch picks a slot for an extra screen with no
/// slot of the project shown on it before: 0 is the laptop's and 9 the third
/// screen's, as desk placement puts them.
const EXTRA_SLOTS: [u8; 5] = [0, 9, 6, 7, 8];

/// The workspace names before projects, slots 1-5 and 6-0, all of them now
/// `home`'s.
const LEGACY_NAMES: [(&str, u8); 10] = [
    ("terminal", 1),
    ("emacs", 2),
    ("misc", 3),
    ("browser", 4),
    ("comms", 5),
    ("aux-6", 6),
    ("aux-7", 7),
    ("aux-8", 8),
    ("aux-9", 9),
    ("aux-0", 0),
];

/// The project and slot of a `PROJECT/n` workspace name.
pub fn parse_workspace_name(name: &str) -> Option<(&str, Slot)> {
    let (project, slot) = name.rsplit_once('/')?;
    if !is_project_name(project) {
        return None;
    }
    Some((project, Slot::parse(slot)?))
}

/// The `home` slot of a workspace name from before projects.
pub fn legacy_slot(name: &str) -> Option<Slot> {
    LEGACY_NAMES
        .iter()
        .find(|(legacy, _)| *legacy == name)
        .and_then(|(_, n)| Slot::new(*n))
}

/// The slot desk placement treats a named workspace as: its own, or for a
/// name from before projects, `home`'s.
pub fn placement_slot(name: &str) -> Option<(&str, Slot)> {
    parse_workspace_name(name).or_else(|| Some((HOME, legacy_slot(name)?)))
}

fn is_project_name(name: &str) -> bool {
    !name.is_empty() && !name.contains('/') && !name.contains(char::is_whitespace)
}

fn slot(n: u8) -> Slot {
    Slot::new(n).expect("a digit")
}

/// The projects by function key: the first is on F1 and is `home`.
#[derive(Debug, Clone, PartialEq)]
pub struct ProjectList(Vec<String>);

impl ProjectList {
    pub fn new(names: Vec<String>) -> Result<ProjectList> {
        if names.first().map(String::as_str) != Some(HOME) {
            bail!("the first project, on F1, must be {HOME}");
        }
        if names.len() > PROJECT_KEYS {
            bail!("{} projects for {PROJECT_KEYS} function keys", names.len());
        }
        for (i, name) in names.iter().enumerate() {
            if !is_project_name(name) {
                bail!("not a project name: {name:?}");
            }
            if names[..i].contains(name) {
                bail!("project {name} is listed twice");
            }
        }
        Ok(ProjectList(names))
    }

    /// The project on `F<key>`.
    pub fn by_key(&self, key: u8) -> Option<&str> {
        let index = usize::from(key).checked_sub(1)?;
        self.0.get(index).map(String::as_str)
    }

    pub fn key_of(&self, project: &str) -> Option<u8> {
        let index = self.0.iter().position(|p| p == project)?;
        u8::try_from(index + 1).ok()
    }

    pub fn contains(&self, project: &str) -> bool {
        self.0.iter().any(|p| p == project)
    }
}

/// The current project and the slots each project last showed, kept by the
/// daemon in memory.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct ProjectMemory {
    /// None until set by a switch or taken from the focused workspace.
    current: Option<String>,
    /// The last slot of 1-5 shown, per project.
    last_main: HashMap<String, Slot>,
    /// The last slot of 6-0 shown on each screen, by output description, per
    /// project. A slot is on one screen only.
    last_extra: HashMap<String, BTreeMap<String, Slot>>,
}

impl ProjectMemory {
    pub fn current(&self) -> &str {
        self.current.as_deref().unwrap_or(HOME)
    }

    /// Returns whether this changed the current project.
    pub fn set_current(&mut self, project: &str) -> bool {
        let changed = self.current.as_deref() != Some(project);
        self.current = Some(project.to_string());
        changed
    }

    /// Takes the current project from the focused workspace when none is
    /// set yet, as after a daemon restart: `home` unless the focused
    /// workspace belongs to a listed project. Returns whether this set it.
    pub fn adopt_focused(&mut self, snapshot: &Snapshot, list: &ProjectList) -> bool {
        if self.current.is_some() {
            return false;
        }
        let focused = snapshot
            .focused_workspace()
            .and_then(|ws| parse_workspace_name(ws.name.as_deref()?))
            .map(|(project, _)| project)
            .filter(|project| list.contains(project));
        self.set_current(focused.unwrap_or(HOME))
    }

    /// Remembers the project slots shown on the outputs; the focused
    /// workspace last, so that its slot counts as the last-used one.
    pub fn record_snapshot(&mut self, snapshot: &Snapshot) {
        let mut shown: Vec<&Workspace> = snapshot
            .workspaces
            .iter()
            .filter(|ws| ws.is_active)
            .collect();
        shown.sort_by_key(|ws| ws.is_focused);
        for ws in shown {
            let Some((project, slot)) = ws.name.as_deref().and_then(parse_workspace_name) else {
                continue;
            };
            if let Some(output) = ws.output.as_ref().and_then(|o| snapshot.outputs.get(o)) {
                self.record_shown(project, slot, &description(output));
            }
        }
    }

    /// Remembers that the project's slot is shown on the output with this
    /// description.
    pub fn record_shown(&mut self, project: &str, slot: Slot, description: &str) {
        if slot.is_aux() {
            let screens = self.last_extra.entry(project.to_string()).or_default();
            screens.retain(|_, s| *s != slot);
            screens.insert(description.to_string(), slot);
        } else {
            self.last_main.insert(project.to_string(), slot);
        }
    }

    /// The slot of 1-5 the project showed last.
    pub fn last_main_slot(&self, project: &str) -> Slot {
        self.last_main.get(project).copied().unwrap_or(slot(1))
    }

    /// Which slot of the project each non-pinned screen shows after a switch
    /// to it, as (connector, slot): the extra screens first, main last.
    /// `shown_on_pinned` are the project's slots that pinned screens show,
    /// which stay there.
    pub fn switch_targets(
        &self,
        project: &str,
        screens: &[Screen],
        pinned: &[String],
        prefs: &Preferences,
        shown_on_pinned: &[Slot],
    ) -> Vec<(String, Slot)> {
        let free = |screen: &&Screen| !pinned.contains(&screen.connector);
        let extras: Vec<&Screen> = screens
            .iter()
            .filter(|s| s.role != Role::Main)
            .filter(free)
            .collect();
        let mut taken: Vec<Slot> = shown_on_pinned.to_vec();
        let mut targets = Vec::new();
        let last_extra = self.last_extra.get(project);
        for screen in &extras {
            let last = last_extra
                .and_then(|screens| screens.get(&screen.description).copied())
                .filter(|s| !taken.contains(s));
            let slot =
                last.unwrap_or_else(|| first_extra_slot(project, screen, &extras, prefs, &taken));
            taken.push(slot);
            targets.push((screen.connector.clone(), slot));
        }
        if let Some(main) = screens.iter().filter(free).find(|s| s.role == Role::Main) {
            let slot = std::iter::once(self.last_main_slot(project))
                .chain(MAIN_SLOTS.map(slot))
                .find(|s| !taken.contains(s))
                .unwrap_or(slot(1));
            targets.push((main.connector.clone(), slot));
        }
        targets
    }
}

/// The slot an extra screen shows of a project that showed nothing there
/// yet: one that prefers this screen, else one that goes here by default and
/// prefers no other present screen, else any free one.
fn first_extra_slot(
    project: &str,
    screen: &Screen,
    extras: &[&Screen],
    prefs: &Preferences,
    taken: &[Slot],
) -> Slot {
    let free: Vec<Slot> = EXTRA_SLOTS
        .map(slot)
        .into_iter()
        .filter(|s| !taken.contains(s))
        .collect();
    let prefers = |s: &Slot| prefs.get(project, *s);
    let unclaimed =
        |s: &&Slot| prefers(s).is_none_or(|pref| !extras.iter().any(|e| e.description == pref));
    free.iter()
        .find(|s| prefers(s) == Some(screen.description.as_str()))
        .or_else(|| {
            free.iter()
                .filter(unclaimed)
                .find(|s| s.default_role() == screen.role)
        })
        .or_else(|| free.iter().find(unclaimed))
        .or_else(|| free.first())
        .copied()
        .unwrap_or(slot(EXTRA_SLOTS[0]))
}

/// A waybar custom module's JSON for the current project; empty without a
/// daemon.
pub fn waybar_status(project: Option<&str>, key: Option<u8>) -> Value {
    let Some(project) = project else {
        return json!({ "text": "" });
    };
    let tooltip = match key {
        Some(key) => format!("project {project} (Mod+F{key})"),
        None => format!("project {project}"),
    };
    json!({
        "text": project,
        "tooltip": tooltip,
        "class": "project",
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::niri::tests::{output, workspace};

    const DELL: &str = "Invalid Vendor Codename - RTK Display demoset-1";
    const LAPTOP: &str = "LG Display 0x06B1 0x002127A1";
    const PORTABLE: &str = "Unknown Unknown Unknown";

    fn screen(connector: &str, description: &str, role: Role) -> Screen {
        Screen {
            connector: connector.into(),
            description: description.into(),
            role,
            shows_empty: false,
        }
    }

    fn dock() -> Vec<Screen> {
        vec![
            screen("DP-3", DELL, Role::Main),
            screen("eDP-1", LAPTOP, Role::Laptop),
            screen("DP-1", PORTABLE, Role::Third),
        ]
    }

    fn laptop() -> Vec<Screen> {
        vec![screen("eDP-1", LAPTOP, Role::Main)]
    }

    fn targets(list: &[(&str, u8)]) -> Vec<(String, Slot)> {
        list.iter()
            .map(|(c, n)| (c.to_string(), slot(*n)))
            .collect()
    }

    #[test]
    fn workspace_names_are_project_slash_slot() {
        assert_eq!(parse_workspace_name("home/1"), Some(("home", slot(1))));
        assert_eq!(parse_workspace_name("work/0"), Some(("work", slot(0))));
        for name in ["home", "home/", "home/10", "/1", "a b/1", "terminal"] {
            assert_eq!(parse_workspace_name(name), None, "{name}");
        }
    }

    #[test]
    fn old_names_map_to_home_slots() {
        let expected = [
            ("terminal", "home/1"),
            ("emacs", "home/2"),
            ("misc", "home/3"),
            ("browser", "home/4"),
            ("comms", "home/5"),
            ("aux-6", "home/6"),
            ("aux-7", "home/7"),
            ("aux-8", "home/8"),
            ("aux-9", "home/9"),
            ("aux-0", "home/0"),
        ];
        for (old, new) in expected {
            assert_eq!(legacy_slot(old).unwrap().workspace_name(HOME), new);
            assert_eq!(placement_slot(old), Some((HOME, legacy_slot(old).unwrap())));
        }
        assert_eq!(legacy_slot("home/1"), None);
        assert_eq!(placement_slot("work/7"), Some(("work", slot(7))));
        assert_eq!(placement_slot("scratch"), None);
    }

    #[test]
    fn project_list_is_by_function_key_with_home_first() {
        let list = ProjectList::new(vec!["home".into(), "work".into()]).unwrap();
        assert_eq!(list.by_key(1), Some("home"));
        assert_eq!(list.by_key(2), Some("work"));
        assert_eq!(list.by_key(3), None);
        assert_eq!(list.by_key(0), None);
        assert_eq!(list.key_of("work"), Some(2));
        assert!(list.contains("home") && !list.contains("other"));
        assert!(ProjectList::new(vec!["work".into()]).is_err());
        assert!(ProjectList::new(vec![]).is_err());
        assert!(ProjectList::new(vec!["home".into(), "a/b".into()]).is_err());
        assert!(ProjectList::new(vec!["home".into(), "home".into()]).is_err());
        assert!(ProjectList::new(vec!["home".into(); 13]).is_err());
    }

    #[test]
    fn current_project_is_home_until_set() {
        let mut memory = ProjectMemory::default();
        assert_eq!(memory.current(), "home");
        assert!(memory.set_current("work"));
        assert!(!memory.set_current("work"));
        assert_eq!(memory.current(), "work");
    }

    #[test]
    fn first_switch_shows_default_slots() {
        let memory = ProjectMemory::default();
        let prefs = Preferences::default();
        assert_eq!(
            memory.switch_targets("work", &dock(), &[], &prefs, &[]),
            targets(&[("eDP-1", 0), ("DP-1", 9), ("DP-3", 1)])
        );
        assert_eq!(
            memory.switch_targets("work", &laptop(), &[], &prefs, &[]),
            targets(&[("eDP-1", 1)])
        );
    }

    #[test]
    fn first_switch_follows_the_projects_preferences() {
        let memory = ProjectMemory::default();
        let mut prefs = Preferences::default();
        prefs.set("work", slot(7), PORTABLE);
        prefs.set("work", slot(0), PORTABLE);
        // Another project's preference does not count.
        prefs.set("home", slot(6), LAPTOP);
        // 0 and 7 prefer the portable; the laptop gets the first slot that
        // goes there by default and prefers no other screen: 6.
        assert_eq!(
            memory.switch_targets("work", &dock(), &[], &prefs, &[]),
            targets(&[("eDP-1", 6), ("DP-1", 0), ("DP-3", 1)])
        );
    }

    #[test]
    fn switching_back_returns_to_the_same_slots() {
        let mut memory = ProjectMemory::default();
        let prefs = Preferences::default();
        memory.record_shown("home", slot(3), DELL);
        memory.record_shown("home", slot(7), LAPTOP);
        memory.record_shown("home", slot(8), PORTABLE);
        memory.record_shown("work", slot(2), DELL);
        memory.record_shown("work", slot(6), PORTABLE);
        assert_eq!(
            memory.switch_targets("home", &dock(), &[], &prefs, &[]),
            targets(&[("eDP-1", 7), ("DP-1", 8), ("DP-3", 3)])
        );
        assert_eq!(
            memory.switch_targets("work", &dock(), &[], &prefs, &[]),
            targets(&[("eDP-1", 0), ("DP-1", 6), ("DP-3", 2)])
        );
        // On the laptop desk only main switches, to the same main slot.
        assert_eq!(
            memory.switch_targets("home", &laptop(), &[], &prefs, &[]),
            targets(&[("eDP-1", 3)])
        );
    }

    #[test]
    fn a_slot_shown_on_another_screen_moves_its_record() {
        let mut memory = ProjectMemory::default();
        memory.record_shown("home", slot(7), LAPTOP);
        memory.record_shown("home", slot(7), PORTABLE);
        assert_eq!(
            memory.switch_targets("home", &dock(), &[], &Preferences::default(), &[]),
            targets(&[("eDP-1", 0), ("DP-1", 7), ("DP-3", 1)])
        );
    }

    #[test]
    fn switch_skips_pinned_screens_and_their_slots() {
        let mut memory = ProjectMemory::default();
        memory.record_shown("home", slot(0), LAPTOP);
        memory.record_shown("home", slot(9), PORTABLE);
        memory.record_shown("home", slot(2), DELL);
        let prefs = Preferences::default();
        let laptop_pinned = vec!["eDP-1".to_string()];
        assert_eq!(
            memory.switch_targets("home", &dock(), &laptop_pinned, &prefs, &[]),
            targets(&[("DP-1", 9), ("DP-3", 2)])
        );
        // The pinned laptop shows home/9: the portable takes the first free
        // one.
        assert_eq!(
            memory.switch_targets("home", &dock(), &laptop_pinned, &prefs, &[slot(9)]),
            targets(&[("DP-1", 0), ("DP-3", 2)])
        );
        // A pinned main is left alone too; so is main's slot on a pinned
        // screen.
        let main_pinned = vec!["DP-3".to_string()];
        assert_eq!(
            memory.switch_targets("home", &dock(), &main_pinned, &prefs, &[]),
            targets(&[("eDP-1", 0), ("DP-1", 9)])
        );
        assert_eq!(
            memory.switch_targets("home", &laptop(), &[], &prefs, &[slot(2)]),
            targets(&[("eDP-1", 1)])
        );
    }

    #[test]
    fn current_project_after_a_restart_is_the_focused_workspaces() {
        let list = ProjectList::new(vec!["home".into(), "work".into()]).unwrap();
        let mut ws = workspace(1, "work/3", "DP-3", true);
        ws.is_focused = true;
        let mut snapshot = Snapshot {
            workspaces: vec![ws],
            ..Snapshot::default()
        };
        let mut memory = ProjectMemory::default();
        assert!(memory.adopt_focused(&snapshot, &list));
        assert_eq!(memory.current(), "work");
        // Only once.
        snapshot.workspaces[0].name = Some("home/3".into());
        assert!(!memory.adopt_focused(&snapshot, &list));
        assert_eq!(memory.current(), "work");
        // An unlisted project's workspace means home.
        snapshot.workspaces[0].name = Some("gone/3".into());
        let mut memory = ProjectMemory::default();
        assert!(memory.adopt_focused(&snapshot, &list));
        assert_eq!(memory.current(), "home");
    }

    #[test]
    fn shown_slots_are_recorded_with_the_focused_one_last() {
        let mut snapshot = Snapshot::default();
        snapshot.outputs.insert(
            "DP-3".into(),
            output(
                "Invalid Vendor Codename -",
                "RTK Display",
                Some("demoset-1"),
                0,
                0,
                4096,
            ),
        );
        snapshot.outputs.insert(
            "eDP-1".into(),
            output("LG Display", "0x06B1", Some("0x002127A1"), 0, 0, 1440),
        );
        let mut main = workspace(1, "home/2", "DP-3", true);
        main.is_focused = true;
        snapshot.workspaces = vec![
            main,
            // A slot of 1-5 shown elsewhere, not focused: main's wins.
            workspace(2, "home/4", "eDP-1", true),
            workspace(3, "home/7", "eDP-1", false),
            workspace(4, "work/0", "DP-1", true),
        ];
        let mut memory = ProjectMemory::default();
        memory.record_snapshot(&snapshot);
        assert_eq!(memory.last_main_slot("home"), slot(2));
        assert_eq!(memory.last_main_slot("work"), slot(1));
        // work/0 is on an output that is gone: not recorded.
        assert!(!memory.last_extra.contains_key("work"));
    }

    #[test]
    fn waybar_shows_the_current_project() {
        assert_eq!(
            waybar_status(Some("work"), Some(2)),
            json!({
                "text": "work",
                "tooltip": "project work (Mod+F2)",
                "class": "project",
            })
        );
        assert_eq!(waybar_status(None, None), json!({ "text": "" }));
    }
}
