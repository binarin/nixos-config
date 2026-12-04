//! Which screen a slot's workspace is shown on when it is summoned.

use std::fmt;

/// A workspace key: `Mod+1`..`Mod+5` are the main screen slots, `Mod+6`..`Mod+0`
/// the slots for the extra screens.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Slot(u8);

impl Slot {
    pub fn parse(s: &str) -> Option<Slot> {
        match s.as_bytes() {
            [d @ b'0'..=b'9'] => Some(Slot(d - b'0')),
            _ => None,
        }
    }

    pub fn new(digit: u8) -> Option<Slot> {
        (digit <= 9).then_some(Slot(digit))
    }

    pub fn digit(self) -> u8 {
        self.0
    }

    /// The slot's workspace in a project: `PROJECT/n`.
    pub fn workspace_name(self, project: &str) -> String {
        format!("{project}/{}", self.0)
    }

    /// Slots 6-0, which go to the extra screens.
    pub fn is_aux(self) -> bool {
        !(1..=5).contains(&self.0)
    }

    /// The extra screen the slot goes to without a preference.
    pub fn default_role(self) -> Role {
        if self.0 == 9 {
            Role::Third
        } else {
            Role::Laptop
        }
    }
}

impl fmt::Display for Slot {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Role {
    Main,
    Laptop,
    Third,
}

/// An output of the current desk that is present.
#[derive(Debug, Clone, PartialEq)]
pub struct Screen {
    pub connector: String,
    pub description: String,
    pub role: Role,
    /// The workspace shown on it has no windows.
    pub shows_empty: bool,
}

#[derive(Debug, Clone)]
pub struct RouteInput<'a> {
    pub slot: Slot,
    /// The desk's screens; exactly one has the main role.
    pub screens: &'a [Screen],
    pub focused_output: Option<&'a str>,
    /// Output description the slot was last explicitly summoned to.
    pub preference: Option<&'a str>,
    /// Output the slot's workspace is on, shown there or not, if it exists.
    pub on_output: Option<&'a str>,
    /// Connectors of the pinned outputs. Slots 6-0 treat a pinned extra
    /// screen as absent: they are not shown on it, and summoning one while
    /// it is focused routes as from main. A pinned main screen is still
    /// main.
    pub pinned: &'a [String],
}

#[derive(Debug, Clone, PartialEq)]
pub struct Decision {
    pub target_output: String,
    /// Output description to remember as the slot's preference.
    pub record_preference: Option<String>,
}

pub fn route(input: &RouteInput) -> Decision {
    let to = |screen: &Screen| Decision {
        target_output: screen.connector.clone(),
        record_preference: None,
    };
    let main = input
        .screens
        .iter()
        .find(|s| s.role == Role::Main)
        .expect("a desk has a main screen");
    let extras: Vec<&Screen> = input
        .screens
        .iter()
        .filter(|s| s.role != Role::Main && !input.pinned.contains(&s.connector))
        .collect();
    if !input.slot.is_aux() || extras.is_empty() {
        return to(main);
    }

    // Already on an extra screen, shown or not: show it there, from anywhere.
    if let Some(current) = extras
        .iter()
        .find(|s| Some(s.connector.as_str()) == input.on_output)
    {
        return to(current);
    }

    // Summoned from an extra screen: show it here, and remember that.
    if let Some(focused) = extras
        .iter()
        .find(|s| Some(s.connector.as_str()) == input.focused_output)
    {
        return Decision {
            target_output: focused.connector.clone(),
            record_preference: Some(focused.description.clone()),
        };
    }

    if let Some(preferred) = extras
        .iter()
        .find(|s| Some(s.description.as_str()) == input.preference)
    {
        return to(preferred);
    }

    let default = extras
        .iter()
        .find(|s| s.role == input.slot.default_role())
        .unwrap_or(&extras[0]);
    if !default.shows_empty
        && let Some(empty) = extras.iter().find(|s| s.shows_empty)
    {
        return to(empty);
    }
    to(default)
}

/// The preference a slot records when it is moved to `output` by hand: the
/// screen's description, if it is an extra screen of the desk that is not
/// pinned.
pub fn moved_preference(
    slot: Slot,
    output: &str,
    screens: &[Screen],
    pinned: &[String],
) -> Option<String> {
    if !slot.is_aux() || pinned.iter().any(|p| p == output) {
        return None;
    }
    screens
        .iter()
        .find(|s| s.role != Role::Main && s.connector == output)
        .map(|s| s.description.clone())
}

#[cfg(test)]
mod tests {
    use super::*;

    const DELL: &str = "Invalid Vendor Codename - RTK Display demoset-1";
    const LAPTOP: &str = "LG Display 0x06B1 0x002127A1";
    const PORTABLE: &str = "Unknown Unknown Unknown";

    fn screen(connector: &str, description: &str, role: Role, shows_empty: bool) -> Screen {
        Screen {
            connector: connector.into(),
            description: description.into(),
            role,
            shows_empty,
        }
    }

    /// furfur's `dock` desk; the extra screens show non-empty workspaces.
    fn dock() -> Vec<Screen> {
        vec![
            screen("DP-3", DELL, Role::Main, false),
            screen("eDP-1", LAPTOP, Role::Laptop, false),
            screen("DP-1", PORTABLE, Role::Third, false),
        ]
    }

    fn slot(s: &str) -> Slot {
        Slot::parse(s).unwrap()
    }

    fn input<'a>(slot_key: &str, screens: &'a [Screen], focused: &'a str) -> RouteInput<'a> {
        RouteInput {
            slot: slot(slot_key),
            screens,
            focused_output: Some(focused),
            preference: None,
            on_output: None,
            pinned: &[],
        }
    }

    fn goes_to(output: &str) -> Decision {
        Decision {
            target_output: output.into(),
            record_preference: None,
        }
    }

    #[test]
    fn slots_name_workspaces() {
        assert_eq!(slot("1").workspace_name("home"), "home/1");
        assert_eq!(slot("0").workspace_name("work"), "work/0");
        assert!(Slot::parse("10").is_none());
        assert!(!slot("3").is_aux());
        assert!(slot("0").is_aux());
    }

    #[test]
    fn aux_0_from_main_goes_to_laptop() {
        let screens = dock();
        assert_eq!(route(&input("0", &screens, "DP-3")), goes_to("eDP-1"));
    }

    #[test]
    fn summoned_from_extra_screen_stays_there_and_is_remembered() {
        let screens = dock();
        assert_eq!(
            route(&input("7", &screens, "DP-1")),
            Decision {
                target_output: "DP-1".into(),
                record_preference: Some(PORTABLE.into()),
            }
        );
    }

    #[test]
    fn recorded_preference_brings_slot_back_from_main() {
        let screens = dock();
        let first = route(&input("7", &screens, "DP-1"));
        let mut later = input("7", &screens, "DP-3");
        later.preference = first.record_preference.as_deref();
        assert_eq!(route(&later), goes_to("DP-1"));
        // Without the preference it would go to the laptop.
        later.preference = None;
        assert_eq!(route(&later), goes_to("eDP-1"));
    }

    #[test]
    fn preference_wins_from_main() {
        let screens = dock();
        let mut i = input("7", &screens, "DP-3");
        i.preference = Some(PORTABLE);
        assert_eq!(route(&i), goes_to("DP-1"));
    }

    #[test]
    fn on_extra_screen_is_not_pulled() {
        let screens = dock();
        // From main, over the preference for the portable.
        let mut i = input("7", &screens, "DP-3");
        i.preference = Some(PORTABLE);
        i.on_output = Some("eDP-1");
        assert_eq!(route(&i), goes_to("eDP-1"));
        // From the other extra screen, recording no preference.
        let mut i = input("7", &screens, "DP-1");
        i.on_output = Some("eDP-1");
        assert_eq!(route(&i), goes_to("eDP-1"));
    }

    #[test]
    fn aux_9_defaults_to_third_then_laptop() {
        let screens = dock();
        assert_eq!(route(&input("9", &screens, "DP-3")), goes_to("DP-1"));
        let no_third = &screens[..2];
        assert_eq!(route(&input("9", no_third, "DP-3")), goes_to("eDP-1"));
    }

    #[test]
    fn busy_default_screen_yields_to_an_empty_one() {
        let mut screens = dock();
        screens[2].shows_empty = true;
        assert_eq!(route(&input("6", &screens, "DP-3")), goes_to("DP-1"));
        let mut screens = dock();
        screens[1].shows_empty = true;
        assert_eq!(route(&input("9", &screens, "DP-3")), goes_to("eDP-1"));
    }

    #[test]
    fn busy_default_screen_is_kept_when_no_other_is_empty() {
        let screens = dock();
        assert_eq!(route(&input("6", &screens, "DP-3")), goes_to("eDP-1"));
        assert_eq!(route(&input("9", &screens, "DP-3")), goes_to("DP-1"));
    }

    #[test]
    fn empty_default_screen_is_used() {
        let mut screens = dock();
        screens[1].shows_empty = true;
        screens[2].shows_empty = true;
        assert_eq!(route(&input("8", &screens, "DP-3")), goes_to("eDP-1"));
    }

    #[test]
    fn preference_for_absent_screen_falls_back_to_defaults() {
        // The `dell` desk: Dell and laptop, no portable.
        let screens = vec![
            screen("DP-3", "Dell Inc. DELL U4025QW J7Q6FP3", Role::Main, false),
            screen("eDP-1", LAPTOP, Role::Laptop, false),
        ];
        let mut i = input("7", &screens, "DP-3");
        i.preference = Some(PORTABLE);
        assert_eq!(route(&i), goes_to("eDP-1"));
    }

    #[test]
    fn no_extra_screens_means_main() {
        let screens = vec![screen("eDP-1", LAPTOP, Role::Main, false)];
        assert_eq!(route(&input("0", &screens, "eDP-1")), goes_to("eDP-1"));
        assert_eq!(route(&input("9", &screens, "eDP-1")), goes_to("eDP-1"));
    }

    #[test]
    fn main_slots_always_go_to_main() {
        let screens = dock();
        for key in ["1", "2", "3", "4", "5"] {
            assert_eq!(route(&input(key, &screens, "DP-1")), goes_to("DP-3"));
            let mut i = input(key, &screens, "eDP-1");
            i.on_output = Some("eDP-1");
            assert_eq!(route(&i), goes_to("DP-3"));
        }
    }

    #[test]
    fn on_extra_screen_without_preference_is_shown_in_place() {
        let mut screens = dock();
        // The portable would win the empty-screen rule otherwise.
        screens[2].shows_empty = true;
        let mut i = input("0", &screens, "DP-3");
        i.on_output = Some("eDP-1");
        assert_eq!(route(&i), goes_to("eDP-1"));
        i.on_output = Some("DP-1");
        assert_eq!(route(&i), goes_to("DP-1"));
    }

    #[test]
    fn on_main_is_not_kept_there() {
        let screens = dock();
        let mut i = input("0", &screens, "DP-3");
        i.on_output = Some("DP-3");
        assert_eq!(route(&i), goes_to("eDP-1"));
    }

    fn pinned(connectors: &[&str]) -> Vec<String> {
        connectors.iter().map(|c| c.to_string()).collect()
    }

    #[test]
    fn pinned_laptop_sends_aux_0_to_the_portable_until_unpinned() {
        let screens = dock();
        let laptop = pinned(&["eDP-1"]);
        let mut i = input("0", &screens, "DP-3");
        i.pinned = &laptop;
        assert_eq!(route(&i), goes_to("DP-1"));
        // Also when it is on the pinned laptop already.
        i.on_output = Some("eDP-1");
        assert_eq!(route(&i), goes_to("DP-1"));
        i.pinned = &[];
        assert_eq!(route(&i), goes_to("eDP-1"));
    }

    #[test]
    fn all_extra_screens_pinned_means_main() {
        let screens = dock();
        let both = pinned(&["eDP-1", "DP-1"]);
        for key in ["6", "9", "0"] {
            let mut i = input(key, &screens, "DP-3");
            i.pinned = &both;
            assert_eq!(route(&i), goes_to("DP-3"));
        }
    }

    #[test]
    fn preference_for_pinned_screen_is_skipped_and_kept() {
        let screens = dock();
        let portable = pinned(&["DP-1"]);
        let mut i = input("7", &screens, "DP-3");
        i.preference = Some(PORTABLE);
        i.pinned = &portable;
        // Not recorded over: the preference is back once unpinned.
        assert_eq!(route(&i), goes_to("eDP-1"));
        i.pinned = &[];
        assert_eq!(route(&i), goes_to("DP-1"));
    }

    #[test]
    fn summoned_from_pinned_screen_routes_as_from_main() {
        let screens = dock();
        let laptop = pinned(&["eDP-1"]);
        let mut i = input("6", &screens, "eDP-1");
        i.pinned = &laptop;
        assert_eq!(route(&i), goes_to("DP-1"));
        i.preference = Some(PORTABLE);
        assert_eq!(route(&i), goes_to("DP-1"));
        let both = pinned(&["eDP-1", "DP-1"]);
        i.pinned = &both;
        assert_eq!(route(&i), goes_to("DP-3"));
    }

    #[test]
    fn pinned_screen_is_not_an_empty_screen_to_yield_to() {
        let mut screens = dock();
        screens[2].shows_empty = true;
        let portable = pinned(&["DP-1"]);
        let mut i = input("6", &screens, "DP-3");
        i.pinned = &portable;
        assert_eq!(route(&i), goes_to("eDP-1"));
    }

    #[test]
    fn moving_a_slot_to_an_extra_screen_prefers_it() {
        let screens = dock();
        assert_eq!(
            moved_preference(slot("7"), "DP-1", &screens, &[]),
            Some(PORTABLE.into())
        );
        assert_eq!(
            moved_preference(slot("0"), "eDP-1", &screens, &[]),
            Some(LAPTOP.into())
        );
        // Not to main, a pinned screen or a screen of no desk; not slots 1-5.
        assert_eq!(moved_preference(slot("7"), "DP-3", &screens, &[]), None);
        assert_eq!(
            moved_preference(slot("7"), "DP-1", &screens, &pinned(&["DP-1"])),
            None
        );
        assert_eq!(moved_preference(slot("7"), "HDMI-A-1", &screens, &[]), None);
        assert_eq!(moved_preference(slot("3"), "DP-1", &screens, &[]), None);
    }

    #[test]
    fn pinned_main_screen_still_takes_main_slots() {
        let screens = dock();
        let main = pinned(&["DP-3"]);
        let mut i = input("1", &screens, "DP-3");
        i.pinned = &main;
        assert_eq!(route(&i), goes_to("DP-3"));
        i.slot = slot("0");
        assert_eq!(route(&i), goes_to("eDP-1"));
    }
}
