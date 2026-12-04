//! The layout switch key: Ctrl+Backslash switches the keyboard layout,
//! except while Emacs is focused, which gets the key itself. The binding
//! lives in a file that config.kdl includes; niri's config watcher reloads
//! it when the daemon rewrites the file.

use std::path::PathBuf;

use anyhow::{Context, Result};
use niri_ipc::Window;

const LAYOUT_SWITCH_BINDS: &str = "binds {\n    Ctrl+Backslash { switch-layout \"next\"; }\n}\n";

/// The dynamic binds for the focused window's app id: the layout switch
/// binding unless Emacs is focused.
pub fn dynamic_binds(focused_app_id: Option<&str>) -> &'static str {
    match focused_app_id {
        Some(app_id) if app_id.eq_ignore_ascii_case("emacs") => "",
        _ => LAYOUT_SWITCH_BINDS,
    }
}

/// App id of the focused window, if any.
pub fn focused_app_id<'a>(windows: impl IntoIterator<Item = &'a Window>) -> Option<&'a str> {
    windows
        .into_iter()
        .find(|w| w.is_focused)
        .and_then(|w| w.app_id.as_deref())
}

/// The file config.kdl includes the dynamic binds from.
pub struct DynamicBindsFile {
    path: PathBuf,
    /// The binds last written or found in the file.
    content: Option<&'static str>,
}

impl DynamicBindsFile {
    pub fn new(path: PathBuf) -> Self {
        DynamicBindsFile {
            path,
            content: None,
        }
    }

    /// Writes the binds unless the file already has them: every write makes
    /// niri reload its config. A failed write is retried on the next change.
    pub fn update(&mut self, binds: &'static str) -> Result<()> {
        if self.content == Some(binds) {
            return Ok(());
        }
        self.content = Some(binds);
        if std::fs::read_to_string(&self.path).ok().as_deref() == Some(binds) {
            return Ok(());
        }
        log::debug!(
            "{} the layout switch binding in {}",
            if binds.is_empty() {
                "removing"
            } else {
                "adding"
            },
            self.path.display()
        );
        std::fs::write(&self.path, binds)
            .with_context(|| format!("writing {}", self.path.display()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::niri::tests::window;

    fn app_window(id: u64, app_id: &str, is_focused: bool) -> Window {
        Window {
            app_id: Some(app_id.into()),
            is_focused,
            ..window(id, 1, 1, 100.0)
        }
    }

    #[test]
    fn emacs_gets_the_key() {
        assert_eq!(dynamic_binds(Some("emacs")), "");
        assert_eq!(dynamic_binds(Some("Emacs")), "");
    }

    #[test]
    fn other_apps_and_no_focus_switch_the_layout() {
        assert_eq!(dynamic_binds(Some("firefox")), LAYOUT_SWITCH_BINDS);
        assert_eq!(dynamic_binds(Some("emacsclient")), LAYOUT_SWITCH_BINDS);
        assert_eq!(dynamic_binds(None), LAYOUT_SWITCH_BINDS);
    }

    #[test]
    fn layout_switch_binds_are_kdl() {
        let doc: kdl::KdlDocument = LAYOUT_SWITCH_BINDS.parse().unwrap();
        let binds = doc.get("binds").unwrap().children().unwrap();
        let key = binds.get("Ctrl+Backslash").unwrap();
        let action = key.children().unwrap().get("switch-layout").unwrap();
        assert_eq!(action.get(0).unwrap().as_string(), Some("next"));
    }

    #[test]
    fn focused_app_id_is_the_focused_windows() {
        let windows = [
            app_window(1, "firefox", false),
            app_window(2, "emacs", true),
        ];
        assert_eq!(focused_app_id(&windows), Some("emacs"));
        let windows = [app_window(1, "firefox", false)];
        assert_eq!(focused_app_id(&windows), None);
    }

    #[test]
    fn update_writes_only_changes() {
        let dir =
            std::env::temp_dir().join(format!("niri-desk-keybindings-test-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join("dynamic-binds.kdl");
        std::fs::write(&path, LAYOUT_SWITCH_BINDS).unwrap();
        let mtime = || std::fs::metadata(&path).unwrap().modified().unwrap();
        let before = mtime();

        let mut file = DynamicBindsFile::new(path.clone());
        file.update(dynamic_binds(Some("firefox"))).unwrap();
        assert_eq!(mtime(), before, "unchanged content is not rewritten");

        file.update(dynamic_binds(Some("emacs"))).unwrap();
        assert_eq!(std::fs::read_to_string(&path).unwrap(), "");
        file.update(dynamic_binds(None)).unwrap();
        assert_eq!(std::fs::read_to_string(&path).unwrap(), LAYOUT_SWITCH_BINDS);

        std::fs::remove_dir_all(&dir).unwrap();
    }
}
