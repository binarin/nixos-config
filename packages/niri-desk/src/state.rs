//! State kept between runs: per niri session in `$XDG_RUNTIME_DIR`, slot
//! preferences in `$XDG_STATE_HOME` so they survive reboots.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result};
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};

use crate::layouts::home_dir;
use crate::niri::Geometry;
use crate::routing::Slot;

/// The outputs of a desk as kanshi names them: connectors or descriptions.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Desk {
    pub main: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub laptop: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub third: Option<String>,
}

#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct SessionState {
    /// Logical width of the output each named workspace was last placed on.
    #[serde(default)]
    pub workspaces: BTreeMap<String, u32>,
    /// Column proportion of each window (by id) per output width it was seen
    /// on, so a column moved back gets its old width back.
    #[serde(default)]
    pub windows: BTreeMap<String, BTreeMap<String, f64>>,
    /// Output geometry right after the last placement.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub outputs: Option<BTreeMap<String, Geometry>>,
    /// The desk kanshi last reported.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub desk: Option<Desk>,
}

impl SessionState {
    pub fn load() -> SessionState {
        load_json(&session_state_path())
    }

    pub fn save(&self) -> Result<()> {
        save_json(&session_state_path(), self)
    }
}

/// The extra screen each slot was last summoned to explicitly, by output
/// description (connector names change between docks and reboots).
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
#[serde(transparent)]
pub struct Preferences {
    by_slot: BTreeMap<String, String>,
}

impl Preferences {
    pub fn load() -> Preferences {
        load_json(&preferences_path())
    }

    pub fn save(&self) -> Result<()> {
        save_json(&preferences_path(), self)
    }

    pub fn get(&self, slot: Slot) -> Option<&str> {
        self.by_slot.get(&slot.to_string()).map(String::as_str)
    }

    /// Returns whether this changed the preference.
    pub fn set(&mut self, slot: Slot, description: &str) -> bool {
        let previous = self
            .by_slot
            .insert(slot.to_string(), description.to_string());
        previous.as_deref() != Some(description)
    }
}

/// Basename of niri's socket, which differs between niri instances, so
/// nested sessions get their own state and daemon.
fn niri_instance() -> String {
    std::env::var_os(niri_ipc::socket::SOCKET_PATH_ENV)
        .and_then(|p| {
            Path::new(&p)
                .file_name()
                .map(|n| n.to_string_lossy().into_owned())
        })
        .unwrap_or_else(|| "niri".to_string())
}

fn runtime_dir() -> PathBuf {
    std::env::var_os("XDG_RUNTIME_DIR")
        .filter(|p| !p.is_empty())
        .map(PathBuf::from)
        .unwrap_or_else(|| PathBuf::from("/tmp"))
}

pub fn session_state_path() -> PathBuf {
    runtime_dir().join(format!("niri-desk.{}.json", niri_instance()))
}

pub fn daemon_socket_path() -> PathBuf {
    runtime_dir().join(format!("niri-desk.{}", niri_instance()))
}

pub fn preferences_path() -> PathBuf {
    let state_home = std::env::var_os("XDG_STATE_HOME")
        .filter(|p| !p.is_empty())
        .map(PathBuf::from)
        .unwrap_or_else(|| home_dir().join(".local/state"));
    state_home.join("niri-desk").join("preferences.json")
}

/// A missing or unreadable file gives the default.
fn load_json<T: DeserializeOwned + Default>(path: &Path) -> T {
    let text = match std::fs::read_to_string(path) {
        Ok(text) => text,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return T::default(),
        Err(e) => {
            log::warn!("reading {}: {e}", path.display());
            return T::default();
        }
    };
    serde_json::from_str(&text).unwrap_or_else(|e| {
        log::warn!("parsing {}: {e}", path.display());
        T::default()
    })
}

/// Writes through a temporary file and a rename, so readers never see a
/// partial file.
fn save_json<T: Serialize>(path: &Path, value: &T) -> Result<()> {
    if let Some(dir) = path.parent() {
        std::fs::create_dir_all(dir).with_context(|| format!("creating {}", dir.display()))?;
    }
    let mut tmp = path.as_os_str().to_owned();
    tmp.push(".tmp");
    let tmp = PathBuf::from(tmp);
    std::fs::write(&tmp, serde_json::to_string(value)?)
        .with_context(|| format!("writing {}", tmp.display()))?;
    std::fs::rename(&tmp, path).with_context(|| format!("renaming to {}", path.display()))?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn session_state_round_trips_in_the_python_shape() {
        let json = r#"{"workspaces":{"aux-0":1440},"windows":{"12":{"4096":0.5}},"outputs":{"eDP-1":[0,0,1440,900,2.0]}}"#;
        let state: SessionState = serde_json::from_str(json).unwrap();
        assert_eq!(state.workspaces["aux-0"], 1440);
        assert_eq!(state.windows["12"]["4096"], 0.5);
        assert_eq!(
            state.outputs.as_ref().unwrap()["eDP-1"],
            (0, 0, 1440, 900, 2.0)
        );
        assert_eq!(serde_json::to_string(&state).unwrap(), json);
    }

    #[test]
    fn preferences_are_a_slot_map() {
        let mut prefs = Preferences::default();
        let seven = Slot::parse("7").unwrap();
        assert!(prefs.set(seven, "Unknown Unknown Unknown"));
        assert!(!prefs.set(seven, "Unknown Unknown Unknown"));
        assert_eq!(
            serde_json::to_string(&prefs).unwrap(),
            r#"{"7":"Unknown Unknown Unknown"}"#
        );
        assert_eq!(prefs.get(seven), Some("Unknown Unknown Unknown"));
    }

    #[test]
    fn save_is_atomic_and_load_tolerates_garbage() {
        let dir = std::env::temp_dir().join(format!("niri-desk-state-{}", std::process::id()));
        let path = dir.join("sub").join("state.json");
        let mut state = SessionState::default();
        state.workspaces.insert("misc".into(), 4096);
        save_json(&path, &state).unwrap();
        assert_eq!(load_json::<SessionState>(&path), state);
        assert!(!dir.join("sub").join("state.json.tmp").exists());
        std::fs::write(&path, "not json").unwrap();
        assert_eq!(load_json::<SessionState>(&path), SessionState::default());
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
