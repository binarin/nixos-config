//! Client-daemon protocol: one JSON request line per connection, answered
//! with one JSON reply line; a watching `pinned` or `project` request gets
//! another reply line after every change.

use std::io::{BufRead, BufReader, Write};
use std::os::unix::net::UnixStream;
use std::time::Duration;

use anyhow::{Context, Result, bail};
use serde::{Deserialize, Serialize};

use crate::niri::Direction;
use crate::state::{Desk, daemon_socket_path};

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(tag = "request", rename_all = "kebab-case")]
pub enum DaemonRequest {
    /// Show a slot of the current project.
    Focus {
        slot: String,
    },
    /// Move the focused column to a slot of the current project.
    MoveColumn {
        slot: String,
    },
    /// Move the focused workspace to the neighbouring monitor.
    MoveWorkspace {
        direction: Direction,
    },
    /// Switch to the project on `F<key>`.
    SwitchProject {
        key: u8,
    },
    /// The current project.
    Project {
        watch: bool,
    },
    Desk {
        desk: Desk,
        settle: f64,
    },
    /// Pin the focused output, or unpin it.
    Pin,
    Pinned {
        watch: bool,
    },
}

#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct DaemonReply {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
    /// The pinned outputs, in replies to `pin` and `pinned`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub pinned: Option<Vec<String>>,
    /// The current project, in replies to `switch-project` and `project`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub project: Option<String>,
    /// The current project's function key.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub project_key: Option<u8>,
}

/// How long a write to a watcher may block before it is dropped.
const WATCHER_WRITE_TIMEOUT: Duration = Duration::from_secs(1);

/// Connections of watching requests, sent a reply after every change.
#[derive(Debug, Default)]
pub struct Watchers(Vec<UnixStream>);

impl Watchers {
    /// Sends the current reply and keeps the connection, unless it can't
    /// take it.
    pub fn add(&mut self, mut stream: UnixStream, reply: &DaemonReply) {
        let _ = stream.set_write_timeout(Some(WATCHER_WRITE_TIMEOUT));
        if write_line(&mut stream, reply).is_ok() {
            self.0.push(stream);
        }
    }

    /// Sends the reply to every watcher; one that can't take it is dropped.
    pub fn tell(&mut self, reply: &DaemonReply) {
        self.0
            .retain_mut(|stream| write_line(stream, reply).is_ok());
    }

    #[cfg(test)]
    pub fn len(&self) -> usize {
        self.0.len()
    }
}

pub fn write_line<T: Serialize>(stream: &mut UnixStream, value: &T) -> Result<()> {
    let mut line = serde_json::to_string(value)?;
    line.push('\n');
    stream.write_all(line.as_bytes())?;
    Ok(())
}

pub fn read_line<T: for<'de> Deserialize<'de>>(stream: &UnixStream) -> Result<T> {
    let mut line = String::new();
    BufReader::new(stream).read_line(&mut line)?;
    if line.is_empty() {
        bail!("connection closed");
    }
    Ok(serde_json::from_str(&line)?)
}

/// Sends the request to the daemon of this niri instance. Any error here
/// means the daemon did not handle it; an error it reports comes back in the
/// reply.
pub fn ask_daemon(request: &DaemonRequest, timeout: Duration) -> Result<DaemonReply> {
    let path = daemon_socket_path();
    let mut stream =
        UnixStream::connect(&path).with_context(|| format!("connecting to {}", path.display()))?;
    stream.set_read_timeout(Some(timeout))?;
    stream.set_write_timeout(Some(timeout))?;
    write_line(&mut stream, request)?;
    read_line(&stream).context("reading the daemon's reply")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn requests_are_tagged_json() {
        let request = DaemonRequest::Desk {
            desk: Desk {
                main: "DP-3".into(),
                laptop: Some("eDP-1".into()),
                third: None,
            },
            settle: 1.0,
        };
        let json = serde_json::to_string(&request).unwrap();
        assert_eq!(
            json,
            r#"{"request":"desk","desk":{"main":"DP-3","laptop":"eDP-1"},"settle":1.0}"#
        );
        assert_eq!(
            serde_json::from_str::<DaemonRequest>(&json).unwrap(),
            request
        );
        assert_eq!(
            serde_json::to_string(&DaemonRequest::Focus { slot: "7".into() }).unwrap(),
            r#"{"request":"focus","slot":"7"}"#
        );
        assert_eq!(
            serde_json::to_string(&DaemonRequest::Pin).unwrap(),
            r#"{"request":"pin"}"#
        );
        assert_eq!(
            serde_json::to_string(&DaemonRequest::Pinned { watch: true }).unwrap(),
            r#"{"request":"pinned","watch":true}"#
        );
        assert_eq!(
            serde_json::to_string(&DaemonRequest::MoveColumn { slot: "3".into() }).unwrap(),
            r#"{"request":"move-column","slot":"3"}"#
        );
        assert_eq!(
            serde_json::to_string(&DaemonRequest::MoveWorkspace {
                direction: Direction::Left
            })
            .unwrap(),
            r#"{"request":"move-workspace","direction":"left"}"#
        );
        assert_eq!(
            serde_json::to_string(&DaemonRequest::SwitchProject { key: 2 }).unwrap(),
            r#"{"request":"switch-project","key":2}"#
        );
        assert_eq!(
            serde_json::to_string(&DaemonRequest::Project { watch: false }).unwrap(),
            r#"{"request":"project","watch":false}"#
        );
    }

    #[test]
    fn replies_carry_pinned_outputs_only_when_asked() {
        let reply = DaemonReply {
            pinned: Some(vec!["eDP-1".into()]),
            ..DaemonReply::default()
        };
        assert_eq!(
            serde_json::to_string(&reply).unwrap(),
            r#"{"pinned":["eDP-1"]}"#
        );
        assert_eq!(
            serde_json::from_str::<DaemonReply>("{}").unwrap(),
            DaemonReply::default()
        );
        let reply = DaemonReply {
            project: Some("work".into()),
            project_key: Some(2),
            ..DaemonReply::default()
        };
        assert_eq!(
            serde_json::to_string(&reply).unwrap(),
            r#"{"project":"work","project_key":2}"#
        );
    }
}
