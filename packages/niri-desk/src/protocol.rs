//! Client-daemon protocol: one JSON request line per connection, answered
//! with one JSON reply line; a watching `pinned` request gets another reply
//! line after every change.

use std::io::{BufRead, BufReader, Write};
use std::os::unix::net::UnixStream;
use std::time::Duration;

use anyhow::{Context, Result, bail};
use serde::{Deserialize, Serialize};

use crate::state::{Desk, daemon_socket_path};

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(tag = "request", rename_all = "kebab-case")]
pub enum DaemonRequest {
    Focus {
        slot: String,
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

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct DaemonReply {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
    /// The pinned outputs, in replies to `pin` and `pinned`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub pinned: Option<Vec<String>>,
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
    }

    #[test]
    fn replies_carry_pinned_outputs_only_when_asked() {
        let reply = DaemonReply {
            error: None,
            pinned: Some(vec!["eDP-1".into()]),
        };
        assert_eq!(
            serde_json::to_string(&reply).unwrap(),
            r#"{"pinned":["eDP-1"]}"#
        );
        assert_eq!(
            serde_json::from_str::<DaemonReply>("{}").unwrap(),
            DaemonReply {
                error: None,
                pinned: None
            }
        );
    }
}
