//! Pinned outputs: slots 6-0 skip them, as if the screen were not there.
//! The daemon keeps them in memory, by connector, so they are gone after a
//! daemon restart; an output that goes away loses its pin with the next
//! desk change.

use std::collections::{BTreeSet, HashMap};
use std::os::unix::net::UnixStream;
use std::time::Duration;

use niri_ipc::Output;
use serde_json::{Value, json};

use crate::protocol::{DaemonReply, write_line};

/// How long a write to a watcher may block before it is dropped.
const WATCHER_WRITE_TIMEOUT: Duration = Duration::from_secs(1);

#[derive(Debug, Default)]
pub struct Pins {
    outputs: BTreeSet<String>,
    /// Connections of `niri-desk pinned --waybar`, sent the pinned outputs
    /// after every change.
    watchers: Vec<UnixStream>,
}

impl Pins {
    pub fn list(&self) -> Vec<String> {
        self.outputs.iter().cloned().collect()
    }

    /// Returns whether the output is pinned now.
    pub fn toggle(&mut self, output: &str) -> bool {
        let pinned = if self.outputs.remove(output) {
            false
        } else {
            self.outputs.insert(output.to_string())
        };
        self.tell_watchers();
        pinned
    }

    /// Drops the pins of outputs that are gone.
    pub fn retain_present(&mut self, outputs: &HashMap<String, Output>) {
        let before = self.outputs.len();
        self.outputs.retain(|output| outputs.contains_key(output));
        if self.outputs.len() != before {
            self.tell_watchers();
        }
    }

    /// Sends the pinned outputs now and after every change; a watcher that
    /// can't take a reply is dropped.
    pub fn watch(&mut self, mut stream: UnixStream) {
        let _ = stream.set_write_timeout(Some(WATCHER_WRITE_TIMEOUT));
        if write_line(&mut stream, &self.reply()).is_ok() {
            self.watchers.push(stream);
        }
    }

    pub fn reply(&self) -> DaemonReply {
        DaemonReply {
            error: None,
            pinned: Some(self.list()),
        }
    }

    fn tell_watchers(&mut self) {
        let reply = self.reply();
        self.watchers
            .retain_mut(|stream| write_line(stream, &reply).is_ok());
    }
}

/// A waybar custom module's JSON: a pin on the bar of a pinned output, or
/// with no output given, the pinned outputs on any bar.
pub fn waybar_status(pinned: &[String], output: Option<&str>) -> Value {
    let shown: Vec<&str> = pinned
        .iter()
        .map(String::as_str)
        .filter(|p| output.is_none_or(|o| o == *p))
        .collect();
    if shown.is_empty() {
        return json!({ "text": "" });
    }
    let text = match output {
        Some(_) => "📌".to_string(),
        None => format!("📌 {}", shown.join(" ")),
    };
    json!({
        "text": text,
        "tooltip": format!("pinned, slots 6-0 skip it: {}", shown.join(", ")),
        "class": "pinned",
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::protocol::read_line;

    #[test]
    fn toggle_pins_and_unpins() {
        let mut pins = Pins::default();
        assert!(pins.toggle("eDP-1"));
        assert!(pins.toggle("DP-1"));
        assert_eq!(pins.list(), ["DP-1", "eDP-1"]);
        assert!(!pins.toggle("eDP-1"));
        assert_eq!(pins.list(), ["DP-1"]);
    }

    #[test]
    fn watchers_hear_every_change_and_dead_ones_are_dropped() {
        let mut pins = Pins::default();
        let (daemon_end, client_end) = UnixStream::pair().unwrap();
        pins.watch(daemon_end);
        let (gone, gone_client) = UnixStream::pair().unwrap();
        pins.watch(gone);
        drop(gone_client);

        let pinned = |reply: DaemonReply| reply.pinned.unwrap();
        assert!(pinned(read_line(&client_end).unwrap()).is_empty());
        pins.toggle("eDP-1");
        assert_eq!(pinned(read_line(&client_end).unwrap()), ["eDP-1"]);
        assert_eq!(pins.watchers.len(), 1);

        pins.retain_present(&HashMap::new());
        assert!(pinned(read_line(&client_end).unwrap()).is_empty());
    }

    #[test]
    fn waybar_shows_the_pin_on_its_own_output() {
        let pinned = vec!["eDP-1".to_string()];
        assert_eq!(
            waybar_status(&pinned, Some("eDP-1")),
            json!({
                "text": "📌",
                "tooltip": "pinned, slots 6-0 skip it: eDP-1",
                "class": "pinned",
            })
        );
        assert_eq!(waybar_status(&pinned, Some("DP-3")), json!({ "text": "" }));
        assert_eq!(waybar_status(&pinned, None)["text"], "📌 eDP-1");
        assert_eq!(waybar_status(&[], None), json!({ "text": "" }));
    }
}
