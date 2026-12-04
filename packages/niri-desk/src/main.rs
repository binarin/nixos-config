//! Places niri's named workspaces on the outputs of the current desk, routes
//! the workspace keys to the right screen, and binds the layout switch key
//! outside Emacs.

mod daemon;
mod keybindings;
mod layouts;
mod niri;
mod ops;
mod placement;
mod protocol;
mod routing;
mod state;

use std::path::PathBuf;
use std::time::Duration;

use anyhow::{Result, bail};
use clap::{Parser, Subcommand};
use log::LevelFilter;

use crate::niri::{DeskAction, Snapshot};
use crate::protocol::{DaemonReply, DaemonRequest, ask_daemon};
use crate::routing::Slot;
use crate::state::Desk;

/// How long `focus` waits for the daemon before focusing on its own.
const FOCUS_TIMEOUT: Duration = Duration::from_secs(1);

#[derive(Debug, Parser)]
#[command(version, about)]
struct Cli {
    #[command(subcommand)]
    command: Command,
}

#[derive(Debug, Subcommand)]
enum Command {
    /// Follow niri's events and serve focus and desk requests.
    Daemon {
        /// kanshictl to run when a niri config reload changed the outputs.
        #[arg(long, default_value = "kanshictl")]
        kanshictl: String,
        /// niri config file to write the layout switch binding
        /// (Ctrl+Backslash) to while a window other than Emacs is focused.
        #[arg(long)]
        dynamic_binds_file: Option<PathBuf>,
    },
    /// Show a slot's workspace on its screen and focus it.
    Focus {
        /// 1-5: main screen slots, 6-9 and 0: extra screen slots.
        #[arg(value_parser = parse_slot)]
        slot: Slot,
    },
    /// Move the named workspaces to the outputs of a desk; run by kanshi.
    ///
    /// Outputs are connector names (eDP-1) or "make model serial"
    /// descriptions, the ones kanshi matches on.
    Desk {
        /// The main screen, for slots 1-5 and the other named workspaces.
        #[arg(long)]
        main: String,
        /// The laptop panel, for aux-0; main when absent.
        #[arg(long)]
        laptop: Option<String>,
        /// The third screen, for aux-9; main when absent.
        #[arg(long)]
        third: Option<String>,
        /// Seconds to wait for windows to settle after an output change.
        #[arg(long, default_value_t = 1.0, value_parser = parse_seconds)]
        settle: f64,
        /// Print the niri actions instead of running them.
        #[arg(long)]
        dry_run: bool,
    },
}

fn parse_slot(s: &str) -> Result<Slot, String> {
    Slot::parse(s).ok_or_else(|| format!("expected a digit 0-9, got {s:?}"))
}

fn parse_seconds(s: &str) -> Result<f64, String> {
    match s.parse::<f64>() {
        Ok(seconds) if seconds.is_finite() && seconds >= 0.0 => Ok(seconds),
        _ => Err(format!("expected a number of seconds, got {s:?}")),
    }
}

fn main() -> Result<()> {
    let cli = Cli::parse();
    let level = match cli.command {
        Command::Daemon { .. } => LevelFilter::Info,
        _ => LevelFilter::Warn,
    };
    pretty_env_logger::formatted_timed_builder()
        .filter_level(level)
        .parse_default_env()
        .init();

    match cli.command {
        Command::Daemon {
            kanshictl,
            dynamic_binds_file,
        } => daemon::run(kanshictl, dynamic_binds_file),
        Command::Focus { slot } => focus(slot),
        Command::Desk {
            main,
            laptop,
            third,
            settle,
            dry_run,
        } => desk(
            Desk {
                main,
                laptop,
                third,
            },
            settle,
            dry_run,
        ),
    }
}

/// Asks the daemon; without one the key still focuses the workspace where
/// it is.
fn focus(slot: Slot) -> Result<()> {
    let request = DaemonRequest::Focus {
        slot: slot.to_string(),
    };
    match ask_daemon(&request, FOCUS_TIMEOUT) {
        Ok(DaemonReply { error: None }) => return Ok(()),
        Ok(DaemonReply { error: Some(e) }) => log::warn!("daemon: {e}; focusing in place"),
        Err(e) => log::warn!("no daemon ({e:#}); focusing in place"),
    }
    DeskAction::FocusWorkspace {
        workspace: slot.workspace_name().into(),
    }
    .run()
}

/// Has the daemon place the desk; without one places it here. A dry run
/// always runs here.
fn desk(desk: Desk, settle: f64, dry_run: bool) -> Result<()> {
    if !dry_run {
        let request = DaemonRequest::Desk {
            desk: desk.clone(),
            settle,
        };
        let timeout = Duration::from_secs_f64(settle) + Duration::from_secs(10);
        match ask_daemon(&request, timeout) {
            Ok(DaemonReply { error: None }) => return Ok(()),
            Ok(DaemonReply { error: Some(e) }) => bail!("daemon: {e}"),
            Err(e) => log::info!("no daemon ({e:#}); placing workspaces here"),
        }
        // kanshi runs this right after changing outputs; let clients resize
        // to the new layout first, the column widths are read from their
        // sizes.
        std::thread::sleep(Duration::from_secs_f64(settle));
    }
    ops::place_desk(&desk, &Snapshot::query()?, dry_run)
}
