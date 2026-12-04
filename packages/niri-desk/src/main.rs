//! Places niri's named workspaces on the outputs of the current desk, routes
//! the workspace keys to the right screen within the current project,
//! switches projects, pins screens out of that routing, and binds the layout
//! switch key outside Emacs.

mod daemon;
mod keybindings;
mod layouts;
mod lifecycle;
mod niri;
mod ops;
mod pins;
mod placement;
mod projects;
mod protocol;
mod routing;
mod state;

use std::io::{BufRead, BufReader, Write};
use std::os::unix::net::UnixStream;
use std::path::PathBuf;
use std::time::Duration;

use anyhow::{Context, Result, anyhow, bail};
use clap::{Parser, Subcommand};
use log::LevelFilter;

use serde_json::Value;

use crate::niri::{DeskAction, Direction, Snapshot};
use crate::projects::{HOME, ProjectList};
use crate::protocol::{DaemonReply, DaemonRequest, ask_daemon, write_line};
use crate::routing::Slot;
use crate::state::{Desk, daemon_socket_path};

/// How long `focus`, `move-column`, `move-workspace`, `pin`, `pinned` and
/// `project` wait for the daemon.
const DAEMON_TIMEOUT: Duration = Duration::from_secs(1);

/// How often `pinned --waybar` and `project --waybar` try to reach a daemon
/// that is not there.
const WAYBAR_RECONNECT_INTERVAL: Duration = Duration::from_secs(2);

#[derive(Debug, Parser)]
#[command(version, about)]
struct Cli {
    #[command(subcommand)]
    command: Command,
}

#[derive(Debug, Subcommand)]
enum Command {
    /// Follow niri's events and serve slot, project, desk and pin requests.
    Daemon {
        /// kanshictl to run when a niri config reload changed the outputs.
        #[arg(long, default_value = "kanshictl")]
        kanshictl: String,
        /// niri config file to write the layout switch binding
        /// (Ctrl+Backslash) to while a window other than Emacs is focused.
        #[arg(long)]
        dynamic_binds_file: Option<PathBuf>,
        /// The projects in function key order, one per option: the first is
        /// on Mod+F1 and must be "home".
        #[arg(long = "project", value_name = "NAME", default_value = HOME)]
        projects: Vec<String>,
    },
    /// Show a slot of the current project on its screen and focus it,
    /// creating its workspace PROJECT/n there if there is none. Without the
    /// daemon focuses home/n.
    Focus {
        /// 1-5: main screen slots, 6-9 and 0: extra screen slots.
        #[arg(value_parser = parse_slot)]
        slot: Slot,
    },
    /// Move the focused column to a slot of the current project, creating
    /// its workspace where the slot would be shown if there is none. Without
    /// the daemon moves it to home/n.
    MoveColumn {
        #[arg(value_parser = parse_slot)]
        slot: Slot,
    },
    /// Move the focused workspace to the neighbouring monitor, resizing its
    /// columns for the new width. A slot 6-0 moved to an extra screen now
    /// prefers that screen. Without the daemon only moves it.
    MoveWorkspace {
        #[arg(value_enum)]
        direction: Direction,
    },
    /// Switch to the project on a function key: every non-pinned screen
    /// shows the project's slot it showed last. Does nothing without the
    /// daemon or without a project on that key.
    SwitchProject {
        /// 1-12, for F1-F12.
        #[arg(value_parser = clap::value_parser!(u8).range(1..=12))]
        key: u8,
    },
    /// Print the current project.
    Project {
        /// Keep running as a waybar custom module: print its JSON on every
        /// change.
        #[arg(long)]
        waybar: bool,
    },
    /// Move the named workspaces to the outputs of a desk; run by kanshi.
    ///
    /// Outputs are connector names (eDP-1) or "make model serial"
    /// descriptions, the ones kanshi matches on.
    Desk {
        /// The main screen, for slots 1-5 and the other named workspaces.
        #[arg(long)]
        main: String,
        /// The laptop panel, for slot 0; main when absent.
        #[arg(long)]
        laptop: Option<String>,
        /// The third screen, for slot 9; main when absent.
        #[arg(long)]
        third: Option<String>,
        /// Seconds to wait for windows to settle after an output change.
        #[arg(long, default_value_t = 1.0, value_parser = parse_seconds)]
        settle: f64,
        /// Print the niri actions instead of running them.
        #[arg(long)]
        dry_run: bool,
    },
    /// Pin the focused output, or unpin it: slots 6-0 skip a pinned extra
    /// screen as if it were not there, until it is unpinned, the daemon
    /// restarts or the output goes away.
    Pin,
    /// Print the pinned outputs.
    Pinned {
        /// Keep running as a waybar custom module: print its JSON for the
        /// output in $WAYBAR_OUTPUT_NAME (all outputs without it) on every
        /// change.
        #[arg(long)]
        waybar: bool,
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
            projects,
        } => daemon::run(kanshictl, dynamic_binds_file, ProjectList::new(projects)?),
        Command::Focus { slot } => focus(slot),
        Command::MoveColumn { slot } => move_column(slot),
        Command::MoveWorkspace { direction } => move_workspace(direction),
        Command::SwitchProject { key } => switch_project(key),
        Command::Project { waybar: false } => project(),
        Command::Project { waybar: true } => {
            waybar(&DaemonRequest::Project { watch: true }, |reply| {
                projects::waybar_status(
                    reply.and_then(|r| r.project.as_deref()),
                    reply.and_then(|r| r.project_key),
                )
            })
        }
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
        Command::Pin => pin(),
        Command::Pinned { waybar: false } => pinned(),
        Command::Pinned { waybar: true } => {
            let output = std::env::var("WAYBAR_OUTPUT_NAME").ok();
            waybar(&DaemonRequest::Pinned { watch: true }, |reply| {
                let pinned = reply.and_then(|r| r.pinned.as_deref()).unwrap_or_default();
                pins::waybar_status(pinned, output.as_deref())
            })
        }
    }
}

/// Asks the daemon; without one the key still focuses home's workspace
/// where it is.
fn focus(slot: Slot) -> Result<()> {
    let request = DaemonRequest::Focus {
        slot: slot.to_string(),
    };
    match ask_daemon(&request, DAEMON_TIMEOUT) {
        Ok(DaemonReply { error: None, .. }) => return Ok(()),
        Ok(DaemonReply { error: Some(e), .. }) => log::warn!("daemon: {e}; focusing in place"),
        Err(e) => log::warn!("no daemon ({e:#}); focusing in place"),
    }
    DeskAction::FocusWorkspace {
        workspace: slot.workspace_name(HOME),
    }
    .run()
}

/// Asks the daemon; without one the key still moves the column to home's
/// workspace.
fn move_column(slot: Slot) -> Result<()> {
    let request = DaemonRequest::MoveColumn {
        slot: slot.to_string(),
    };
    match ask_daemon(&request, DAEMON_TIMEOUT) {
        Ok(DaemonReply { error: None, .. }) => return Ok(()),
        Ok(DaemonReply { error: Some(e), .. }) => log::warn!("daemon: {e}; moving to {HOME}"),
        Err(e) => log::warn!("no daemon ({e:#}); moving to {HOME}"),
    }
    DeskAction::MoveColumnToWorkspace {
        workspace: slot.workspace_name(HOME),
    }
    .run()
}

/// Asks the daemon; only when there is none moves the workspace here. A
/// daemon that fails may have moved it already.
fn move_workspace(direction: Direction) -> Result<()> {
    match ask_daemon(&DaemonRequest::MoveWorkspace { direction }, DAEMON_TIMEOUT) {
        Ok(DaemonReply { error: None, .. }) => Ok(()),
        Ok(DaemonReply { error: Some(e), .. }) => bail!("daemon: {e}"),
        Err(e) if daemon_absent(&e) => {
            log::warn!("no daemon ({e:#}); moving without it");
            DeskAction::MoveFocusedWorkspace { direction }.run()
        }
        Err(e) => Err(e),
    }
}

/// Whether the daemon's socket is missing or nobody listens on it.
fn daemon_absent(e: &anyhow::Error) -> bool {
    e.root_cause()
        .downcast_ref::<std::io::Error>()
        .is_some_and(|e| {
            matches!(
                e.kind(),
                std::io::ErrorKind::NotFound | std::io::ErrorKind::ConnectionRefused
            )
        })
}

/// The current project after the request, from the daemon.
fn ask_project(request: &DaemonRequest, timeout: Duration) -> Result<String> {
    match ask_daemon(request, timeout).context("no daemon")? {
        DaemonReply { error: Some(e), .. } => bail!("daemon: {e}"),
        DaemonReply { project, .. } => project.ok_or_else(|| anyhow!("daemon sent no project")),
    }
}

/// A switch moves and creates workspaces on every screen: it gets longer
/// than a single slot.
fn switch_project(key: u8) -> Result<()> {
    ask_project(&DaemonRequest::SwitchProject { key }, DAEMON_TIMEOUT * 5).map(drop)
}

fn project() -> Result<()> {
    println!(
        "{}",
        ask_project(&DaemonRequest::Project { watch: false }, DAEMON_TIMEOUT)?
    );
    Ok(())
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
            Ok(DaemonReply { error: None, .. }) => return Ok(()),
            Ok(DaemonReply { error: Some(e), .. }) => bail!("daemon: {e}"),
            Err(e) => log::info!("no daemon ({e:#}); placing workspaces here"),
        }
        // kanshi runs this right after changing outputs; let clients resize
        // to the new layout first, the column widths are read from their
        // sizes.
        std::thread::sleep(Duration::from_secs_f64(settle));
    }
    ops::place_desk(&desk, &Snapshot::query()?, dry_run)
}

/// The pinned outputs, from the daemon; there is nothing to pin without one.
fn ask_pinned(request: &DaemonRequest) -> Result<Vec<String>> {
    match ask_daemon(request, DAEMON_TIMEOUT).context("no daemon")? {
        DaemonReply { error: Some(e), .. } => bail!("daemon: {e}"),
        DaemonReply { pinned, .. } => pinned.ok_or_else(|| anyhow!("daemon sent no pins")),
    }
}

fn pin() -> Result<()> {
    ask_pinned(&DaemonRequest::Pin).map(drop)
}

fn pinned() -> Result<()> {
    for output in ask_pinned(&DaemonRequest::Pinned { watch: false })? {
        println!("{output}");
    }
    Ok(())
}

/// Prints a waybar status line, rendered from the daemon's replies to a
/// watching request, whenever it changes. Without a daemon it renders no
/// reply, and reconnects when one starts.
fn waybar(request: &DaemonRequest, render: impl Fn(Option<&DaemonReply>) -> Value) -> Result<()> {
    let mut stdout = std::io::stdout().lock();
    let mut shown = None;
    let mut show = |reply: Option<&DaemonReply>| -> Result<()> {
        let line = render(reply).to_string();
        if shown.as_ref() != Some(&line) {
            writeln!(stdout, "{line}")?;
            stdout.flush()?;
            shown = Some(line);
        }
        Ok(())
    };
    loop {
        match watch(request) {
            Ok(replies) => {
                for reply in replies {
                    match reply {
                        Ok(reply) => show(Some(&reply))?,
                        Err(e) => {
                            log::info!("watching the daemon: {e:#}");
                            break;
                        }
                    }
                }
            }
            Err(e) => log::info!("watching the daemon: {e:#}"),
        }
        show(None)?;
        std::thread::sleep(WAYBAR_RECONNECT_INTERVAL);
    }
}

/// The daemon's replies to a watching request: now and after every change,
/// until it goes away.
fn watch(request: &DaemonRequest) -> Result<impl Iterator<Item = Result<DaemonReply>>> {
    let path = daemon_socket_path();
    let mut stream =
        UnixStream::connect(&path).with_context(|| format!("connecting to {}", path.display()))?;
    stream.set_write_timeout(Some(DAEMON_TIMEOUT))?;
    write_line(&mut stream, request)?;
    Ok(BufReader::new(stream)
        .lines()
        .map(|line| Ok(serde_json::from_str(&line?)?)))
}
