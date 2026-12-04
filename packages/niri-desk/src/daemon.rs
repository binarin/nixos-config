//! The daemon: follows niri's event stream, keeps the dynamic binds in line
//! with the focused window and serves focus, desk and pin requests on a unix
//! socket.

use std::os::unix::net::{UnixListener, UnixStream};
use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard};
use std::thread;
use std::time::Duration;

use anyhow::{Context, Result, anyhow, bail};
use niri_ipc::socket::Socket;
use niri_ipc::state::{EventStreamState, EventStreamStatePart};
use niri_ipc::{Event, Request, Response};

use crate::keybindings::{DynamicBindsFile, dynamic_binds, focused_app_id};
use crate::niri::{Snapshot, geometry, query_outputs};
use crate::ops;
use crate::pins::Pins;
use crate::protocol::{DaemonReply, DaemonRequest, read_line, write_line};
use crate::routing::Slot;
use crate::state::{SessionState, daemon_socket_path};

/// How long after a niri config reload the outputs are compared: niri
/// applies its output settings right after the reload event.
const CONFIG_RELOAD_DELAY: Duration = Duration::from_millis(500);

struct Daemon {
    niri: Mutex<EventStreamState>,
    /// Held while placing or summoning, so they don't interleave their
    /// actions or state file writes.
    operations: Mutex<()>,
    /// Bumped on every desk request; a desk request that is no longer the
    /// latest after its settle delay is dropped.
    desk_generation: AtomicU64,
    kanshictl: String,
    pins: Mutex<Pins>,
}

pub fn run(kanshictl: String, dynamic_binds_file: Option<PathBuf>) -> Result<()> {
    let listener = bind()?;
    // Requests wait in the listen queue until the event stream is set up.
    let mut events = Socket::connect().context("connecting to niri")?;
    match events
        .send(Request::EventStream)
        .context("requesting niri's event stream")?
    {
        Ok(Response::Handled) => {}
        other => bail!("unexpected reply to EventStream: {other:?}"),
    }
    let mut read_event = events.read_events();

    let daemon = Arc::new(Daemon {
        niri: Mutex::new(EventStreamState::default()),
        operations: Mutex::new(()),
        desk_generation: AtomicU64::new(0),
        kanshictl,
        pins: Mutex::new(Pins::default()),
    });
    {
        let daemon = daemon.clone();
        thread::spawn(move || daemon.serve(listener));
    }

    // The stream starts with the current state, including the last config
    // load, which is not a reload.
    let mut initial_config = true;
    let mut dynamic_binds_file = dynamic_binds_file.map(DynamicBindsFile::new);
    loop {
        let event = read_event().context("reading niri's event stream")?;
        if let Event::ConfigLoaded { failed } = event {
            if initial_config {
                initial_config = false;
            } else if !failed {
                let daemon = daemon.clone();
                thread::spawn(move || daemon.after_config_reload());
            }
        }
        // The first of these, WindowsChanged, comes with the initial state.
        let focus_may_change = matches!(
            event,
            Event::WindowsChanged { .. }
                | Event::WindowOpenedOrChanged { .. }
                | Event::WindowClosed { .. }
                | Event::WindowFocusChanged { .. }
        );
        let binds = {
            let mut niri = lock(&daemon.niri);
            niri.apply(event);
            focus_may_change.then(|| dynamic_binds(focused_app_id(niri.windows.windows.values())))
        };
        if let (Some(file), Some(binds)) = (&mut dynamic_binds_file, binds)
            && let Err(e) = file.update(binds)
        {
            log::error!("{e:#}");
        }
    }
}

fn bind() -> Result<UnixListener> {
    let path = daemon_socket_path();
    if UnixStream::connect(&path).is_ok() {
        bail!(
            "another niri-desk daemon is listening on {}",
            path.display()
        );
    }
    match std::fs::remove_file(&path) {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => {
            return Err(e).with_context(|| format!("removing {}", path.display()));
        }
        _ => {}
    }
    let listener =
        UnixListener::bind(&path).with_context(|| format!("listening on {}", path.display()))?;
    log::info!("listening on {}", path.display());
    Ok(listener)
}

fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

impl Daemon {
    fn serve(self: Arc<Self>, listener: UnixListener) {
        for stream in listener.incoming() {
            match stream {
                Ok(stream) => {
                    let daemon = self.clone();
                    thread::spawn(move || daemon.handle_connection(stream));
                }
                Err(e) => log::warn!("accepting a connection: {e}"),
            }
        }
    }

    fn handle_connection(&self, mut stream: UnixStream) {
        let _ = stream.set_read_timeout(Some(Duration::from_secs(5)));
        let request: DaemonRequest = match read_line(&stream) {
            Ok(request) => request,
            Err(e) => {
                log::warn!("reading a request: {e:#}");
                return;
            }
        };
        log::debug!("{request:?}");
        if request == (DaemonRequest::Pinned { watch: true }) {
            lock(&self.pins).watch(stream);
            return;
        }
        let reply = self.handle(request).unwrap_or_else(|e| {
            log::error!("{e:#}");
            DaemonReply {
                error: Some(format!("{e:#}")),
                pinned: None,
            }
        });
        if let Err(e) = write_line(&mut stream, &reply) {
            log::warn!("replying: {e:#}");
        }
    }

    fn handle(&self, request: DaemonRequest) -> Result<DaemonReply> {
        let done = DaemonReply {
            error: None,
            pinned: None,
        };
        match request {
            DaemonRequest::Focus { slot } => {
                let slot = Slot::parse(&slot).ok_or_else(|| anyhow!("not a slot: {slot}"))?;
                let _operations = lock(&self.operations);
                let pinned = lock(&self.pins).list();
                ops::summon(slot, &self.snapshot()?, &pinned)?;
                Ok(done)
            }
            DaemonRequest::Desk { desk, settle } => {
                let generation = self.desk_generation.fetch_add(1, Ordering::SeqCst) + 1;
                // kanshi runs this right after changing outputs; let clients
                // resize to the new layout first, the column widths are read
                // from their sizes.
                thread::sleep(Duration::try_from_secs_f64(settle)?);
                if self.desk_generation.load(Ordering::SeqCst) != generation {
                    log::info!("desk {} superseded by a later one", desk.main);
                    return Ok(done);
                }
                let _operations = lock(&self.operations);
                log::info!("placing workspaces on {desk:?}");
                let snapshot = self.snapshot()?;
                lock(&self.pins).retain_present(&snapshot.outputs);
                ops::place_desk(&desk, &snapshot, false)?;
                Ok(done)
            }
            DaemonRequest::Pin => {
                let output = {
                    let niri = lock(&self.niri);
                    niri.workspaces
                        .workspaces
                        .values()
                        .find(|ws| ws.is_focused)
                        .and_then(|ws| ws.output.clone())
                }
                .ok_or_else(|| anyhow!("no focused output"))?;
                let mut pins = lock(&self.pins);
                let pinned = pins.toggle(&output);
                log::info!("{output} {}", if pinned { "pinned" } else { "unpinned" });
                Ok(pins.reply())
            }
            // A watching one is served by handle_connection.
            DaemonRequest::Pinned { .. } => Ok(lock(&self.pins).reply()),
        }
    }

    fn snapshot(&self) -> Result<Snapshot> {
        let outputs = query_outputs()?;
        let niri = lock(&self.niri);
        Ok(Snapshot {
            outputs,
            workspaces: niri.workspaces.workspaces.values().cloned().collect(),
            windows: niri.windows.windows.values().cloned().collect(),
        })
    }

    /// A niri config reload re-applies niri's own output settings over
    /// kanshi's; if that changed the outputs from what they were after the
    /// last placement, have kanshi apply its profile again.
    fn after_config_reload(&self) {
        thread::sleep(CONFIG_RELOAD_DELAY);
        let Some(expected) = SessionState::load().outputs.filter(|o| !o.is_empty()) else {
            return;
        };
        let outputs = match query_outputs() {
            Ok(outputs) => outputs,
            Err(e) => {
                log::warn!("after config reload: {e:#}");
                return;
            }
        };
        if geometry(&outputs) == expected {
            return;
        }
        log::info!("outputs changed by a config reload, reapplying kanshi");
        match std::process::Command::new(&self.kanshictl)
            .arg("reload")
            .status()
        {
            Ok(status) if !status.success() => log::warn!("{} reload: {status}", self.kanshictl),
            Err(e) => log::warn!("running {}: {e}", self.kanshictl),
            Ok(_) => {}
        }
    }
}
