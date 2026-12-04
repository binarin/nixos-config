//! The daemon: follows niri's event stream, keeps the dynamic binds in line
//! with the focused window, keeps workspace names in order and serves slot,
//! project, desk and pin requests on a unix socket.

use std::collections::HashSet;
use std::os::unix::net::{UnixListener, UnixStream};
use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::mpsc::{Receiver, Sender, channel};
use std::sync::{Arc, Mutex, MutexGuard};
use std::thread;
use std::time::Duration;

use anyhow::{Context, Result, anyhow, bail};
use niri_ipc::socket::Socket;
use niri_ipc::state::{EventStreamState, EventStreamStatePart};
use niri_ipc::{Event, Request, Response};

use crate::keybindings::{DynamicBindsFile, dynamic_binds, focused_app_id};
use crate::layouts::{config_path, declared_workspaces};
use crate::lifecycle::{LegacyWorkspaces, plan_reconcile};
use crate::niri::{Snapshot, geometry, query_outputs, run_actions};
use crate::ops;
use crate::pins::Pins;
use crate::projects::{ProjectList, ProjectMemory};
use crate::protocol::{DaemonReply, DaemonRequest, Watchers, read_line, write_line};
use crate::routing::Slot;
use crate::state::{SessionState, daemon_socket_path};

/// How long after a niri config reload the outputs are compared: niri
/// applies its output settings right after the reload event.
const CONFIG_RELOAD_DELAY: Duration = Duration::from_millis(500);

/// How long workspace changes settle before names are put in order, so a
/// burst of events is handled once.
const RECONCILE_DELAY: Duration = Duration::from_millis(100);

struct Daemon {
    niri: Mutex<EventStreamState>,
    /// Held while placing, summoning, switching or putting names in order,
    /// so they don't interleave their actions or state file writes.
    operations: Mutex<()>,
    /// Bumped on every desk request; a desk request that is no longer the
    /// latest after its settle delay is dropped.
    desk_generation: AtomicU64,
    kanshictl: String,
    pins: Mutex<Pins>,
    project_list: ProjectList,
    projects: Mutex<ProjectState>,
    legacy: Mutex<LegacyWorkspaces>,
}

#[derive(Debug, Default)]
struct ProjectState {
    memory: ProjectMemory,
    /// Connections of `niri-desk project --waybar`, sent the current project
    /// after every change.
    watchers: Watchers,
}

/// What putting workspace names in order looks at; a change of it wakes
/// the reconcile thread. Window title changes and the like don't.
type WorkspaceFingerprint = Vec<(u64, Option<String>, Option<String>, bool, bool, bool)>;

fn workspace_fingerprint(niri: &EventStreamState) -> WorkspaceFingerprint {
    let windows = niri.windows.windows.values();
    let occupied: HashSet<u64> = windows.filter_map(|w| w.workspace_id).collect();
    let mut fingerprint: WorkspaceFingerprint = niri
        .workspaces
        .workspaces
        .values()
        .map(|ws| {
            (
                ws.id,
                ws.name.clone(),
                ws.output.clone(),
                ws.is_active,
                ws.is_focused,
                occupied.contains(&ws.id),
            )
        })
        .collect();
    fingerprint.sort();
    fingerprint
}

pub fn run(
    kanshictl: String,
    dynamic_binds_file: Option<PathBuf>,
    project_list: ProjectList,
) -> Result<()> {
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
        project_list,
        projects: Mutex::new(ProjectState::default()),
        legacy: Mutex::new(LegacyWorkspaces::default()),
    });
    {
        let daemon = daemon.clone();
        thread::spawn(move || daemon.serve(listener));
    }
    let reconcile: Sender<()> = {
        let (sender, receiver) = channel();
        let daemon = daemon.clone();
        thread::spawn(move || daemon.reconcile_loop(receiver));
        sender
    };
    let mut fingerprint = WorkspaceFingerprint::new();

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
        let (binds, workspaces_changed) = {
            let mut niri = lock(&daemon.niri);
            niri.apply(event);
            lock(&daemon.legacy).update(niri.workspaces.workspaces.values());
            let new_fingerprint = workspace_fingerprint(&niri);
            let changed = new_fingerprint != fingerprint;
            fingerprint = new_fingerprint;
            let binds = focus_may_change
                .then(|| dynamic_binds(focused_app_id(niri.windows.windows.values())));
            (binds, changed)
        };
        if workspaces_changed {
            // The reconcile thread lives as long as the daemon.
            let _ = reconcile.send(());
        }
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
        match request {
            DaemonRequest::Pinned { watch: true } => {
                lock(&self.pins).watch(stream);
                return;
            }
            DaemonRequest::Project { watch: true } => {
                let mut projects = lock(&self.projects);
                let reply = self.project_reply(&projects.memory);
                projects.watchers.add(stream, &reply);
                return;
            }
            _ => {}
        }
        let reply = self.handle(request).unwrap_or_else(|e| {
            log::error!("{e:#}");
            DaemonReply {
                error: Some(format!("{e:#}")),
                ..DaemonReply::default()
            }
        });
        if let Err(e) = write_line(&mut stream, &reply) {
            log::warn!("replying: {e:#}");
        }
    }

    fn handle(&self, request: DaemonRequest) -> Result<DaemonReply> {
        let done = DaemonReply::default();
        match request {
            DaemonRequest::Focus { slot } => {
                let slot = Slot::parse(&slot).ok_or_else(|| anyhow!("not a slot: {slot}"))?;
                let _operations = lock(&self.operations);
                let pinned = lock(&self.pins).list();
                let project = lock(&self.projects).memory.current().to_string();
                ops::summon(&project, slot, &self.snapshot()?, &pinned)?;
                Ok(done)
            }
            DaemonRequest::MoveColumn { slot } => {
                let slot = Slot::parse(&slot).ok_or_else(|| anyhow!("not a slot: {slot}"))?;
                let _operations = lock(&self.operations);
                let pinned = lock(&self.pins).list();
                let project = lock(&self.projects).memory.current().to_string();
                ops::move_column(&project, slot, &self.snapshot()?, &pinned)?;
                Ok(done)
            }
            DaemonRequest::MoveWorkspace { direction } => {
                let _operations = lock(&self.operations);
                let pinned = lock(&self.pins).list();
                ops::move_workspace(direction, &self.snapshot()?, &pinned)?;
                Ok(done)
            }
            DaemonRequest::SwitchProject { key } => {
                let Some(project) = self.project_list.by_key(key) else {
                    log::info!("no project on F{key}");
                    return Ok(self.project_reply(&lock(&self.projects).memory));
                };
                let _operations = lock(&self.operations);
                let snapshot = self.snapshot()?;
                let pinned = lock(&self.pins).list();
                let memory = {
                    let mut projects = lock(&self.projects);
                    projects.memory.record_snapshot(&snapshot);
                    if projects.memory.set_current(project) {
                        log::info!("project {project}");
                        let reply = self.project_reply(&projects.memory);
                        projects.watchers.tell(&reply);
                    }
                    projects.memory.clone()
                };
                ops::switch_project(project, &memory, &snapshot, &pinned)?;
                Ok(self.project_reply(&memory))
            }
            // A watching one is served by handle_connection.
            DaemonRequest::Project { .. } => Ok(self.project_reply(&lock(&self.projects).memory)),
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

    /// Asked from niri rather than taken from the event stream, which may
    /// not have caught up with the actions just sent: a workspace is named
    /// by id, and a stale view could rename one that has a name already.
    fn snapshot(&self) -> Result<Snapshot> {
        Snapshot::query()
    }

    fn project_reply(&self, memory: &ProjectMemory) -> DaemonReply {
        DaemonReply {
            project: Some(memory.current().to_string()),
            project_key: self.project_list.key_of(memory.current()),
            ..DaemonReply::default()
        }
    }

    /// Puts workspace names in order after workspace changes, once they
    /// settle.
    fn reconcile_loop(self: Arc<Self>, changes: Receiver<()>) {
        while changes.recv().is_ok() {
            thread::sleep(RECONCILE_DELAY);
            while changes.try_recv().is_ok() {}
            if let Err(e) = self.reconcile() {
                log::warn!("putting workspace names in order: {e:#}");
            }
        }
    }

    /// Renames the workspaces from before projects to `home/n`, unnames
    /// empty project workspaces that are not shown, and notes the slots
    /// shown.
    fn reconcile(&self) -> Result<()> {
        let _operations = lock(&self.operations);
        let snapshot = self.snapshot()?;
        {
            let mut projects = lock(&self.projects);
            if projects.memory.adopt_focused(&snapshot, &self.project_list) {
                log::info!("project {}", projects.memory.current());
                let reply = self.project_reply(&projects.memory);
                projects.watchers.tell(&reply);
            }
            projects.memory.record_snapshot(&snapshot);
        }
        let legacy = lock(&self.legacy).clone();
        let actions = plan_reconcile(&snapshot, &legacy, &declared_workspaces(&config_path()));
        for action in &actions {
            log::info!("{action}");
        }
        run_actions(&actions, false)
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
