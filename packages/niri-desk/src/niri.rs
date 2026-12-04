//! Talking to niri: snapshots of its state and the actions niri-desk sends.

use std::collections::{BTreeMap, HashMap};
use std::fmt;

use anyhow::{Context, Result, anyhow, bail};
use niri_ipc::socket::Socket;
use niri_ipc::{
    Action, Output, Request, Response, SizeChange, Window, Workspace, WorkspaceReferenceArg,
};
use serde::{Deserialize, Serialize};

/// What placement and routing look at: outputs by connector, workspaces and
/// windows.
#[derive(Debug, Clone, Default)]
pub struct Snapshot {
    pub outputs: HashMap<String, Output>,
    pub workspaces: Vec<Workspace>,
    pub windows: Vec<Window>,
}

impl Snapshot {
    pub fn query() -> Result<Snapshot> {
        let outputs = query_outputs()?;
        let workspaces = match request(Request::Workspaces)? {
            Response::Workspaces(workspaces) => workspaces,
            other => bail!("unexpected reply to Workspaces: {other:?}"),
        };
        let windows = match request(Request::Windows)? {
            Response::Windows(windows) => windows,
            other => bail!("unexpected reply to Windows: {other:?}"),
        };
        Ok(Snapshot {
            outputs,
            workspaces,
            windows,
        })
    }

    /// Logical width of an enabled output.
    pub fn width(&self, connector: &str) -> Option<u32> {
        Some(self.outputs.get(connector)?.logical?.width)
    }

    pub fn workspace(&self, name: &str) -> Option<&Workspace> {
        self.workspaces
            .iter()
            .find(|ws| ws.name.as_deref() == Some(name))
    }

    pub fn focused_workspace(&self) -> Option<&Workspace> {
        self.workspaces.iter().find(|ws| ws.is_focused)
    }

    pub fn has_windows(&self, ws: &Workspace) -> bool {
        self.windows.iter().any(|w| w.workspace_id == Some(ws.id))
    }

    /// The last workspace of the output, which niri keeps empty and unnamed
    /// for new windows.
    pub fn bottom_workspace(&self, connector: &str) -> Option<&Workspace> {
        self.workspaces
            .iter()
            .filter(|ws| ws.output.as_deref() == Some(connector))
            .max_by_key(|ws| ws.idx)
    }

    /// Whether the workspace currently shown on the output has no windows.
    /// An output without an active workspace counts as empty.
    pub fn shows_empty(&self, connector: &str) -> bool {
        let active = self
            .workspaces
            .iter()
            .find(|ws| ws.is_active && ws.output.as_deref() == Some(connector));
        match active {
            None => true,
            Some(ws) => !self.has_windows(ws),
        }
    }
}

/// The "make model serial" name kanshi matches outputs on.
pub fn description(output: &Output) -> String {
    let serial = match output.serial.as_deref() {
        Some(serial) if !serial.is_empty() => serial,
        _ => "Unknown",
    };
    format!("{} {} {}", output.make, output.model, serial)
}

/// Connector of the enabled output given by connector name or description.
pub fn connector(outputs: &HashMap<String, Output>, name: &str) -> Option<String> {
    let mut connectors: Vec<&String> = outputs.keys().collect();
    connectors.sort();
    connectors.into_iter().find_map(|conn| {
        let output = &outputs[conn];
        let matches = name == conn.as_str() || name == description(output);
        (matches && output.logical.is_some()).then(|| conn.clone())
    })
}

/// Position, size and scale of an output: x, y, width, height, scale.
pub type Geometry = (i32, i32, u32, u32, f64);

pub fn geometry(outputs: &HashMap<String, Output>) -> BTreeMap<String, Geometry> {
    outputs
        .iter()
        .filter_map(|(conn, output)| {
            let l = output.logical?;
            Some((conn.clone(), (l.x, l.y, l.width, l.height, l.scale)))
        })
        .collect()
}

/// A direction to the neighbouring monitor, as niri's
/// `move-workspace-to-monitor-*` actions take it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, clap::ValueEnum)]
#[serde(rename_all = "kebab-case")]
pub enum Direction {
    Left,
    Right,
    Up,
    Down,
}

impl fmt::Display for Direction {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Direction::Left => "left",
            Direction::Right => "right",
            Direction::Up => "up",
            Direction::Down => "down",
        })
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum DeskAction {
    /// Moves the focused workspace to the neighbouring monitor; focus
    /// follows it.
    MoveFocusedWorkspace {
        direction: Direction,
    },
    MoveWorkspaceToMonitor {
        workspace: String,
        output: String,
    },
    MoveWorkspaceToIndex {
        workspace: String,
        index: usize,
    },
    SetWindowWidth {
        id: u64,
        proportion: f64,
    },
    FocusWorkspace {
        workspace: String,
    },
    FocusMonitor {
        output: String,
    },
    SetWorkspaceName {
        id: u64,
        name: String,
    },
    UnsetWorkspaceName {
        id: u64,
    },
    /// Moves the focused column there; focus follows it.
    MoveColumnToWorkspace {
        workspace: String,
    },
}

impl DeskAction {
    fn to_niri(&self) -> Action {
        let name = |workspace: &String| WorkspaceReferenceArg::Name(workspace.clone());
        match self {
            DeskAction::MoveFocusedWorkspace { direction } => match direction {
                Direction::Left => Action::MoveWorkspaceToMonitorLeft {},
                Direction::Right => Action::MoveWorkspaceToMonitorRight {},
                Direction::Up => Action::MoveWorkspaceToMonitorUp {},
                Direction::Down => Action::MoveWorkspaceToMonitorDown {},
            },
            DeskAction::MoveWorkspaceToMonitor { workspace, output } => {
                Action::MoveWorkspaceToMonitor {
                    output: output.clone(),
                    reference: Some(name(workspace)),
                }
            }
            DeskAction::MoveWorkspaceToIndex { workspace, index } => Action::MoveWorkspaceToIndex {
                index: *index,
                reference: Some(name(workspace)),
            },
            DeskAction::SetWindowWidth { id, proportion } => Action::SetWindowWidth {
                id: Some(*id),
                change: SizeChange::SetProportion(proportion * 100.0),
            },
            DeskAction::FocusWorkspace { workspace } => Action::FocusWorkspace {
                reference: name(workspace),
            },
            DeskAction::FocusMonitor { output } => Action::FocusMonitor {
                output: output.clone(),
            },
            DeskAction::SetWorkspaceName { id, name } => Action::SetWorkspaceName {
                name: name.clone(),
                workspace: Some(WorkspaceReferenceArg::Id(*id)),
            },
            DeskAction::UnsetWorkspaceName { id } => Action::UnsetWorkspaceName {
                reference: Some(WorkspaceReferenceArg::Id(*id)),
            },
            DeskAction::MoveColumnToWorkspace { workspace } => Action::MoveColumnToWorkspace {
                reference: name(workspace),
                focus: true,
            },
        }
    }

    pub fn run(&self) -> Result<()> {
        match request(Request::Action(self.to_niri()))? {
            Response::Handled => Ok(()),
            other => bail!("unexpected reply to {self}: {other:?}"),
        }
    }
}

/// Written as the `niri msg action` arguments that do the same; `niri msg`
/// has no way to refer to a workspace by id, written `id:N` here.
impl fmt::Display for DeskAction {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            DeskAction::MoveFocusedWorkspace { direction } => {
                write!(f, "move-workspace-to-monitor-{direction}")
            }
            DeskAction::MoveWorkspaceToMonitor { workspace, output } => {
                write!(
                    f,
                    "move-workspace-to-monitor --reference {workspace} {output}"
                )
            }
            DeskAction::MoveWorkspaceToIndex { workspace, index } => {
                write!(f, "move-workspace-to-index --reference {workspace} {index}")
            }
            DeskAction::SetWindowWidth { id, proportion } => {
                write!(f, "set-window-width --id {id} {:.3}%", proportion * 100.0)
            }
            DeskAction::FocusWorkspace { workspace } => write!(f, "focus-workspace {workspace}"),
            DeskAction::FocusMonitor { output } => write!(f, "focus-monitor {output}"),
            DeskAction::SetWorkspaceName { id, name } => {
                write!(f, "set-workspace-name --workspace id:{id} {name}")
            }
            DeskAction::UnsetWorkspaceName { id } => write!(f, "unset-workspace-name id:{id}"),
            DeskAction::MoveColumnToWorkspace { workspace } => {
                write!(f, "move-column-to-workspace {workspace}")
            }
        }
    }
}

/// Runs the actions in order, stopping at the first failure; with `dry_run`
/// prints them instead.
pub fn run_actions(actions: &[DeskAction], dry_run: bool) -> Result<()> {
    for action in actions {
        if dry_run {
            println!("niri msg action {action}");
        } else {
            log::debug!("{action}");
            action.run()?;
        }
    }
    Ok(())
}

/// One request on its own connection to niri.
pub fn request(request: Request) -> Result<Response> {
    let mut socket = Socket::connect().context("connecting to niri")?;
    socket
        .send(request)
        .context("talking to niri")?
        .map_err(|message| anyhow!("niri: {message}"))
}

pub fn query_outputs() -> Result<HashMap<String, Output>> {
    match request(Request::Outputs)? {
        Response::Outputs(outputs) => Ok(outputs),
        other => bail!("unexpected reply to Outputs: {other:?}"),
    }
}

#[cfg(test)]
pub mod tests {
    use super::*;
    use niri_ipc::{LogicalOutput, Transform, WindowLayout};

    pub fn output(
        make: &str,
        model: &str,
        serial: Option<&str>,
        x: i32,
        y: i32,
        width: u32,
    ) -> Output {
        Output {
            name: String::new(),
            make: make.into(),
            model: model.into(),
            serial: serial.map(String::from),
            physical_size: None,
            modes: vec![],
            current_mode: None,
            is_custom_mode: false,
            vrr_supported: false,
            vrr_enabled: false,
            logical: Some(LogicalOutput {
                x,
                y,
                width,
                height: 1000,
                scale: 1.0,
                transform: Transform::Normal,
            }),
        }
    }

    pub fn workspace(id: u64, name: &str, output: &str, is_active: bool) -> Workspace {
        Workspace {
            id,
            idx: 1,
            name: Some(name.into()),
            output: Some(output.into()),
            is_urgent: false,
            is_active,
            is_focused: false,
            active_window_id: None,
        }
    }

    pub fn window(id: u64, workspace_id: u64, column: usize, tile_width: f64) -> Window {
        Window {
            id,
            title: None,
            app_id: None,
            pid: None,
            workspace_id: Some(workspace_id),
            is_focused: false,
            is_floating: false,
            is_urgent: false,
            layout: WindowLayout {
                pos_in_scrolling_layout: Some((column, 1)),
                tile_size: (tile_width, 500.0),
                window_size: (tile_width as i32, 500),
                tile_pos_in_workspace_view: None,
                window_offset_in_tile: (0.0, 0.0),
            },
            focus_timestamp: None,
        }
    }

    #[test]
    fn description_defaults_missing_serial() {
        let o = output("Unknown", "Unknown", None, 0, 0, 100);
        assert_eq!(description(&o), "Unknown Unknown Unknown");
        let o = output("Dell Inc.", "DELL U4025QW", Some("J7Q6FP3"), 0, 0, 100);
        assert_eq!(description(&o), "Dell Inc. DELL U4025QW J7Q6FP3");
    }

    #[test]
    fn connector_matches_name_or_description_of_enabled_outputs() {
        let mut outputs = HashMap::new();
        outputs.insert("eDP-1".to_string(), output("LG", "X", Some("1"), 0, 0, 100));
        let mut off = output("Off", "Y", None, 0, 0, 100);
        off.logical = None;
        outputs.insert("DP-2".to_string(), off);
        assert_eq!(connector(&outputs, "eDP-1").as_deref(), Some("eDP-1"));
        assert_eq!(connector(&outputs, "LG X 1").as_deref(), Some("eDP-1"));
        assert_eq!(connector(&outputs, "DP-2"), None);
        assert_eq!(connector(&outputs, "nope"), None);
    }

    #[test]
    fn display_matches_niri_msg() {
        let a = DeskAction::SetWindowWidth {
            id: 7,
            proportion: 0.33333333,
        };
        assert_eq!(a.to_string(), "set-window-width --id 7 33.333%");
        let a = DeskAction::MoveWorkspaceToMonitor {
            workspace: "aux-0".into(),
            output: "eDP-1".into(),
        };
        assert_eq!(
            a.to_string(),
            "move-workspace-to-monitor --reference aux-0 eDP-1"
        );
    }
}
