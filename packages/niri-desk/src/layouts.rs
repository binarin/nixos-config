//! Per-output gaps and preset column widths from niri's config, and the
//! column width arithmetic that uses them.

use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

use anyhow::{Context, Result};
use kdl::{KdlDocument, KdlNode, KdlValue};
use niri_ipc::Output;

use crate::niri::description;

pub const DEFAULT_GAPS: f64 = 16.0;
pub const DEFAULT_PRESETS: [f64; 3] = [1.0 / 3.0, 1.0 / 2.0, 2.0 / 3.0];

/// Width changes smaller than this fraction leave the columns alone.
pub const WIDTH_TOLERANCE: f64 = 0.05;

#[derive(Debug, Clone, PartialEq)]
pub enum Preset {
    Proportion(f64),
    /// Width in logical pixels.
    Fixed(f64),
}

#[derive(Debug, Clone, PartialEq)]
pub struct LayoutSettings {
    pub gaps: f64,
    pub presets: Vec<Preset>,
}

impl Default for LayoutSettings {
    fn default() -> Self {
        LayoutSettings {
            gaps: DEFAULT_GAPS,
            presets: DEFAULT_PRESETS
                .iter()
                .map(|&p| Preset::Proportion(p))
                .collect(),
        }
    }
}

#[derive(Debug, Clone, Default)]
pub struct Layouts {
    default: LayoutSettings,
    /// `layout` block of each `output` node, by lowercased output name.
    outputs: HashMap<String, Option<KdlNode>>,
}

impl Layouts {
    /// Reads niri's config; a config that cannot be read gives the defaults.
    pub fn load(path: &Path) -> Layouts {
        match config_nodes(path) {
            Ok(nodes) => Layouts::from_nodes(&nodes),
            Err(e) => {
                log::warn!("reading {}: {e:#}", path.display());
                Layouts::default()
            }
        }
    }

    #[cfg(test)]
    pub fn from_text(text: &str) -> Layouts {
        Layouts::from_nodes(KdlDocument::parse(text).unwrap().nodes())
    }

    fn from_nodes(nodes: &[KdlNode]) -> Layouts {
        let mut layouts = Layouts::default();
        for node in nodes.iter().filter(|n| n.name().value() == "layout") {
            layouts.default = layout_settings(Some(node), &layouts.default);
        }
        for node in nodes.iter().filter(|n| n.name().value() == "output") {
            if let Some(name) = args(node).next() {
                layouts.outputs.insert(
                    value_string(name).to_lowercase(),
                    child(node, "layout").cloned(),
                );
            }
        }
        layouts
    }

    pub fn for_output(&self, connector: &str, output: &Output) -> LayoutSettings {
        let by = |name: String| self.outputs.get(&name.to_lowercase()).cloned().flatten();
        let layout = by(description(output)).or_else(|| by(connector.to_string()));
        layout_settings(layout.as_ref(), &self.default)
    }
}

/// The workspace names config.kdl declares, lowercased as niri compares
/// them; none for a config that cannot be read.
pub fn declared_workspaces(path: &Path) -> HashSet<String> {
    match config_nodes(path) {
        Ok(nodes) => declared_in(&nodes),
        Err(e) => {
            log::warn!("reading {}: {e:#}", path.display());
            HashSet::new()
        }
    }
}

fn declared_in(nodes: &[KdlNode]) -> HashSet<String> {
    nodes
        .iter()
        .filter(|n| n.name().value() == "workspace")
        .filter_map(|n| args(n).next())
        .map(|name| value_string(name).to_lowercase())
        .collect()
}

pub fn config_path() -> PathBuf {
    if let Some(path) = std::env::var_os("NIRI_CONFIG").filter(|p| !p.is_empty()) {
        return PathBuf::from(path);
    }
    let config_home = std::env::var_os("XDG_CONFIG_HOME")
        .filter(|p| !p.is_empty())
        .map(PathBuf::from)
        .unwrap_or_else(|| home_dir().join(".config"));
    config_home.join("niri").join("config.kdl")
}

pub fn home_dir() -> PathBuf {
    PathBuf::from(std::env::var_os("HOME").unwrap_or_else(|| "/".into()))
}

/// Top-level nodes of niri's config, with `include`s expanded. Missing files
/// are skipped, like niri does for the optional ones.
fn config_nodes(path: &Path) -> Result<Vec<KdlNode>> {
    let mut nodes = Vec::new();
    collect_nodes(path, &mut HashSet::new(), &mut nodes)?;
    Ok(nodes)
}

fn collect_nodes(path: &Path, seen: &mut HashSet<PathBuf>, out: &mut Vec<KdlNode>) -> Result<()> {
    let Ok(path) = path.canonicalize() else {
        return Ok(());
    };
    if !seen.insert(path.clone()) {
        return Ok(());
    }
    let text =
        std::fs::read_to_string(&path).with_context(|| format!("reading {}", path.display()))?;
    let doc = KdlDocument::parse(&text).with_context(|| format!("parsing {}", path.display()))?;
    for node in doc.nodes() {
        match (node.name().value(), args(node).next()) {
            ("include", Some(include)) => {
                let dir = path.parent().unwrap_or(Path::new("/"));
                collect_nodes(&dir.join(value_string(include)), seen, out)?;
            }
            _ => out.push(node.clone()),
        }
    }
    Ok(())
}

fn args(node: &KdlNode) -> impl Iterator<Item = &KdlValue> {
    node.entries()
        .iter()
        .filter(|e| e.name().is_none())
        .map(|e| e.value())
}

fn child<'a>(node: &'a KdlNode, name: &str) -> Option<&'a KdlNode> {
    node.children()?
        .nodes()
        .iter()
        .find(|c| c.name().value() == name)
}

fn value_string(value: &KdlValue) -> String {
    match value.as_string() {
        Some(s) => s.to_string(),
        None => value.to_string(),
    }
}

fn value_f64(value: &KdlValue) -> Option<f64> {
    value
        .as_float()
        .or_else(|| value.as_integer().map(|i| i as f64))
}

/// Gaps and preset column widths of a layout node, over `settings`.
fn layout_settings(layout: Option<&KdlNode>, settings: &LayoutSettings) -> LayoutSettings {
    let mut settings = settings.clone();
    let Some(layout) = layout else {
        return settings;
    };
    if let Some(gaps) = child(layout, "gaps")
        .and_then(|g| args(g).next())
        .and_then(value_f64)
    {
        settings.gaps = gaps;
    }
    if let Some(presets) = child(layout, "preset-column-widths") {
        settings.presets = presets
            .children()
            .map(|doc| doc.nodes())
            .unwrap_or_default()
            .iter()
            .filter_map(|p| {
                let value = value_f64(args(p).next()?)?;
                Some(match p.name().value() {
                    "fixed" => Preset::Fixed(value),
                    _ => Preset::Proportion(value),
                })
            })
            .collect();
    }
    settings
}

/// The proportion that makes a column `width` wide: niri's column width for
/// a proportion p is (W - gaps) * p - gaps.
pub fn proportion_of(width: f64, out_width: f64, gaps: f64) -> f64 {
    (width + gaps) / (out_width - gaps)
}

/// The preset column width closest (by ratio) to `proportion`.
pub fn snap(proportion: f64, settings: &LayoutSettings, out_width: f64) -> f64 {
    settings
        .presets
        .iter()
        .map(|preset| match *preset {
            Preset::Proportion(p) => p,
            Preset::Fixed(px) => proportion_of(px, out_width, settings.gaps),
        })
        .min_by(|a, b| {
            let distance = |p: f64| (p / proportion).ln().abs();
            distance(*a).total_cmp(&distance(*b))
        })
        .unwrap_or(proportion)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::niri::tests::output;

    #[test]
    fn declared_workspaces_are_lowercased_names() {
        let doc = KdlDocument::parse(
            r#"workspace "home/2"
            workspace "Home/3" { open-on-output "eDP-1"; }
            binds { Mod+1 { focus-workspace "home/1"; } }"#,
        )
        .unwrap();
        let declared = declared_in(doc.nodes());
        assert_eq!(
            declared,
            HashSet::from(["home/2".to_string(), "home/3".to_string()])
        );
        assert!(declared_workspaces(Path::new("/nonexistent")).is_empty());
    }

    fn close(a: f64, b: f64) -> bool {
        (a - b).abs() < 1e-9
    }

    #[test]
    fn proportion_of_inverts_niri_column_width() {
        // A 1/3 column on a 4096 wide output with 16 gaps is
        // (4096 - 16) / 3 - 16 = 1344 wide.
        assert!(close(proportion_of(1344.0, 4096.0, 16.0), 1.0 / 3.0));
        // Values from the Python implementation.
        assert!(close(proportion_of(1000.0, 1440.0, 6.0), 0.701534170153417));
    }

    #[test]
    fn snap_picks_closest_preset_by_ratio() {
        let laptop = LayoutSettings {
            gaps: 6.0,
            presets: vec![
                Preset::Proportion(0.5),
                Preset::Proportion(0.6666),
                Preset::Proportion(0.97),
            ],
        };
        assert_eq!(snap(0.701534170153417, &laptop, 1440.0), 0.6666);
        assert_eq!(snap(0.85, &laptop, 1440.0), 0.97);
        assert_eq!(snap(0.2, &laptop, 1440.0), 0.5);
        // Fixed presets are converted to proportions of the output:
        // (1000 + 16) / (2080 - 16) = 0.4922...
        let fixed = LayoutSettings {
            gaps: 16.0,
            presets: vec![Preset::Fixed(1000.0), Preset::Proportion(0.75)],
        };
        assert!(close(snap(0.45, &fixed, 2080.0), 1016.0 / 2064.0));
        let none = LayoutSettings {
            gaps: 16.0,
            presets: vec![],
        };
        assert_eq!(snap(0.45, &none, 2080.0), 0.45);
    }

    #[test]
    fn layouts_follow_includes_and_match_outputs() {
        let dir = std::env::temp_dir().join(format!("niri-desk-layouts-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(
            dir.join("config.kdl"),
            r#"
include "outputs.kdl"
include "missing.kdl"
layout {
  gaps 16
  preset-column-widths {
    proportion 0.3333
    fixed 1000
  }
}
window-rule {
  match app-id="firefox" at-startup=true
  open-floating true
}
"#,
        )
        .unwrap();
        std::fs::write(
            dir.join("outputs.kdl"),
            r##"
output "LG Display 0x06B1 0x002127A1" {
  layout {
    gaps 6
    tab-indicator {
      active-color "#93E0E3"
    }
    preset-column-widths {
      proportion 0.5
      proportion 0.97
    }
  }
}
output "dp-3" {
  layout {
    gaps 8
  }
}
output "HDMI-A-1" {
  scale 2
}
"##,
        )
        .unwrap();
        let layouts = Layouts::load(&dir.join("config.kdl"));
        std::fs::remove_dir_all(&dir).unwrap();

        let laptop = output("LG Display", "0x06B1", Some("0x002127A1"), 0, 0, 1440);
        assert_eq!(
            layouts.for_output("eDP-1", &laptop),
            LayoutSettings {
                gaps: 6.0,
                presets: vec![Preset::Proportion(0.5), Preset::Proportion(0.97)],
            }
        );
        let other = output("Some", "Monitor", None, 0, 0, 1440);
        // Matched by connector, case-insensitively; presets from the global layout.
        assert_eq!(
            layouts.for_output("DP-3", &other),
            LayoutSettings {
                gaps: 8.0,
                presets: vec![Preset::Proportion(0.3333), Preset::Fixed(1000.0)],
            }
        );
        // An output node without a layout block gets the global layout.
        assert_eq!(
            layouts.for_output("HDMI-A-1", &other),
            LayoutSettings {
                gaps: 16.0,
                presets: vec![Preset::Proportion(0.3333), Preset::Fixed(1000.0)],
            }
        );
    }

    #[test]
    fn unreadable_config_gives_defaults() {
        let layouts = Layouts::load(Path::new("/nonexistent/niri/config.kdl"));
        let other = output("Some", "Monitor", None, 0, 0, 1440);
        assert_eq!(
            layouts.for_output("DP-1", &other),
            LayoutSettings::default()
        );
    }
}
