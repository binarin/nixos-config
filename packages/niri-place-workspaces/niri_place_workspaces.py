"""Move niri's named workspaces to the outputs of the current desk.

aux-0 goes to the laptop panel, aux-9 to the third display, all other named
workspaces to the primary output. Without a laptop or third output, those
workspaces go to the primary output too.

Columns of a workspace that ended up on an output of a different width are
resized: back to the width the column had the last time it was on an output
this wide, or else to about the same width in logical pixels, snapped to the
nearest preset column width of the new output (from niri's config). Output
widths are remembered between runs, so this also covers workspaces niri
itself moved when an output went away.

Outputs are given as connector names (eDP-1) or as "make model serial"
descriptions, the ones kanshi matches on.

With --watch it instead follows niri's event stream: when niri reloads its
config it re-applies its output settings, undoing kanshi's, so if the
outputs no longer match what they were after the last placement this runs
`kanshictl reload`.
"""

import argparse
import json
import math
import os
import subprocess
import sys
import time
from pathlib import Path

import kdl

NIRI = "niri"

DEFAULT_GAPS = 16.0
DEFAULT_PRESETS = [1 / 3, 1 / 2, 2 / 3]

# Width changes smaller than this leave the columns alone.
WIDTH_TOLERANCE = 0.05


def niri_json(*args):
    out = subprocess.run(
        [NIRI, "msg", "-j", *args], check=True, capture_output=True, text=True
    ).stdout
    return json.loads(out)


DRY_RUN = False


def niri_action(*args):
    if DRY_RUN:
        print("niri msg action", *args)
        return
    subprocess.run([NIRI, "msg", "action", *args], check=True)


def description(output):
    return " ".join(
        [output["make"], output["model"], output.get("serial") or "Unknown"]
    )


def connector(outputs, name):
    if not name:
        return None
    for conn, output in outputs.items():
        if name in (conn, description(output)):
            return conn
    return None


def config_path():
    if os.environ.get("NIRI_CONFIG"):
        return Path(os.environ["NIRI_CONFIG"])
    xdg = os.environ.get("XDG_CONFIG_HOME") or Path.home() / ".config"
    return Path(xdg) / "niri" / "config.kdl"


def config_nodes(path, seen=None):
    """Top-level nodes of niri's config, includes expanded."""
    seen = seen if seen is not None else set()
    path = path.resolve()
    if path in seen or not path.exists():
        return
    seen.add(path)
    for node in kdl.parse(path.read_text()).nodes:
        if node.name == "include" and node.args:
            yield from config_nodes(path.parent / node.args[0], seen)
        else:
            yield node


def child(node, name):
    for c in node.nodes:
        if c.name == name:
            return c
    return None


def layout_settings(layout, settings):
    """Gaps and preset column widths from a layout node, over settings."""
    if layout is None:
        return settings
    settings = dict(settings)
    gaps = child(layout, "gaps")
    if gaps is not None and gaps.args:
        settings["gaps"] = float(gaps.args[0])
    presets = child(layout, "preset-column-widths")
    if presets is not None:
        settings["presets"] = [
            (p.name, float(p.args[0])) for p in presets.nodes if p.args
        ]
    return settings


class Layouts:
    """Per-output gaps and preset column widths from niri's config."""

    def __init__(self, path):
        self.default = {
            "gaps": DEFAULT_GAPS,
            "presets": [("proportion", p) for p in DEFAULT_PRESETS],
        }
        self.outputs = {}
        try:
            nodes = list(config_nodes(path))
        except Exception as e:
            print(f"niri-place-workspaces: reading {path}: {e}", file=sys.stderr)
            return
        for node in nodes:
            if node.name == "layout":
                self.default = layout_settings(node, self.default)
        for node in nodes:
            if node.name == "output" and node.args:
                self.outputs[str(node.args[0]).lower()] = child(node, "layout")

    def for_output(self, conn, output):
        layout = self.outputs.get(description(output).lower())
        if layout is None:
            layout = self.outputs.get(conn.lower())
        return layout_settings(layout, self.default)


def proportion_of(width, out_width, gaps):
    """niri's column width for a proportion p is (W - gaps) * p - gaps."""
    return (width + gaps) / (out_width - gaps)


def snap(proportion, settings, out_width):
    presets = []
    for kind, value in settings["presets"]:
        if kind == "fixed":
            value = proportion_of(value, out_width, settings["gaps"])
        presets.append(value)
    if not presets:
        return proportion
    return min(presets, key=lambda p: abs(math.log(p / proportion)))


def state_path():
    runtime = os.environ.get("XDG_RUNTIME_DIR", "/tmp")
    socket = Path(os.environ.get("NIRI_SOCKET", "niri")).name
    return Path(runtime) / f"niri-place-workspaces.{socket}.json"


def load_state():
    try:
        state = json.loads(state_path().read_text())
    except (OSError, ValueError):
        state = {}
    state.setdefault("workspaces", {})
    state.setdefault("windows", {})
    return state


def save_state(state):
    if DRY_RUN:
        return
    path = state_path()
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(state))
    tmp.replace(path)


def geometry(outputs):
    return {
        conn: [o["logical"][k] for k in ("x", "y", "width", "height", "scale")]
        for conn, o in outputs.items()
        if o.get("logical")
    }


def watch():
    proc = subprocess.Popen(
        [NIRI, "msg", "-j", "event-stream"], stdout=subprocess.PIPE, text=True
    )
    initial = True
    for line in proc.stdout:
        event = json.loads(line)
        if "ConfigLoaded" not in event:
            continue
        # The stream starts with the current state, not a reload.
        if initial:
            initial = False
            continue
        if event["ConfigLoaded"].get("failed"):
            continue
        time.sleep(0.5)
        expected = load_state().get("outputs")
        if expected and geometry(niri_json("outputs")) != expected:
            print("outputs changed by a config reload, reapplying kanshi", flush=True)
            subprocess.run(["kanshictl", "reload"])
    sys.exit(proc.wait())


def main():
    if sys.argv[1:] == ["--watch"]:
        watch()
        return

    parser = argparse.ArgumentParser(prog="niri-place-workspaces")
    parser.add_argument("--primary", required=True)
    parser.add_argument("--laptop")
    parser.add_argument("--third")
    parser.add_argument(
        "--settle",
        type=float,
        default=1.0,
        help="seconds to wait for windows to settle after an output change",
    )
    parser.add_argument("--dry-run", action="store_true")
    args = parser.parse_args()
    global DRY_RUN
    DRY_RUN = args.dry_run

    # kanshi runs this right after changing outputs; let clients resize to
    # the new layout first, the column widths are read from their sizes.
    if not DRY_RUN:
        time.sleep(args.settle)

    outputs = niri_json("outputs")
    primary = connector(outputs, args.primary)
    if primary is None:
        sys.exit(f"niri-place-workspaces: no output {args.primary}")
    laptop = connector(outputs, args.laptop) or primary
    third = connector(outputs, args.third) or primary

    def target(name):
        return {"aux-0": laptop, "aux-9": third}.get(name, primary)

    def width(conn):
        return outputs[conn]["logical"]["width"]

    layouts = Layouts(config_path())
    workspaces = niri_json("workspaces")
    windows = niri_json("windows")
    state = load_state()

    focused = next((w for w in workspaces if w["is_focused"]), None)

    # Named workspaces in the order they are declared in config.kdl, which
    # is the order niri gave them their ids.
    named = sorted((w for w in workspaces if w["name"]), key=lambda w: w["id"])

    # Column proportions before anything moves: one window per column.
    columns = {}
    for win in windows:
        pos = (win.get("layout") or {}).get("pos_in_scrolling_layout")
        if pos:
            key = (win["workspace_id"], pos[0])
            columns.setdefault(key, win)

    resizes = []
    for ws in named:
        src, dst = ws["output"], target(ws["name"])
        if src not in outputs:
            continue
        old_width = state["workspaces"].get(ws["name"], width(src))
        new_width = width(dst)
        if abs(new_width - old_width) <= WIDTH_TOLERANCE * old_width:
            continue
        src_settings = layouts.for_output(src, outputs[src])
        dst_settings = layouts.for_output(dst, outputs[dst])
        for (ws_id, _), win in columns.items():
            if ws_id != ws["id"]:
                continue
            tile_width = win["layout"]["tile_size"][0]
            # niri keeps proportions when it moves a workspace, so this is
            # also the proportion on the output it was last placed on.
            p = proportion_of(tile_width, width(src), src_settings["gaps"])
            seen = state["windows"].setdefault(str(win["id"]), {})
            seen[str(old_width)] = p
            new_p = seen.get(str(new_width))
            if new_p is None:
                gaps = src_settings["gaps"]
                px = p * (old_width - gaps) - gaps
                new_p = snap(
                    proportion_of(px, new_width, dst_settings["gaps"]),
                    dst_settings,
                    new_width,
                )
            resizes.append((win["id"], new_p))

    for ws in named:
        if ws["output"] != target(ws["name"]):
            niri_action(
                "move-workspace-to-monitor",
                "--reference",
                ws["name"],
                target(ws["name"]),
            )

    # Keep the declared order on every output, named workspaces first.
    next_index = {}
    for ws in named:
        out = target(ws["name"])
        idx = next_index.get(out, 1)
        niri_action("move-workspace-to-index", "--reference", ws["name"], str(idx))
        next_index[out] = idx + 1

    for win_id, p in resizes:
        niri_action("set-window-width", "--id", str(win_id), f"{p * 100:.3f}%")

    state["workspaces"] = {ws["name"]: width(target(ws["name"])) for ws in named}
    state["outputs"] = geometry(outputs)
    alive = {str(win["id"]) for win in windows}
    state["windows"] = {k: v for k, v in state["windows"].items() if k in alive}
    save_state(state)

    if focused and focused["name"]:
        niri_action("focus-workspace", focused["name"])
    elif focused and focused["output"] in outputs:
        niri_action("focus-monitor", focused["output"])


if __name__ == "__main__":
    main()
