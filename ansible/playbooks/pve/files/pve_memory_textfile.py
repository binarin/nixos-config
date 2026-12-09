#!/usr/bin/env python3
"""Emit node_exporter textfile metrics for zram devices and PVE guest memory cgroups.

Reads only /sys: no pct/qm and no /etc/pve, which can hang under memory
pressure, so guests are identified by vmid alone. Limits set to "max" (no
limit) are omitted rather than exported as +Inf.
"""
from __future__ import annotations

import dataclasses
import os
import sys
import tempfile
import time


SYS_ROOT = "/sys"
TEXTFILE_DEFAULT = "/var/lib/node_exporter"
OUTPUT_BASENAME = "pve_memory.prom"

# Field order of /sys/block/zram<id>/mm_stat, from the kernel's
# Documentation/admin-guide/blockdev/zram.rst. The first five are bytes, the
# rest page counts. Older kernels have fewer fields, newer ones may add more.
MM_STAT_FIELDS = (
    "orig_data_size",
    "compr_data_size",
    "mem_used_total",
    "mem_limit",
    "mem_used_max",
    "same_pages",
    "pages_compacted",
    "huge_pages",
    "huge_pages_since",
)

# Guest cgroups as PVE creates them: CTs through lxc.cgroup.dir.container,
# VMs as transient scopes of qemu-server.
GUEST_CGROUPS = (("ct", "lxc", ""), ("vm", "qemu.slice", ".scope"))


@dataclasses.dataclass(frozen=True)
class ZramDevice:
    device: str
    disksize: int | None
    mm_stat: dict
    comp_algorithm: str | None


@dataclasses.dataclass(frozen=True)
class GuestMemory:
    type: str  # "ct" or "vm"
    vmid: str
    current: int | None
    max: int | None  # None: no file, or "max"
    swap_current: int | None
    swap_max: int | None
    events: dict
    stat: dict
    pressure: dict  # {"some": seconds, "full": seconds}


def _read(path):
    """File contents, or None when it is missing or unreadable (a guest stopping)."""
    try:
        with open(path, encoding="ascii", errors="replace") as fh:
            return fh.read()
    except OSError:
        return None


def parse_int(text):
    """A single integer; None for a missing file or "max" (no limit)."""
    if text is None:
        return None
    text = text.strip()
    return int(text) if text.isdigit() else None


def parse_mm_stat(text):
    values = (text or "").split()
    return {
        name: int(value)
        for name, value in zip(MM_STAT_FIELDS, values)
        if value.isdigit()
    }


def parse_comp_algorithm(text):
    """The active algorithm, bracketed in "lzo lz4 [zstd]"."""
    words = (text or "").split()
    for word in words:
        if word.startswith("[") and word.endswith("]"):
            return word[1:-1]
    return words[0] if len(words) == 1 else None


def parse_flat_keyed(text):
    """memory.events / memory.stat ("key value" rows) as {key: int}."""
    result = {}
    for line in (text or "").splitlines():
        fields = line.split()
        if len(fields) == 2 and fields[1].isdigit():
            result[fields[0]] = int(fields[1])
    return result


def parse_pressure_totals(text):
    """memory.pressure totals as {"some": seconds, "full": seconds}."""
    result = {}
    for line in (text or "").splitlines():
        fields = line.split()
        if not fields:
            continue
        for field in fields[1:]:
            name, sep, value = field.partition("=")
            if sep and name == "total" and value.isdigit():
                result[fields[0]] = int(value) / 1e6
    return result


def read_zram_devices(sys_root=SYS_ROOT):
    block = os.path.join(sys_root, "block")
    try:
        names = sorted(n for n in os.listdir(block) if n.startswith("zram"))
    except FileNotFoundError:
        return []
    devices = []
    for name in names:
        path = os.path.join(block, name)
        devices.append(
            ZramDevice(
                device=name,
                disksize=parse_int(_read(os.path.join(path, "disksize"))),
                mm_stat=parse_mm_stat(_read(os.path.join(path, "mm_stat"))),
                comp_algorithm=parse_comp_algorithm(
                    _read(os.path.join(path, "comp_algorithm"))
                ),
            )
        )
    return devices


def read_guest(type_, vmid, path):
    def f(name):
        return _read(os.path.join(path, name))

    return GuestMemory(
        type=type_,
        vmid=vmid,
        current=parse_int(f("memory.current")),
        max=parse_int(f("memory.max")),
        swap_current=parse_int(f("memory.swap.current")),
        swap_max=parse_int(f("memory.swap.max")),
        events=parse_flat_keyed(f("memory.events")),
        stat=parse_flat_keyed(f("memory.stat")),
        pressure=parse_pressure_totals(f("memory.pressure")),
    )


def read_guests(sys_root=SYS_ROOT):
    guests = []
    for type_, parent, suffix in GUEST_CGROUPS:
        parent_path = os.path.join(sys_root, "fs/cgroup", parent)
        try:
            names = sorted(os.listdir(parent_path))
        except FileNotFoundError:
            continue
        for name in names:
            vmid = name
            if suffix:
                if not name.endswith(suffix):
                    continue
                vmid = name[: -len(suffix)]
            if not (vmid.isascii() and vmid.isdigit()):
                continue
            path = os.path.join(parent_path, name)
            if not os.path.isdir(path):
                continue
            guests.append(read_guest(type_, vmid, path))
    guests.sort(key=lambda g: (int(g.vmid), g.type))
    return guests


def _escape(value):
    return value.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n")


def _labels(**labels):
    return "{%s}" % ",".join(
        '%s="%s"' % (k, _escape(str(v))) for k, v in sorted(labels.items())
    )


def _format(value):
    if isinstance(value, float):
        return repr(value)
    return str(value)


def render_prom(zram_devices, guests, now):
    lines = []

    def family(name, kind, help_text, samples):
        samples = [(labels, value) for labels, value in samples if value is not None]
        if not samples:
            return
        lines.append("# HELP %s %s" % (name, help_text))
        lines.append("# TYPE %s %s" % (name, kind))
        for labels, value in samples:
            lines.append("%s%s %s" % (name, labels, _format(value)))

    def zram(name, help_text, value_of):
        family(
            "pve_memory_zram_" + name,
            "gauge",
            help_text,
            [(_labels(device=d.device), value_of(d)) for d in zram_devices],
        )

    family(
        "pve_memory_zram_info",
        "gauge",
        "zram device with its active compression algorithm.",
        [
            (_labels(device=d.device, comp_algorithm=d.comp_algorithm or ""), 1)
            for d in zram_devices
        ],
    )
    zram("disksize_bytes", "zram device size (uncompressed capacity).", lambda d: d.disksize)
    zram(
        "orig_data_bytes",
        "Uncompressed size of the data stored in zram (mm_stat orig_data_size).",
        lambda d: d.mm_stat.get("orig_data_size"),
    )
    zram(
        "compr_data_bytes",
        "Compressed size of the data stored in zram (mm_stat compr_data_size).",
        lambda d: d.mm_stat.get("compr_data_size"),
    )
    zram(
        "mem_used_total_bytes",
        "RAM used by zram, including allocator overhead (mm_stat mem_used_total).",
        lambda d: d.mm_stat.get("mem_used_total"),
    )
    zram(
        "mem_limit_bytes",
        "Limit on the RAM zram may use, 0 for no limit (mm_stat mem_limit).",
        lambda d: d.mm_stat.get("mem_limit"),
    )
    zram(
        "mem_used_max_bytes",
        "Peak RAM used by zram (mm_stat mem_used_max).",
        lambda d: d.mm_stat.get("mem_used_max"),
    )
    zram(
        "same_pages",
        "Pages filled with one repeated value, stored without memory (mm_stat same_pages).",
        lambda d: d.mm_stat.get("same_pages"),
    )
    zram(
        "huge_pages",
        "Incompressible pages stored uncompressed (mm_stat huge_pages).",
        lambda d: d.mm_stat.get("huge_pages"),
    )

    def guest(name, kind, help_text, value_of):
        family(
            "pve_memory_guest_" + name,
            kind,
            help_text,
            [(_labels(type=g.type, vmid=g.vmid), value_of(g)) for g in guests],
        )

    guest("current_bytes", "gauge", "Guest cgroup memory.current.", lambda g: g.current)
    guest(
        "max_bytes",
        "gauge",
        'Guest cgroup memory.max; absent when "max" (no limit).',
        lambda g: g.max,
    )
    guest(
        "swap_current_bytes",
        "gauge",
        "Guest cgroup memory.swap.current.",
        lambda g: g.swap_current,
    )
    guest(
        "swap_max_bytes",
        "gauge",
        'Guest cgroup memory.swap.max; absent when "max" (no limit).',
        lambda g: g.swap_max,
    )
    guest(
        "anon_bytes",
        "gauge",
        "Anonymous memory of the guest cgroup (memory.stat anon).",
        lambda g: g.stat.get("anon"),
    )
    guest(
        "file_bytes",
        "gauge",
        "Page cache of the guest cgroup (memory.stat file).",
        lambda g: g.stat.get("file"),
    )
    family(
        "pve_memory_guest_events_total",
        "counter",
        "Guest cgroup memory.events counters by event.",
        [
            (_labels(type=g.type, vmid=g.vmid, event=event), value)
            for g in guests
            for event, value in sorted(g.events.items())
        ],
    )
    guest(
        "pressure_waiting_seconds_total",
        "counter",
        "Time some guest tasks stalled on memory (memory.pressure some total).",
        lambda g: g.pressure.get("some"),
    )
    guest(
        "pressure_stalled_seconds_total",
        "counter",
        "Time all guest tasks stalled on memory (memory.pressure full total).",
        lambda g: g.pressure.get("full"),
    )

    family(
        "pve_memory_textfile_timestamp_seconds",
        "gauge",
        "Time of the last successful pve-memory-textfile run.",
        [("", "%.0f" % now)],
    )
    return "\n".join(lines) + "\n"


def collect(sys_root=SYS_ROOT, now=None):
    if now is None:
        now = time.time()
    return render_prom(read_zram_devices(sys_root), read_guests(sys_root), now)


def _atomic_write(path, content):
    directory = os.path.dirname(path) or "."
    fd, tmp = tempfile.mkstemp(dir=directory, prefix=".pve_memory.", suffix=".tmp")
    try:
        with os.fdopen(fd, "w") as fh:
            fh.write(content)
        os.chmod(tmp, 0o644)
        os.replace(tmp, path)
    except BaseException:
        try:
            os.unlink(tmp)
        except OSError:
            pass
        raise


def main(argv=None):
    argv = list(sys.argv[1:] if argv is None else argv)
    textfile_dir = argv[0] if argv else TEXTFILE_DEFAULT
    try:
        _atomic_write(os.path.join(textfile_dir, OUTPUT_BASENAME), collect())
    except Exception as exc:
        print("pve-memory-textfile: failed: %s" % exc, file=sys.stderr)
        raise


if __name__ == "__main__":
    main()
