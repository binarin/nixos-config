#!/usr/bin/env python3
"""Emit node_exporter textfile metrics mapping PVE LXC volumes to CT identity."""
from __future__ import annotations

import dataclasses
import glob
import os
import subprocess
import sys
import tempfile


@dataclasses.dataclass(frozen=True)
class VolumeRecord:
    vmid: str
    guest: str
    slot: str              # "rootfs", "mp0", ...
    storage: str           # PVE storage ID, e.g. "local-zfs"
    volume: str            # basename, e.g. "subvol-112-disk-0"
    guest_mountpoint: str   # "/", "/data", ...


def parse_ct_config(vmid, text):
    guest = None
    vols = []
    for raw in text.splitlines():
        line = raw.strip()
        if not line or line.startswith("#") or ":" not in line:
            continue
        key, _, val = line.partition(":")
        key, val = key.strip(), val.strip()
        if key == "hostname":
            guest = val
            continue
        if key == "rootfs" or (key.startswith("mp") and key[2:].isdigit()):
            fields = val.split(",")
            first = fields[0]
            # bind mount (absolute path) or non-"storage:volume" entry -> skip
            if first.startswith("/") or ":" not in first:
                continue
            storage, _, volume = first.partition(":")
            volume = volume.split("/")[-1]
            mp = "/"
            for f in fields[1:]:
                if f.startswith("mp="):
                    mp = f[3:]
            vols.append((key, storage, volume, mp))
    if not guest:
        guest = "ct-%s" % vmid
    return [
        VolumeRecord(vmid, guest, slot, storage, vol, mp)
        for (slot, storage, vol, mp) in vols
    ]


def parse_storage_cfg(text):
    """Map each zfspool storage ID in storage.cfg to its ZFS pool dataset.

    Proxmox numbers disks per storage, so a volume name is unique only
    together with its storage.
    """
    pools = {}
    current = None
    for raw in text.splitlines():
        if not raw.strip() or raw.lstrip().startswith("#"):
            continue
        if not raw[0].isspace():
            kind, _, storage_id = raw.partition(":")
            current = storage_id.strip() if kind.strip() == "zfspool" else None
            continue
        if current is None:
            continue
        key, _, val = raw.strip().partition(" ")
        if key == "pool":
            pools[current] = val.strip().rstrip("/")
    return pools


_HELP = "# HELP pve_lxc_volume_info Mapping of PVE LXC volumes to container identity."
_TYPE = "# TYPE pve_lxc_volume_info gauge"
_UNMOUNTED = {"", "-", "none", "legacy"}


def parse_zfs_list(output):
    mapping = {}
    for line in output.splitlines():
        if not line.strip():
            continue
        parts = line.split("\t")
        if len(parts) < 2:
            parts = line.split()
        if len(parts) < 2:
            continue
        name, mountpoint = parts[0], parts[1]
        mapping[name] = mountpoint
    return mapping


def _escape(value):
    return value.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n")


def render_prom(records, zfs_map, pools):
    lines = [_HELP, _TYPE]
    seen = set()
    for r in records:
        pool = pools.get(r.storage)
        if pool is None:
            continue
        dataset = "%s/%s" % (pool, r.volume)
        mountpoint = zfs_map.get(dataset)
        if mountpoint is None or mountpoint in _UNMOUNTED:
            continue
        labels = {
            "vmid": r.vmid,
            "guest": r.guest,
            "dataset": dataset,
            "pool": dataset.split("/")[0],
            "slot": r.slot,
            "guest_mountpoint": r.guest_mountpoint,
            "mountpoint": mountpoint,
        }
        items = tuple(sorted(labels.items()))
        if items in seen:
            continue
        seen.add(items)
        label_str = ",".join('%s="%s"' % (k, _escape(v)) for k, v in items)
        lines.append("pve_lxc_volume_info{%s} 1" % label_str)
    return "\n".join(lines) + "\n"


TEXTFILE_DEFAULT = "/var/lib/node_exporter"
CONF_GLOB = "/etc/pve/lxc/*.conf"
STORAGE_CFG = "/etc/pve/storage.cfg"
OUTPUT_BASENAME = "pve_lxc_volumes.prom"


def collect(conf_paths, zfs_list_output, storage_cfg_text):
    zfs_map = parse_zfs_list(zfs_list_output)
    pools = parse_storage_cfg(storage_cfg_text)
    records = []
    for path in conf_paths:
        vmid = os.path.basename(path)
        if vmid.endswith(".conf"):
            vmid = vmid[: -len(".conf")]
        with open(path, encoding="utf-8") as fh:
            records.extend(parse_ct_config(vmid, fh.read()))
    return render_prom(records, zfs_map, pools)


def _run_zfs_list():
    return subprocess.run(
        ["zfs", "list", "-H", "-o", "name,mountpoint"],
        check=True,
        capture_output=True,
        text=True,
    ).stdout


def _atomic_write(path, content):
    directory = os.path.dirname(path) or "."
    fd, tmp = tempfile.mkstemp(dir=directory, prefix=".pve_lxc_volumes.", suffix=".tmp")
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
        conf_paths = sorted(glob.glob(CONF_GLOB))
        with open(STORAGE_CFG, encoding="utf-8") as fh:
            storage_cfg_text = fh.read()
        content = collect(conf_paths, _run_zfs_list(), storage_cfg_text)
        _atomic_write(os.path.join(textfile_dir, OUTPUT_BASENAME), content)
    except Exception as exc:
        print("pve-lxc-volume-textfile: failed: %s" % exc, file=sys.stderr)
        raise


if __name__ == "__main__":
    main()
