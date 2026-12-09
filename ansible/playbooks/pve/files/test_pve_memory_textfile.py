import unittest
import os
import stat
import tempfile
import pve_memory_textfile as m


def write_tree(root, files):
    for rel, content in files.items():
        path = os.path.join(root, rel)
        os.makedirs(os.path.dirname(path), exist_ok=True)
        with open(path, "w") as fh:
            fh.write(content)


ZRAM0 = {
    "block/zram0/disksize": "16739467264\n",
    "block/zram0/mm_stat": "4004433920 1095306636 1123241984        0 1123557376    16589   126344    28966    46879\n",
    "block/zram0/comp_algorithm": "lzo-rle lzo lz4 lz4hc [zstd] deflate 842 \n",
}

EVENTS = "low 0\nhigh 0\nmax 12\noom 1\noom_kill 1\noom_group_kill 0\n"
PRESSURE = (
    "some avg10=0.00 avg60=0.11 avg300=0.06 total=2651489\n"
    "full avg10=0.00 avg60=0.11 avg300=0.06 total=2626048\n"
)
STAT = "anon 1048576\nfile 2097152\nkernel 4096\nshmem 0\n"


def guest_files(prefix, current="3145728\n", max_="4294967296\n", swap_max="max\n"):
    return {
        prefix + "/memory.current": current,
        prefix + "/memory.max": max_,
        prefix + "/memory.swap.current": "8192\n",
        prefix + "/memory.swap.max": swap_max,
        prefix + "/memory.events": EVENTS,
        prefix + "/memory.stat": STAT,
        prefix + "/memory.pressure": PRESSURE,
    }


class TestParsers(unittest.TestCase):
    def test_mm_stat_field_order(self):
        mm = m.parse_mm_stat(ZRAM0["block/zram0/mm_stat"])
        self.assertEqual(mm["orig_data_size"], 4004433920)
        self.assertEqual(mm["compr_data_size"], 1095306636)
        self.assertEqual(mm["mem_used_total"], 1123241984)
        self.assertEqual(mm["mem_limit"], 0)
        self.assertEqual(mm["mem_used_max"], 1123557376)
        self.assertEqual(mm["same_pages"], 16589)
        self.assertEqual(mm["huge_pages"], 28966)

    def test_mm_stat_fewer_fields(self):
        mm = m.parse_mm_stat("100 50 60 0 70 3\n")
        self.assertEqual(mm["same_pages"], 3)
        self.assertNotIn("huge_pages", mm)

    def test_mm_stat_more_fields(self):
        mm = m.parse_mm_stat("1 2 3 4 5 6 7 8 9 10 11\n")
        self.assertEqual(mm["huge_pages_since"], 9)
        self.assertEqual(len(mm), len(m.MM_STAT_FIELDS))

    def test_comp_algorithm(self):
        self.assertEqual(m.parse_comp_algorithm("lzo [lz4] zstd\n"), "lz4")
        self.assertEqual(m.parse_comp_algorithm("zstd\n"), "zstd")
        self.assertIsNone(m.parse_comp_algorithm(None))

    def test_limit_max_is_none(self):
        self.assertIsNone(m.parse_int("max\n"))
        self.assertEqual(m.parse_int("4294967296\n"), 4294967296)

    def test_pressure_totals_in_seconds(self):
        self.assertEqual(
            m.parse_pressure_totals(PRESSURE), {"some": 2.651489, "full": 2.626048}
        )

    def test_flat_keyed(self):
        self.assertEqual(m.parse_flat_keyed(EVENTS)["oom_kill"], 1)
        self.assertEqual(m.parse_flat_keyed(STAT)["file"], 2097152)


class TestReadTree(unittest.TestCase):
    def test_no_zram_no_guests(self):
        with tempfile.TemporaryDirectory() as root:
            write_tree(root, {"block/sda/size": "1\n"})
            self.assertEqual(m.read_zram_devices(root), [])
            self.assertEqual(m.read_guests(root), [])

    def test_reads_zram(self):
        with tempfile.TemporaryDirectory() as root:
            write_tree(root, ZRAM0)
            (dev,) = m.read_zram_devices(root)
            self.assertEqual(dev.device, "zram0")
            self.assertEqual(dev.disksize, 16739467264)
            self.assertEqual(dev.comp_algorithm, "zstd")
            self.assertEqual(dev.mm_stat["compr_data_size"], 1095306636)

    def test_reads_ct_and_vm_skips_others(self):
        with tempfile.TemporaryDirectory() as root:
            files = {}
            files.update(guest_files("fs/cgroup/lxc/112"))
            files.update(guest_files("fs/cgroup/qemu.slice/105.scope", max_="max\n"))
            files["fs/cgroup/lxc/monitor/memory.current"] = "1\n"
            files["fs/cgroup/qemu.slice/memory.current"] = "1\n"
            files["fs/cgroup/qemu.slice/105.slice/memory.current"] = "1\n"
            write_tree(root, files)
            guests = m.read_guests(root)
            self.assertEqual([(g.type, g.vmid) for g in guests], [("vm", "105"), ("ct", "112")])
            vm, ct = guests
            self.assertIsNone(vm.max)
            self.assertEqual(ct.max, 4294967296)
            self.assertIsNone(ct.swap_max)
            self.assertEqual(ct.swap_current, 8192)
            self.assertEqual(ct.events["max"], 12)
            self.assertEqual(ct.stat["anon"], 1048576)

    def test_missing_files_tolerated(self):
        with tempfile.TemporaryDirectory() as root:
            write_tree(root, {"fs/cgroup/lxc/112/memory.current": "42\n"})
            (g,) = m.read_guests(root)
            self.assertEqual(g.current, 42)
            self.assertIsNone(g.swap_current)
            self.assertEqual(g.events, {})


class TestRenderProm(unittest.TestCase):
    def _render(self, files):
        with tempfile.TemporaryDirectory() as root:
            write_tree(root, files)
            return m.collect(root, now=1700000000)

    def test_zram_metrics(self):
        out = self._render(ZRAM0)
        self.assertIn('pve_memory_zram_info{comp_algorithm="zstd",device="zram0"} 1', out)
        self.assertIn('pve_memory_zram_disksize_bytes{device="zram0"} 16739467264', out)
        self.assertIn('pve_memory_zram_orig_data_bytes{device="zram0"} 4004433920', out)
        self.assertIn('pve_memory_zram_compr_data_bytes{device="zram0"} 1095306636', out)
        self.assertIn('pve_memory_zram_mem_used_total_bytes{device="zram0"} 1123241984', out)
        self.assertIn('pve_memory_zram_mem_limit_bytes{device="zram0"} 0', out)
        self.assertIn('pve_memory_zram_mem_used_max_bytes{device="zram0"} 1123557376', out)
        self.assertIn('pve_memory_zram_same_pages{device="zram0"} 16589', out)
        self.assertIn('pve_memory_zram_huge_pages{device="zram0"} 28966', out)
        self.assertIn("# TYPE pve_memory_zram_orig_data_bytes gauge", out)

    def test_no_zram_no_zram_series(self):
        out = self._render({"block/sda/size": "1\n"})
        self.assertNotIn("zram", out)
        self.assertIn("pve_memory_textfile_timestamp_seconds 1700000000", out)
        self.assertTrue(out.endswith("\n"))

    def test_guest_metrics(self):
        out = self._render(guest_files("fs/cgroup/lxc/112"))
        labels = '{type="ct",vmid="112"}'
        self.assertIn("pve_memory_guest_current_bytes" + labels + " 3145728", out)
        self.assertIn("pve_memory_guest_max_bytes" + labels + " 4294967296", out)
        self.assertIn("pve_memory_guest_swap_current_bytes" + labels + " 8192", out)
        self.assertIn("pve_memory_guest_anon_bytes" + labels + " 1048576", out)
        self.assertIn("pve_memory_guest_file_bytes" + labels + " 2097152", out)
        self.assertIn(
            'pve_memory_guest_events_total{event="oom_kill",type="ct",vmid="112"} 1', out
        )
        self.assertIn(
            'pve_memory_guest_events_total{event="oom_group_kill",type="ct",vmid="112"} 0',
            out,
        )
        self.assertIn("# TYPE pve_memory_guest_events_total counter", out)
        self.assertIn(
            "pve_memory_guest_pressure_waiting_seconds_total" + labels + " 2.651489", out
        )
        self.assertIn(
            "pve_memory_guest_pressure_stalled_seconds_total" + labels + " 2.626048", out
        )

    def test_unlimited_omitted(self):
        out = self._render(guest_files("fs/cgroup/lxc/112", swap_max="max\n"))
        self.assertNotIn("pve_memory_guest_swap_max_bytes", out)
        out = self._render(guest_files("fs/cgroup/lxc/112", swap_max="0\n"))
        self.assertIn('pve_memory_guest_swap_max_bytes{type="ct",vmid="112"} 0', out)

    def test_each_family_declared_once(self):
        files = {}
        files.update(ZRAM0)
        files.update(guest_files("fs/cgroup/lxc/112"))
        files.update(guest_files("fs/cgroup/qemu.slice/105.scope"))
        out = self._render(files)
        types = [l for l in out.splitlines() if l.startswith("# TYPE ")]
        self.assertEqual(len(types), len(set(types)))
        self.assertEqual(out.count("pve_memory_guest_current_bytes{"), 2)


class TestAtomicWrite(unittest.TestCase):
    def test_writes_world_readable_without_leftovers(self):
        with tempfile.TemporaryDirectory() as d:
            path = os.path.join(d, "out.prom")
            m._atomic_write(path, "hello\n")
            with open(path) as fh:
                self.assertEqual(fh.read(), "hello\n")
            self.assertEqual(os.listdir(d), ["out.prom"])
            self.assertEqual(stat.S_IMODE(os.stat(path).st_mode), 0o644)


if __name__ == "__main__":
    unittest.main()
