import unittest
import os
import tempfile
import pve_lxc_volume_textfile as m


class TestParseCtConfig(unittest.TestCase):
    def test_rootfs_and_mountpoint(self):
        text = (
            "arch: amd64\n"
            "hostname: forgejo\n"
            "memory: 4096\n"
            "rootfs: local-zfs:subvol-112-disk-0,size=20G\n"
            "mp0: local-zfs:subvol-112-disk-1,mp=/var/lib/data,size=100G\n"
            "net0: name=eth0,bridge=vmbr0\n"
        )
        recs = m.parse_ct_config("112", text)
        self.assertEqual(
            recs,
            [
                m.VolumeRecord("112", "forgejo", "rootfs", "local-zfs", "subvol-112-disk-0", "/"),
                m.VolumeRecord(
                    "112", "forgejo", "mp0", "local-zfs", "subvol-112-disk-1", "/var/lib/data"
                ),
            ],
        )

    def test_missing_hostname_falls_back(self):
        recs = m.parse_ct_config("107", "rootfs: local-zfs:subvol-107-disk-0,size=8G\n")
        self.assertEqual(recs[0].guest, "ct-107")

    def test_empty_hostname_falls_back(self):
        text = "hostname:\nrootfs: local-zfs:subvol-107-disk-0,size=8G\n"
        recs = m.parse_ct_config("107", text)
        self.assertEqual(recs[0].guest, "ct-107")

    def test_bind_mount_and_non_storage_skipped(self):
        text = (
            "hostname: media\n"
            "rootfs: local-zfs:subvol-111-disk-0,size=8G\n"
            "mp0: /srv/host/path,mp=/data\n"          # bind mount, no storage:volume
            "mp1: spinning:subvol-111-disk-5,mp=/media/tube\n"
        )
        recs = m.parse_ct_config("111", text)
        self.assertEqual([r.slot for r in recs], ["rootfs", "mp1"])
        self.assertEqual(recs[1].storage, "spinning")
        self.assertEqual(recs[1].volume, "subvol-111-disk-5")
        self.assertEqual(recs[1].guest_mountpoint, "/media/tube")


STORAGE_CFG = """\
dir: local
	path /var/lib/vz
	content iso,vztmpl,backup

zfspool: local-zfs
	pool rpool/data
	sparse
	content images,rootdir

# comment
zfspool: spinning-zfs
	pool spinning-zfs/pve-data
	content rootdir,images
	mountpoint /spinning-zfs/pve-data

nfs: nas
	path /mnt/pve/nas
	server 192.0.2.10
	export /export/pve
"""

POOLS = {"local-zfs": "rpool/data", "spinning-zfs": "spinning-zfs/pve-data"}


class TestParseStorageCfg(unittest.TestCase):
    def test_maps_zfspool_ids_to_pools(self):
        self.assertEqual(m.parse_storage_cfg(STORAGE_CFG), POOLS)

    def test_empty(self):
        self.assertEqual(m.parse_storage_cfg(""), {})


class TestParseZfsList(unittest.TestCase):
    def test_maps_full_dataset_name_to_mountpoint(self):
        out = (
            "rpool\t/rpool\n"
            "rpool/data/subvol-107-disk-0\t/rpool/data/subvol-107-disk-0\n"
            "spinning-zfs/pve-data/subvol-107-disk-0\t/spinning-zfs/pve-data/subvol-107-disk-0\n"
        )
        self.assertEqual(
            m.parse_zfs_list(out),
            {
                "rpool": "/rpool",
                "rpool/data/subvol-107-disk-0": "/rpool/data/subvol-107-disk-0",
                "spinning-zfs/pve-data/subvol-107-disk-0":
                    "/spinning-zfs/pve-data/subvol-107-disk-0",
            },
        )


class TestRenderProm(unittest.TestCase):
    def _map(self):
        return {
            "rpool/data/subvol-112-disk-0": "/rpool/data/subvol-112-disk-0",
            "rpool/data/subvol-112-disk-1": "/rpool/data/subvol-112-disk-1",
        }

    def _rec(self, guest="forgejo"):
        return m.VolumeRecord("112", guest, "rootfs", "local-zfs", "subvol-112-disk-0", "/")

    def test_emits_expected_line(self):
        out = m.render_prom([self._rec()], self._map(), POOLS)
        self.assertIn("# TYPE pve_lxc_volume_info gauge", out)
        self.assertIn(
            'pve_lxc_volume_info{'
            'dataset="rpool/data/subvol-112-disk-0",'
            'guest="forgejo",'
            'guest_mountpoint="/",'
            'mountpoint="/rpool/data/subvol-112-disk-0",'
            'pool="rpool",'
            'slot="rootfs",'
            'vmid="112"} 1',
            out,
        )
        self.assertTrue(out.endswith("\n"))

    def test_unresolved_volume_skipped(self):
        recs = [m.VolumeRecord("999", "ghost", "rootfs", "local-zfs", "subvol-999-disk-0", "/")]
        out = m.render_prom(recs, self._map(), POOLS)
        self.assertNotIn("ghost", out)

    def test_non_zfspool_storage_skipped(self):
        # local-zfs has a dataset of this name; the nas storage must not get it.
        recs = [m.VolumeRecord("112", "forgejo", "mp0", "nas", "subvol-112-disk-0", "/data")]
        out = m.render_prom(recs, self._map(), POOLS)
        self.assertNotIn("forgejo", out)

    def test_unmounted_dataset_skipped(self):
        out = m.render_prom(
            [self._rec()], {"rpool/data/subvol-112-disk-0": "-"}, POOLS
        )
        self.assertNotIn("forgejo", out)

    def test_help_line_present(self):
        out = m.render_prom([self._rec()], self._map(), POOLS)
        self.assertIn("# HELP pve_lxc_volume_info", out)

    def test_all_unmounted_sentinels_skipped(self):
        for sentinel in ["", "-", "none", "legacy"]:
            with self.subTest(sentinel=sentinel):
                out = m.render_prom(
                    [self._rec()], {"rpool/data/subvol-112-disk-0": sentinel}, POOLS
                )
                self.assertNotIn("forgejo", out)

    def test_deduplicates_identical_labels(self):
        out = m.render_prom([self._rec(), self._rec()], self._map(), POOLS)
        self.assertEqual(out.count("pve_lxc_volume_info{"), 1)

    def test_escapes_backslash_quote_newline(self):
        guest = chr(92) + chr(34) + chr(10)  # backslash, double-quote, newline
        escaped_guest = m._escape(guest)
        out = m.render_prom([self._rec(guest)], self._map(), POOLS)
        self.assertIn('guest="' + escaped_guest + '"', out)


class TestCollect(unittest.TestCase):
    def test_reads_configs_and_renders(self):
        with tempfile.TemporaryDirectory() as d:
            with open(os.path.join(d, "112.conf"), "w") as fh:
                fh.write("hostname: forgejo\nrootfs: local-zfs:subvol-112-disk-0,size=20G\n")
            zfs = "rpool/data/subvol-112-disk-0\t/rpool/data/subvol-112-disk-0\n"
            out = m.collect([os.path.join(d, "112.conf")], zfs, STORAGE_CFG)
            self.assertIn('guest="forgejo"', out)
            self.assertIn('vmid="112"', out)

    def test_same_volume_name_on_two_storages(self):
        with tempfile.TemporaryDirectory() as d:
            conf = os.path.join(d, "107.conf")
            with open(conf, "w") as fh:
                fh.write(
                    "hostname: nextcloud\n"
                    "rootfs: local-zfs:subvol-107-disk-0,size=8G\n"
                    "mp0: spinning-zfs:subvol-107-disk-0,mp=/backup,size=500G\n"
                    "mp1: nas:subvol-107-disk-0,mp=/nas\n"
                )
            zfs = (
                "rpool/data/subvol-107-disk-0\t/rpool/data/subvol-107-disk-0\n"
                "spinning-zfs/pve-data/subvol-107-disk-0"
                "\t/spinning-zfs/pve-data/subvol-107-disk-0\n"
            )
            out = m.collect([conf], zfs, STORAGE_CFG)
        self.assertIn(
            'pve_lxc_volume_info{'
            'dataset="rpool/data/subvol-107-disk-0",'
            'guest="nextcloud",'
            'guest_mountpoint="/",'
            'mountpoint="/rpool/data/subvol-107-disk-0",'
            'pool="rpool",'
            'slot="rootfs",'
            'vmid="107"} 1',
            out,
        )
        self.assertIn(
            'pve_lxc_volume_info{'
            'dataset="spinning-zfs/pve-data/subvol-107-disk-0",'
            'guest="nextcloud",'
            'guest_mountpoint="/backup",'
            'mountpoint="/spinning-zfs/pve-data/subvol-107-disk-0",'
            'pool="spinning-zfs",'
            'slot="mp0",'
            'vmid="107"} 1',
            out,
        )
        self.assertNotIn('slot="mp1"', out)
        self.assertEqual(out.count("pve_lxc_volume_info{"), 2)


class TestAtomicWrite(unittest.TestCase):
    def test_writes_file_contents(self):
        with tempfile.TemporaryDirectory() as d:
            path = os.path.join(d, "out.prom")
            m._atomic_write(path, "hello\n")
            with open(path) as fh:
                self.assertEqual(fh.read(), "hello\n")
            # no leftover temp files
            self.assertEqual(os.listdir(d), ["out.prom"])

    def test_written_file_is_world_readable(self):
        import stat

        with tempfile.TemporaryDirectory() as d:
            path = os.path.join(d, "out.prom")
            m._atomic_write(path, "hello\n")
            self.assertEqual(stat.S_IMODE(os.stat(path).st_mode), 0o644)


if __name__ == "__main__":
    unittest.main()
