import json
import os
import subprocess
from pathlib import Path

import pytest

import ci_gcroot
from ci_gcroot import Job, UsageError


def job(tmp_path: Path, ref: str, run_id: int = 42) -> Job:
    return Job(root=tmp_path / "gcroots", ref=ref, repo="nixos-config", run_id=run_id)


ENV = {
    "HOME": "/var/lib/forgejo-runner",
    "GITHUB_REF": "refs/heads/master",
    "GITHUB_REPOSITORY": "binarin/nixos-config",
    "GITHUB_RUN_ID": "1234",
}


# --- ref classification and slot naming ------------------------------------


def test_only_master_is_master():
    assert ci_gcroot.is_master("refs/heads/master")
    for ref in (
        "refs/pull/12/head",
        "refs/heads/sl-0401-ci-gcroots",
        "refs/heads/master-old",
        "refs/tags/v1",
        "master",
    ):
        assert not ci_gcroot.is_master(ref), ref


def test_master_slot_is_a_generation_per_run(tmp_path):
    assert job(tmp_path, "refs/heads/master").slot("deploy-system-media") == (
        tmp_path / "gcroots/master/nixos-config/deploy-system-media/run-42"
    )


def test_other_refs_get_a_slot_per_run(tmp_path):
    for ref in ("refs/pull/7/head", "refs/heads/feature"):
        assert job(tmp_path, ref).slot("flake-inputs") == (
            tmp_path / "gcroots/mr/42/nixos-config/flake-inputs"
        )


def test_job_from_env():
    j = Job.from_env(ENV)
    assert j == Job(
        root=Path("/var/lib/forgejo-runner/gcroots"),
        ref="refs/heads/master",
        repo="nixos-config",
        run_id=1234,
    )
    assert Job.from_env({**ENV, "CI_GCROOT_DIR": "/srv/roots"}).root == Path(
        "/srv/roots"
    )


def test_job_from_env_refuses_missing_or_bad_values():
    with pytest.raises(UsageError, match="GITHUB_RUN_ID"):
        Job.from_env({k: v for k, v in ENV.items() if k != "GITHUB_RUN_ID"})
    with pytest.raises(UsageError, match="not a number"):
        Job.from_env({**ENV, "GITHUB_RUN_ID": "../1"})


def test_names_are_one_safe_path_component():
    assert ci_gcroot.sanitize("deploy-system-media") == "deploy-system-media"
    assert ci_gcroot.sanitize("../x/y z") == "x_y_z"
    for word in ("..", "...", "/", ""):
        with pytest.raises(UsageError):
            ci_gcroot.sanitize(word)


def test_name_from_installable():
    assert ci_gcroot.name_from_installable(".#nct") == "nct"
    assert (
        ci_gcroot.name_from_installable(".#checks.x86_64-linux.nct-clippy")
        == "checks.x86_64-linux.nct-clippy"
    )
    assert (
        ci_gcroot.name_from_installable('.#legacyPackages.x86_64-linux."a b"')
        == "legacyPackages.x86_64-linux._a_b"
    )
    assert ci_gcroot.name_from_installable("/nix/store/abc-x") == "nix_store_abc-x"


# --- flake inputs -----------------------------------------------------------


def test_input_paths_are_collected_recursively_without_the_flake_itself():
    archive = {
        "path": "/nix/store/self-source",
        "inputs": {
            "common": {
                "path": "/nix/store/common-source",
                "inputs": {
                    "nixpkgs": {"path": "/nix/store/nixpkgs-source", "inputs": {}},
                    "flake-parts": {
                        "path": "/nix/store/fp-source",
                        "inputs": {
                            "nixpkgs-lib": {"path": "/nix/store/nixpkgs-source"}
                        },
                    },
                },
            },
            "srvos": {"path": "/nix/store/srvos-source"},
        },
    }
    assert ci_gcroot.input_paths(archive) == {
        "/nix/store/common-source",
        "/nix/store/nixpkgs-source",
        "/nix/store/fp-source",
        "/nix/store/srvos-source",
    }


# --- master generations and pruning -----------------------------------------


def test_older_generations_go_newer_and_foreign_stay(tmp_path):
    slot = tmp_path / "slot"
    for name in ("run-9", "run-10", "run-11", "run-12", "notes"):
        (slot / name).mkdir(parents=True)
    os.symlink("/nix/store/x", slot / "run-10" / "result")
    dropped = ci_gcroot.drop_older_generations(slot, 11)
    assert sorted(p.name for p in dropped) == ["run-10", "run-9"]
    assert sorted(p.name for p in slot.iterdir()) == ["notes", "run-11", "run-12"]


def set_mtime(path: Path, t: float) -> None:
    os.utime(path, (t, t), follow_symlinks=False)


def test_prune(tmp_path):
    now = 10_000_000.0
    hour, day = 3600, 86400
    root = tmp_path / "gcroots"
    old_mr = root / "mr/100/nixos-config/flake-inputs"
    new_mr = root / "mr/200/swan-lake/flake-inputs"
    stale = root / "master/beaking-cove/system-murmur/run-5"
    live = root / "master/beaking-cove/flake-inputs/run-6"
    for d in (old_mr, new_mr, stale, live):
        d.mkdir(parents=True)
    set_mtime(root / "mr/100", now - 25 * hour)
    set_mtime(root / "mr/200", now - 23 * hour)
    for d in (stale, stale.parent):
        set_mtime(d, now - 31 * day)
    set_mtime(live.parent, now - 31 * day)
    set_mtime(live, now - 2 * day)

    deleted = ci_gcroot.prune(root, now, 24 * hour, 30 * day)

    assert deleted == [root / "mr/100", stale.parent]
    assert new_mr.is_dir() and live.is_dir()
    assert not (root / "mr/100").exists() and not stale.parent.exists()


def test_prune_drops_empty_repo_dirs_and_tolerates_a_missing_root(tmp_path):
    root = tmp_path / "gcroots"
    assert ci_gcroot.prune(root, 0, 1, 1) == []
    gen = root / "master/swan-lake/checks-x/run-1"
    gen.mkdir(parents=True)
    ci_gcroot.prune(root, gen.lstat().st_mtime + 10, 1, 1)
    assert list((root / "master").iterdir()) == []


def test_prune_with_zero_age_drops_every_mr_run(tmp_path):
    root = tmp_path / "gcroots"
    (root / "mr/1/r/n").mkdir(parents=True)
    (root / "master/r/n/run-1").mkdir(parents=True)
    now = (root / "mr/1").lstat().st_mtime
    ci_gcroot.prune(root, now, 0, 30 * 86400)
    assert list((root / "mr").iterdir()) == []
    assert (root / "master/r/n/run-1").is_dir()


# --- subcommands, with nix faked ---------------------------------------------


class FakeNix:
    """Records the commands and answers them from `replies` (by command
    prefix)."""

    def __init__(self, replies=None, returncode=0):
        self.calls = []
        self.replies = replies or {}
        self.returncode = returncode

    def __call__(self, cmd, *, capture=False):
        self.calls.append(cmd)
        stdout = ""
        for prefix, reply in self.replies.items():
            if " ".join(cmd).startswith(prefix):
                stdout = reply
        return subprocess.CompletedProcess(cmd, self.returncode, stdout, None)


def test_build_links_into_the_slot_and_replaces_older_master_runs(
    tmp_path, monkeypatch
):
    fake = FakeNix()
    monkeypatch.setattr(ci_gcroot, "run", fake)
    j = job(tmp_path, "refs/heads/master", run_id=8)
    older = j.root / "master/nixos-config/package-nct/run-7"
    older.mkdir(parents=True)

    assert ci_gcroot.cmd_build(j, ".#nct", "package-nct", ["-L"]) == 0

    slot = j.root / "master/nixos-config/package-nct/run-8"
    assert fake.calls == [
        ["nix", "build", ".#nct", "--out-link", str(slot / "result"), "-L"]
    ]
    assert not older.exists()


def test_failed_build_keeps_the_older_master_run(tmp_path, monkeypatch):
    monkeypatch.setattr(ci_gcroot, "run", FakeNix(returncode=1))
    j = job(tmp_path, "refs/heads/master", run_id=8)
    older = j.root / "master/nixos-config/package-nct/run-7"
    older.mkdir(parents=True)
    assert ci_gcroot.cmd_build(j, ".#nct", "package-nct", []) == 1
    assert older.is_dir()


def test_inputs_roots_each_input_by_its_store_name(tmp_path, monkeypatch):
    archive = {
        "path": "/nix/store/self-source",
        "inputs": {"a": {"path": "/nix/store/aaa-source"}},
    }
    fake = FakeNix({"nix flake archive": json.dumps(archive)})
    monkeypatch.setattr(ci_gcroot, "run", fake)
    j = job(tmp_path, "refs/pull/3/head")

    assert ci_gcroot.cmd_inputs(j, ["--option", "x", "y"]) == 0

    slot = j.root / "mr/42/nixos-config/flake-inputs"
    assert fake.calls == [
        [
            "nix",
            "flake",
            "archive",
            "--json",
            "--no-write-lock-file",
            "--option",
            "x",
            "y",
        ],
        [
            "nix-store",
            "--realise",
            "/nix/store/aaa-source",
            "--add-root",
            str(slot / "aaa-source"),
        ],
    ]


def test_command_line(tmp_path, monkeypatch):
    calls = []
    monkeypatch.setattr(
        ci_gcroot,
        "cmd_build",
        lambda job, installable, name, nix_args: calls.append(
            (installable, name, nix_args)
        )
        or 0,
    )
    ci_gcroot.main(["build", ".#a", "--name", "n", "-L", "--print-out-paths"], ENV)
    ci_gcroot.main(["build", ".#checks.x86_64-linux.b"], ENV)
    ci_gcroot.main(["build", ".#checks.x86_64-linux.c", "--name=checks-c", "-L"], ENV)
    assert calls == [
        (".#a", "n", ["-L", "--print-out-paths"]),
        (".#checks.x86_64-linux.b", "checks.x86_64-linux.b", []),
        (".#checks.x86_64-linux.c", "checks-c", ["-L"]),
    ]
    with pytest.raises(UsageError):
        ci_gcroot.main(["build", "-L", ".#a"], ENV)
    with pytest.raises(UsageError):
        ci_gcroot.main(["frobnicate"], ENV)
    with pytest.raises(UsageError):
        ci_gcroot.main(["prune", "--mr-max-age-hours", "soon"], ENV)
