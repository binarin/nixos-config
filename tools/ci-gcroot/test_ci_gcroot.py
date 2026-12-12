import http.server
import json
import os
import random
import socket
import subprocess
import sys
import threading
import time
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


# --- imports from derivation ------------------------------------------------


def ifd_warning(derived_path: str) -> bytes:
    return (
        f"warning: built '{derived_path}' during evaluation due to an import"
        " from derivation\n"
    ).encode()


def test_ifd_trace_parses_the_warning_and_ignores_other_lines():
    trace = ci_gcroot.IfdTrace()
    trace.feed(b"evaluation warning: 'system' has been renamed\n")
    trace.feed(ifd_warning(f"{UWSM_DRV}^out"))
    trace.feed(b"warning: Git tree '/src' is dirty\n")
    trace.close()
    assert trace.derived_paths() == [f"{UWSM_DRV}^out"]


def test_ifd_trace_parses_the_coloured_warning():
    trace = ci_gcroot.IfdTrace()
    trace.feed(
        b"\x1b[35;1mwarning:\x1b[0m built '" + UWSM_DRV.encode() + b"^out'"
        b" during evaluation due to an import from derivation\n"
    )
    trace.close()
    assert trace.derived_paths() == [f"{UWSM_DRV}^out"]


def test_ifd_trace_joins_lines_split_across_chunks_and_a_last_unterminated_one():
    line = ifd_warning(f"{UWSM_DRV}^out")
    other = "/nix/store/sb10ymhsxxxxxxxxxxxxxxxxxxxxxxxx-SKILL.md.drv"
    trace = ci_gcroot.IfdTrace()
    trace.feed(line[:20])
    trace.feed(line[20:] + ifd_warning(f"{other}^out")[:-1])
    assert trace.derived_paths() == [f"{UWSM_DRV}^out"]
    trace.close()
    assert trace.derived_paths() == [f"{UWSM_DRV}^out", f"{other}^out"]


def test_ifd_trace_dedups_and_merges_outputs_per_derivation():
    trace = ci_gcroot.IfdTrace()
    for dp in (
        f"{UWSM_DRV}^out",
        f"{UWSM_DRV}^out",
        "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-gcc.drv^lib,out",
        f"{UWSM_DRV}^man,out",
        "/nix/store/not-a-derived-path",
    ):
        trace.feed(ifd_warning(dp))
    trace.close()
    assert trace.derived_paths() == [
        f"{UWSM_DRV}^out,man",
        "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-gcc.drv^lib,out",
    ]


def test_run_traced_passes_stderr_through_and_collects_ifd(capfd):
    script = (
        "import sys;"
        "sys.stderr.write('evaluating\\n');"
        f"sys.stderr.write({ifd_warning(UWSM_DRV + '^out').decode()!r});"
        "print('stdout line')"
    )
    result, ifd = ci_gcroot.run_traced([sys.executable, "-c", script], capture=True)
    assert result.returncode == 0
    assert result.stdout == "stdout line\n"
    assert ifd.derived_paths == [f"{UWSM_DRV}^out"]
    err = capfd.readouterr().err
    assert err == "evaluating\n" + ifd_warning(UWSM_DRV + "^out").decode()
    assert result.stderr is None


def test_run_traced_keeps_stderr_when_asked(capfd):
    script = "import sys; sys.stderr.write('error: one\\n'); sys.exit(1)"
    result, _ = ci_gcroot.run_traced(
        [sys.executable, "-c", script], capture=True, keep_stderr=True
    )
    assert result.returncode == 1
    assert result.stderr == "error: one\n"
    assert capfd.readouterr().err == "error: one\n"


def test_ifd_link_names():
    skill_a = "/nix/store/sb10ymhsaaaaaaaaaaaaaaaaaaaaaaaa-SKILL.md.drv"
    skill_b = "/nix/store/x7k2pqrsbbbbbbbbbbbbbbbbbbbbbbbb-SKILL.md.drv"
    assert ci_gcroot.ifd_link_names(
        [f"{UWSM_DRV}^out", f"{skill_a}^out", f"{skill_b}^out"]
    ) == {
        f"{UWSM_DRV}^out": "ifd-uwsm-0.27.2",
        f"{skill_a}^out": "ifd-SKILL.md-sb10ymhs",
        f"{skill_b}^out": "ifd-SKILL.md-x7k2pqrs",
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
    prefix). Stands in for `run`, and with `traced` for `run_traced`, which
    reports the DerivedPaths in `ifd` as imported during evaluation."""

    def __init__(self, replies=None, returncode=0, ifd=(), ifd_not_valid=0):
        self.calls = []
        self.replies = replies or {}
        self.returncode = returncode
        self.ifd = list(ifd)
        self.ifd_not_valid = ifd_not_valid

    def __call__(self, cmd, *, capture=False):
        self.calls.append(cmd)
        stdout = ""
        for prefix, reply in self.replies.items():
            if " ".join(cmd).startswith(prefix):
                stdout = reply
        return subprocess.CompletedProcess(cmd, self.returncode, stdout, None)

    def traced(self, cmd, *, capture=False, keep_stderr=False):
        return self(cmd, capture=capture), ci_gcroot.IfdReport(
            self.ifd, self.ifd_not_valid
        )


def fake_nix(monkeypatch, **kwargs) -> FakeNix:
    fake = FakeNix(**kwargs)
    monkeypatch.setattr(ci_gcroot, "run", fake)
    monkeypatch.setattr(ci_gcroot, "run_traced", fake.traced)
    return fake


TRACE = ci_gcroot.nix_options("off")
# No metrics URL: these tests push nothing.
OFF = ci_gcroot.Experiment(arm="off", metrics_url="", host="builder")
UWSM_DRV = "/nix/store/hfmmmjwp77lin8a0ax4a30baim4xiagk-uwsm-0.27.2.drv"


def ifd_root_call(derived_path: str, link: Path) -> list[str]:
    return [
        "nix",
        "build",
        derived_path,
        "--out-link",
        str(link),
        "--max-jobs",
        "0",
        "--builders",
        "",
    ]


def test_build_links_into_the_slot_and_replaces_older_master_runs(
    tmp_path, monkeypatch
):
    fake = fake_nix(monkeypatch)
    j = job(tmp_path, "refs/heads/master", run_id=8)
    older = j.root / "master/nixos-config/package-nct/run-7"
    older.mkdir(parents=True)

    assert ci_gcroot.cmd_build(j, OFF, ".#nct", "package-nct", ["-L"]) == 0

    slot = j.root / "master/nixos-config/package-nct/run-8"
    assert fake.calls == [
        ["nix", *TRACE, "build", ".#nct", "--out-link", str(slot / "result"), "-L"]
    ]
    assert not older.exists()


def test_build_roots_ifd_outputs_in_its_slot(tmp_path, monkeypatch):
    fake = fake_nix(monkeypatch, ifd=[f"{UWSM_DRV}^out"])
    j = job(tmp_path, "refs/pull/3/head")

    assert ci_gcroot.cmd_build(j, OFF, ".#murmur", "murmur", []) == 0

    slot = j.root / "mr/42/nixos-config/murmur"
    assert fake.calls[1:] == [
        ifd_root_call(f"{UWSM_DRV}^out", slot / "ifd-uwsm-0.27.2")
    ]


def test_failed_build_still_roots_ifd_outputs_and_keeps_the_older_run(
    tmp_path, monkeypatch
):
    fake = fake_nix(monkeypatch, returncode=1, ifd=[f"{UWSM_DRV}^out"])
    j = job(tmp_path, "refs/heads/master", run_id=8)
    older = j.root / "master/nixos-config/murmur/run-7"
    older.mkdir(parents=True)

    assert ci_gcroot.cmd_build(j, OFF, ".#murmur", "murmur", []) == 1

    slot = j.root / "master/nixos-config/murmur/run-8"
    assert fake.calls[1:] == [
        ifd_root_call(f"{UWSM_DRV}^out", slot / "ifd-uwsm-0.27.2")
    ]
    assert older.is_dir()


def test_nix_runs_traced_and_roots_ifd_outputs_in_its_slot(tmp_path, monkeypatch):
    fake = fake_nix(monkeypatch, ifd=[f"{UWSM_DRV}^out"])
    j = job(tmp_path, "refs/heads/master", run_id=8)
    older = j.root / "master/nixos-config/flake-check/run-7"
    older.mkdir(parents=True)

    assert ci_gcroot.cmd_nix(j, OFF, "flake-check", ["flake", "check"]) == 0

    slot = j.root / "master/nixos-config/flake-check/run-8"
    assert fake.calls == [
        ["nix", *TRACE, "flake", "check"],
        ifd_root_call(f"{UWSM_DRV}^out", slot / "ifd-uwsm-0.27.2"),
    ]
    assert not older.exists()


def test_nix_passes_its_failure_on(tmp_path, monkeypatch):
    fake_nix(monkeypatch, returncode=3)
    j = job(tmp_path, "refs/heads/master", run_id=8)
    older = j.root / "master/nixos-config/eval/run-7"
    older.mkdir(parents=True)
    assert ci_gcroot.cmd_nix(j, OFF, "eval", ["eval", ".#x"]) == 3
    assert older.is_dir()


def test_failed_build_keeps_the_older_master_run(tmp_path, monkeypatch):
    fake_nix(monkeypatch, returncode=1)
    j = job(tmp_path, "refs/heads/master", run_id=8)
    older = j.root / "master/nixos-config/package-nct/run-7"
    older.mkdir(parents=True)
    assert ci_gcroot.cmd_build(j, OFF, ".#nct", "package-nct", []) == 1
    assert older.is_dir()


def test_inputs_roots_each_input_by_its_store_name(tmp_path, monkeypatch):
    archive = {
        "path": "/nix/store/self-source",
        "inputs": {"a": {"path": "/nix/store/aaa-source"}},
    }
    fake = fake_nix(monkeypatch, replies={"nix --option": json.dumps(archive)})
    j = job(tmp_path, "refs/pull/3/head")

    assert ci_gcroot.cmd_inputs(j, OFF, ["--option", "x", "y"]) == 0

    slot = j.root / "mr/42/nixos-config/flake-inputs"
    assert fake.calls == [
        [
            "nix",
            *TRACE,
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


# --- the narHash mismatch of a clean checkout with smudge filters ------------


def narhash_mismatch(url: str) -> str:
    """nix 2.35's error for the input `url` (abridged JSON)."""
    return (
        "error:\n"
        f"       … while fetching the input '{url}'\n"
        "\n"
        "       error: mismatch in field 'narHash' of input"
        ' \'{"narHash":"sha256-7JVWH=","type":"git"}\','
        ' got \'{"narHash":"sha256-US5lT=","type":"git"}\'\n'
    )


def self_url(checkout: Path) -> str:
    return (
        f"git+file://{checkout}?ref=refs/heads/master"
        "&rev=a84628df0000000000000000000000000000000&shallow=1"
    )


def test_self_narhash_mismatch_names_the_checkout_itself(tmp_path):
    checkout = tmp_path / "hostexecutor"
    (checkout / "sub").mkdir(parents=True)
    url = self_url(checkout)
    assert ci_gcroot.self_narhash_mismatch(narhash_mismatch(url), checkout) == url
    # The flake in a directory of the checkout: nix fetches the checkout.
    assert (
        ci_gcroot.self_narhash_mismatch(narhash_mismatch(url), checkout / "sub") == url
    )
    coloured = narhash_mismatch(f"\x1b[35;1m{url}\x1b[0m")
    assert ci_gcroot.self_narhash_mismatch(coloured, checkout) == url


def test_self_narhash_mismatch_ignores_other_inputs_and_errors(tmp_path):
    checkout = tmp_path / "hostexecutor"
    other = tmp_path / "swan-lake-common"
    for d in (checkout, other):
        d.mkdir()
    for stderr in (
        narhash_mismatch(self_url(other)),
        narhash_mismatch("github:NixOS/nixpkgs/0123abc"),
        narhash_mismatch(f"path:{checkout}"),
        f"error: getting status of '{checkout}': No such file or directory\n",
        "error: hash mismatch in fixed-output derivation '/nix/store/x.drv'\n",
        "",
    ):
        assert ci_gcroot.self_narhash_mismatch(stderr, checkout) is None, stderr


class ScriptedArchive:
    """Stands in for `run_traced`: answers the archive calls in order from
    `replies` (returncode, stdout, stderr), and records them."""

    def __init__(self, replies):
        self.replies = list(replies)
        self.calls = []

    def __call__(self, cmd, *, capture=False, keep_stderr=False):
        self.calls.append(cmd)
        returncode, stdout, stderr = self.replies.pop(0)
        result = subprocess.CompletedProcess(
            cmd, returncode, stdout, stderr if keep_stderr else None
        )
        return result, ci_gcroot.IfdReport([], 0)


ARCHIVE_CALL = [
    "nix",
    *TRACE,
    "flake",
    "archive",
    "--json",
    "--no-write-lock-file",
]
ARCHIVE = json.dumps({"inputs": {"a": {"path": "/nix/store/aaa-source"}}})


def scripted_archive(tmp_path, monkeypatch, replies):
    """Runs in a checkout under tmp_path, archive calls answered by
    `replies`, every other command (nix-store --add-root) by a FakeNix."""
    checkout = tmp_path / "hostexecutor"
    checkout.mkdir()
    monkeypatch.chdir(checkout)
    archive = ScriptedArchive(replies)
    others = FakeNix()
    monkeypatch.setattr(ci_gcroot, "run", others)
    monkeypatch.setattr(ci_gcroot, "run_traced", archive)
    return checkout, archive, others


def test_inputs_retries_once_on_a_narhash_mismatch_of_the_checkout(
    tmp_path, monkeypatch, capsys
):
    checkout = tmp_path / "hostexecutor"
    _, archive, others = scripted_archive(
        tmp_path,
        monkeypatch,
        [(1, "", narhash_mismatch(self_url(checkout))), (0, ARCHIVE, "")],
    )
    j = job(tmp_path, "refs/pull/3/head")

    assert ci_gcroot.cmd_inputs(j, OFF, []) == 0

    assert archive.calls == [ARCHIVE_CALL, ARCHIVE_CALL]
    slot = j.root / "mr/42/nixos-config/flake-inputs"
    assert others.calls == [
        [
            "nix-store",
            "--realise",
            "/nix/store/aaa-source",
            "--add-root",
            str(slot / "aaa-source"),
        ]
    ]
    warnings = [
        line for line in capsys.readouterr().err.splitlines() if "warning" in line
    ]
    assert warnings == [
        f"ci-gcroot: warning: narHash mismatch of the checkout itself"
        f" ({self_url(checkout)}), the known nix bug with smudge filters in a"
        " clean git tree (e.g. git-crypt unlocked); retrying once"
    ]


def test_inputs_fails_when_the_retry_fails_too(tmp_path, monkeypatch):
    checkout = tmp_path / "hostexecutor"
    mismatch = narhash_mismatch(self_url(checkout))
    _, archive, others = scripted_archive(
        tmp_path, monkeypatch, [(1, "", mismatch), (1, "", mismatch)]
    )
    j = job(tmp_path, "refs/heads/master", run_id=8)
    older = j.root / "master/nixos-config/flake-inputs/run-7"
    older.mkdir(parents=True)

    with pytest.raises(ci_gcroot.CommandFailed):
        ci_gcroot.cmd_inputs(j, OFF, [])

    assert archive.calls == [ARCHIVE_CALL, ARCHIVE_CALL]
    assert others.calls == []
    assert older.is_dir()


@pytest.mark.parametrize(
    "stderr",
    [
        "error: cannot connect to socket at '/nix/var/nix/daemon-socket/socket'\n",
        narhash_mismatch("github:NixOS/nixpkgs/0123abc"),
    ],
)
def test_inputs_does_not_retry_other_failures(tmp_path, monkeypatch, stderr):
    _, archive, _ = scripted_archive(tmp_path, monkeypatch, [(1, "", stderr)])
    j = job(tmp_path, "refs/pull/3/head")

    with pytest.raises(ci_gcroot.CommandFailed):
        ci_gcroot.cmd_inputs(j, OFF, [])

    assert archive.calls == [ARCHIVE_CALL]


def test_command_line(tmp_path, monkeypatch):
    calls = []
    monkeypatch.setattr(
        ci_gcroot,
        "cmd_build",
        lambda job, experiment, installable, name, nix_args: calls.append(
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


def test_nix_command_line(monkeypatch):
    calls = []
    monkeypatch.setattr(
        ci_gcroot,
        "cmd_nix",
        lambda job, experiment, name, nix_args: calls.append((name, nix_args)) or 0,
    )
    ci_gcroot.main(["nix", "--name", "flake-check", "--", "flake", "check"], ENV)
    ci_gcroot.main(["nix", "--", "eval", "--json", ".#x", "--", "y"], ENV)
    assert calls == [
        ("flake-check", ["flake", "check"]),
        ("eval", ["eval", "--json", ".#x", "--", "y"]),
    ]
    for argv in (
        ["nix", "flake", "check"],
        ["nix", "--name", "x", "--"],
        ["nix", "--bogus", "--", "flake", "check"],
    ):
        with pytest.raises(UsageError):
            ci_gcroot.main(argv, ENV)
    with pytest.raises(UsageError):
        ci_gcroot.main(["prune", "--mr-max-age-hours", "soon"], ENV)


# --- the eval-cache experiment ----------------------------------------------


def test_eval_cache_arm_is_a_fair_coin():
    rng = random.Random(7)
    arms = [ci_gcroot.eval_cache_arm({}, rng) for _ in range(2000)]
    assert set(arms) == {"on", "off"}
    assert 900 < arms.count("on") < 1100


def test_eval_cache_arm_override():
    rng = random.Random(7)
    for arm in ("on", "off"):
        env = {"CI_GCROOT_EVAL_CACHE": arm}
        assert {ci_gcroot.eval_cache_arm(env, rng) for _ in range(50)} == {arm}
    assert ci_gcroot.eval_cache_arm({"CI_GCROOT_EVAL_CACHE": ""}, rng) in ("on", "off")
    with pytest.raises(UsageError, match="CI_GCROOT_EVAL_CACHE"):
        ci_gcroot.eval_cache_arm({"CI_GCROOT_EVAL_CACHE": "false"}, rng)


def test_nix_options_trace_in_both_arms():
    trace = ["--option", "trace-import-from-derivation", "true"]
    assert ci_gcroot.nix_options("off") == [*trace, "--option", "eval-cache", "false"]
    assert ci_gcroot.nix_options("on") == [*trace, "--option", "eval-cache", "true"]


def test_experiment_from_env():
    env = {
        **ENV,
        "CI_GCROOT_EVAL_CACHE": "on",
        "CI_GCROOT_METRICS_URL": "http://vm:8428/api/v1/import/prometheus",
    }
    e = ci_gcroot.Experiment.from_env(env, random.Random(0))
    assert e.arm == "on"
    assert e.metrics_url == "http://vm:8428/api/v1/import/prometheus"
    assert e.host == socket.gethostname()
    assert ci_gcroot.Experiment.from_env(ENV, random.Random(0)).metrics_url == ""


def test_main_refuses_a_bad_eval_cache_override():
    with pytest.raises(UsageError, match="CI_GCROOT_EVAL_CACHE"):
        ci_gcroot.main(["build", ".#a"], {**ENV, "CI_GCROOT_EVAL_CACHE": "yes"})


SAMPLE = ci_gcroot.CallSample(
    arm="on",
    repo="nixos-config",
    ref_class="mr",
    subcommand="build",
    slot="system-media",
    host="nix-builder-raum",
    seconds=12.34567,
    ifd_reported=3,
    ifd_not_valid=1,
    exit_code=0,
    timestamp=1797000000.123456,
)


def test_metric_lines():
    labels = (
        'arm="on",repo="nixos-config",ref_class="mr",subcommand="build",'
        'slot="system-media",host="nix-builder-raum"'
    )
    assert ci_gcroot.metric_lines(SAMPLE) == (
        f"ci_gcroot_call_seconds{{{labels}}} 12.346 1797000000123\n"
        f"ci_gcroot_ifd_reported{{{labels}}} 3 1797000000123\n"
        f"ci_gcroot_ifd_not_valid{{{labels}}} 1 1797000000123\n"
        f"ci_gcroot_call_exit_code{{{labels}}} 0 1797000000123\n"
    )


def test_metric_label_values_are_escaped():
    assert ci_gcroot.label_value('a"b\\c\nd') == 'a\\"b\\\\c\\nd'


class FakeVictoriaMetrics(http.server.BaseHTTPRequestHandler):
    status = 204
    received: list[tuple[str, bytes]] = []

    def do_POST(self):
        body = self.rfile.read(int(self.headers["Content-Length"]))
        type(self).received.append((self.path, body))
        self.send_response(self.status)
        self.end_headers()

    def log_message(self, *args):
        pass


@pytest.fixture
def fake_vm():
    def serve(status):
        handler = type("Handler", (FakeVictoriaMetrics,), {"status": status})
        handler.received = []
        server = http.server.HTTPServer(("127.0.0.1", 0), handler)
        threading.Thread(target=server.serve_forever, daemon=True).start()
        servers.append(server)
        url = f"http://127.0.0.1:{server.server_port}/api/v1/import/prometheus"
        return url, handler.received

    servers = []
    yield serve
    for server in servers:
        server.shutdown()
        server.server_close()


def test_push_metrics_posts_the_lines(fake_vm):
    url, received = fake_vm(204)
    body = ci_gcroot.metric_lines(SAMPLE)
    assert ci_gcroot.push_metrics(url, body)
    assert received == [("/api/v1/import/prometheus", body.encode())]


def test_push_failure_is_only_a_warning(fake_vm, capsys):
    url, received = fake_vm(500)
    assert not ci_gcroot.push_metrics(url, "x 1\n")
    assert len(received) == 1
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        closed = s.getsockname()[1]
    assert not ci_gcroot.push_metrics(f"http://127.0.0.1:{closed}/", "x 1\n")
    assert not ci_gcroot.push_metrics("not a url", "x 1\n")
    err = capsys.readouterr().err
    assert err.count("ci-gcroot: warning: could not push metrics to") == 3


def test_push_to_an_endpoint_that_never_answers_gives_up_at_the_timeout(capsys):
    with socket.socket() as listener:
        listener.bind(("127.0.0.1", 0))
        listener.listen(1)
        url = f"http://127.0.0.1:{listener.getsockname()[1]}/"
        started = time.monotonic()
        assert not ci_gcroot.push_metrics(url, "x 1\n", timeout=0.5)
        assert time.monotonic() - started < 3
    assert "could not push metrics" in capsys.readouterr().err


def test_wrapped_call_pushes_one_sample_per_metric(tmp_path, monkeypatch):
    fake_nix(monkeypatch, returncode=1, ifd=[f"{UWSM_DRV}^out"], ifd_not_valid=1)
    pushed = []
    monkeypatch.setattr(
        ci_gcroot, "push_metrics", lambda url, body: pushed.append((url, body))
    )
    experiment = ci_gcroot.Experiment(arm="on", metrics_url="http://vm/", host="b1")
    j = job(tmp_path, "refs/heads/master")

    assert ci_gcroot.cmd_build(j, experiment, ".#murmur", "system-murmur", []) == 1

    [(url, body)] = pushed
    assert url == "http://vm/"
    lines = body.splitlines()
    labels = (
        'arm="on",repo="nixos-config",ref_class="master",subcommand="build",'
        'slot="system-murmur",host="b1"'
    )
    assert [line.split(" ")[0] for line in lines] == [
        f"ci_gcroot_call_seconds{{{labels}}}",
        f"ci_gcroot_ifd_reported{{{labels}}}",
        f"ci_gcroot_ifd_not_valid{{{labels}}}",
        f"ci_gcroot_call_exit_code{{{labels}}}",
    ]
    assert [line.split(" ")[1] for line in lines[1:]] == ["1", "1", "1"]


def test_wrapped_call_runs_in_its_arm(tmp_path, monkeypatch):
    fake = fake_nix(monkeypatch)
    experiment = ci_gcroot.Experiment(arm="on", metrics_url="", host="b1")
    j = job(tmp_path, "refs/pull/3/head")
    assert ci_gcroot.cmd_nix(j, experiment, "flake-check", ["flake", "check"]) == 0
    assert fake.calls == [["nix", *ci_gcroot.nix_options("on"), "flake", "check"]]


def test_failing_push_does_not_fail_the_job(tmp_path, monkeypatch, fake_vm, capfd):
    fake_nix(monkeypatch)
    url, _ = fake_vm(500)
    experiment = ci_gcroot.Experiment(arm="off", metrics_url=url, host="b1")
    j = job(tmp_path, "refs/pull/3/head")
    assert ci_gcroot.cmd_nix(j, experiment, "flake-check", ["flake", "check"]) == 0

    def broken(sample):
        raise RuntimeError("boom")

    monkeypatch.setattr(ci_gcroot, "metric_lines", broken)
    assert ci_gcroot.cmd_nix(j, experiment, "flake-check", ["flake", "check"]) == 0
    err = capfd.readouterr().err
    assert "warning: could not push metrics" in err
    assert "warning: could not record the call: boom" in err


# --- validity of IFD outputs --------------------------------------------------


GCC_DRV_TEXT = (
    'Derive([("lib","/nix/store/aaaa-gcc-lib","",""),'
    '("out","/nix/store/bbbb-gcc","","")],'
    '[("/nix/store/cccc-bash.drv",["out"])],[],"x86_64-linux","/bin/sh",[],[])'
)


def test_drv_output_paths():
    paths = ci_gcroot.drv_output_paths
    assert paths(GCC_DRV_TEXT, ["out"]) == ["/nix/store/bbbb-gcc"]
    assert paths(GCC_DRV_TEXT, ["lib", "out"]) == [
        "/nix/store/aaaa-gcc-lib",
        "/nix/store/bbbb-gcc",
    ]
    assert paths(GCC_DRV_TEXT, ["*"]) == [
        "/nix/store/aaaa-gcc-lib",
        "/nix/store/bbbb-gcc",
    ]
    assert paths(GCC_DRV_TEXT, ["dev"]) is None
    floating = 'Derive([("out","","r:sha256","")],[],[],"x","/bin/sh",[],[])'
    assert paths(floating, ["out"]) is None
    assert paths("DrvWithVersion(...)", ["out"]) is None


def test_outputs_valid_now_asks_nix_store(tmp_path, monkeypatch):
    drv = tmp_path / "gcc.drv"
    drv.write_text(GCC_DRV_TEXT)
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    fake = bin_dir / "nix-store"
    # Prints the arguments that are not "valid": those with "lib" in them.
    fake.write_text(
        "#!/bin/sh\n"
        '[ "$1 $2" = "--check-validity --print-invalid" ] || exit 9\n'
        "shift 2\n"
        'for p; do case "$p" in *lib*) echo "$p";; esac; done\n'
    )
    fake.chmod(0o755)
    monkeypatch.setenv("PATH", str(bin_dir))
    assert ci_gcroot.outputs_valid_now(str(drv), ["out"]) is True
    assert ci_gcroot.outputs_valid_now(str(drv), ["lib", "out"]) is False
    assert ci_gcroot.outputs_valid_now(str(drv), ["dev"]) is None
    assert ci_gcroot.outputs_valid_now(str(tmp_path / "missing.drv"), ["out"]) is None
    monkeypatch.setenv("PATH", str(tmp_path / "empty"))
    assert ci_gcroot.outputs_valid_now(str(drv), ["out"]) is None


def test_ifd_trace_checks_each_newly_reported_output_once():
    asked = []
    answers = {
        (UWSM_DRV, ("out",)): True,
        (UWSM_DRV, ("man",)): False,
        ("/nix/store/aaaa-gcc.drv", ("out",)): False,
        ("/nix/store/bbbb-ca.drv", ("out",)): None,
    }

    def outputs_valid(drv, outputs):
        asked.append((drv, outputs))
        return answers[(drv, tuple(outputs))]

    trace = ci_gcroot.IfdTrace(outputs_valid)
    for dp in (
        f"{UWSM_DRV}^out",
        f"{UWSM_DRV}^out",
        "/nix/store/aaaa-gcc.drv^out",
        "/nix/store/aaaa-gcc.drv^out",
        f"{UWSM_DRV}^out,man",
        "/nix/store/bbbb-ca.drv^out",
    ):
        trace.feed(ifd_warning(dp))
    trace.close()
    assert asked == [
        (UWSM_DRV, ["out"]),
        ("/nix/store/aaaa-gcc.drv", ["out"]),
        (UWSM_DRV, ["man"]),
        ("/nix/store/bbbb-ca.drv", ["out"]),
    ]
    report = trace.report()
    assert report.derived_paths == [
        f"{UWSM_DRV}^out,man",
        "/nix/store/aaaa-gcc.drv^out",
        "/nix/store/bbbb-ca.drv^out",
    ]
    assert report.not_valid == 2


def test_prune_keeps_mr_runs_for_a_week_by_default(monkeypatch, tmp_path):
    calls = []
    monkeypatch.setattr(
        ci_gcroot,
        "prune",
        lambda root, now, mr_max_age, master_max_age: calls.append(
            (root, mr_max_age, master_max_age)
        )
        or [],
    )
    env = {"CI_GCROOT_DIR": str(tmp_path)}
    assert ci_gcroot.main(["prune"], env) == 0
    assert ci_gcroot.main(["prune", "--mr-max-age-hours", "0"], env) == 0
    assert calls == [
        (tmp_path, 168 * 3600, 30 * 86400),
        (tmp_path, 0, 30 * 86400),
    ]
