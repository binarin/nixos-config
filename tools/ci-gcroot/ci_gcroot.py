#!/usr/bin/env python3
"""ci-gcroot: keep the store paths of CI jobs alive on a builder between runs.

Roots are indirect GC roots: symlinks that nix registers with the daemon, in
a slot directory chosen by the git ref the job runs for:

  <root>/master/<repo>/<name>/run-<run-id>/
      on refs/heads/master. Once a run's generation is complete, the
      generations of older runs of the same slot are deleted.
  <root>/mr/<run-id>/<repo>/<name>/
      on any other ref. Never replaced; `ci-gcroot prune` deletes them.

<root> is $CI_GCROOT_DIR, else $HOME/gcroots. The ref, repository and run id
come from the Forgejo Actions environment (GITHUB_REF, GITHUB_REPOSITORY,
GITHUB_RUN_ID).

nix is the one on PATH, so the wrapper of `swl ci env` applies its input
overrides to every call made here.

A root is never moved: nix registers it under the symlink's path, so a
renamed link would no longer root anything. nix itself replaces a link
atomically (new link beside it, then rename(2)), and a master slot is
replaced by completing the new generation before the older ones go.

Outputs that evaluation realises for an import from derivation (IFD) are
rooted too, as `ifd-<drv-name>` in the slot of the call that evaluated
them. Every nix call that evaluates runs with trace-import-from-derivation,
which makes nix warn, on stderr, once per realisation request:

  warning: built '<drv>^<outputs>' during evaluation due to an import from derivation

whether the outputs were built, substituted or already valid. stderr is
passed through unchanged while those lines are collected.

Every wrapped nix call (inputs, build, nix) runs with the eval cache off
(--option eval-cache false): a cached evaluation imports nothing and warns
of nothing, so the IFD outputs it relies on could not be traced and rooted.
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import threading
import time
import urllib.parse
from dataclasses import dataclass
from pathlib import Path

MASTER_REF = "refs/heads/master"
FLAKE_INPUTS_NAME = "flake-inputs"
NIX_DEFAULT_NAME = "eval"
GENERATION_PREFIX = "run-"
IFD_LINK_PREFIX = "ifd-"

IFD_WARNING = re.compile(
    r"warning: built '([^']+)' during evaluation due to an import from derivation"
)
ANSI_ESCAPE = re.compile(r"\x1b\[[0-9;?]*[A-Za-z]")
# nix's error when the hash of a fetched input differs from its locked one,
# with the input it was fetching.
NARHASH_MISMATCH = re.compile(
    r"while fetching the input '([^']+)'\s+error: mismatch in field 'narHash'"
)

USAGE = """\
usage:
  ci-gcroot inputs [NIX_ARG...]
      nix flake archive --json, and root every input it lists (slot
      flake-inputs). Retried once when nix fails with a narHash mismatch
      of the checkout itself (a nix bug with smudge filters).
  ci-gcroot build INSTALLABLE [--name NAME] [NIX_ARG...]
      nix build INSTALLABLE with its out-link in slot NAME (default: the
      installable's attribute path). nix's stdout is passed through, so
      --print-out-paths works.
  ci-gcroot nix [--name NAME] -- NIX_ARG...
      nix NIX_ARG..., for calls that only evaluate (nix flake check, nix
      eval): roots what imports from derivation realise in slot NAME
      (default: eval). stdout is passed through.
  Each of these roots the outputs realised for imports from derivation as
  ifd-<drv-name> in its slot.
  ci-gcroot prune [--mr-max-age-hours N] [--master-max-age-days N]
      Delete mr/ runs older than N hours (default 168, a week) and master/
      slots not replaced for N days (default 30).
"""


class UsageError(Exception):
    pass


def log(message: str) -> None:
    print(f"ci-gcroot: {message}", file=sys.stderr, flush=True)


def sanitize(word: str) -> str:
    """A single path component made of [A-Za-z0-9._+-], with no leading or
    trailing dot or underscore."""
    clean = re.sub(r"[^A-Za-z0-9._+-]+", "_", word).strip("._")
    if not clean:
        raise UsageError(f"{word!r} gives an empty path component")
    return clean


def name_from_installable(installable: str) -> str:
    """The slot name for an installable given without --name: its attribute
    path (`.#checks.x86_64-linux.foo` -> `checks.x86_64-linux.foo`), or the
    whole installable when it has none."""
    _, sep, attr = installable.partition("#")
    return sanitize(attr if sep and attr else installable)


def is_master(ref: str) -> bool:
    return ref == MASTER_REF


@dataclass(frozen=True)
class Job:
    root: Path
    ref: str
    repo: str
    run_id: int

    @classmethod
    def from_env(cls, env: dict[str, str]) -> Job:
        missing = [
            v
            for v in ("GITHUB_REF", "GITHUB_REPOSITORY", "GITHUB_RUN_ID")
            if not env.get(v)
        ]
        if missing:
            raise UsageError(f"not set: {', '.join(missing)} (run it in a CI job)")
        run_id = env["GITHUB_RUN_ID"]
        if not run_id.isdigit():
            raise UsageError(f"GITHUB_RUN_ID is not a number: {run_id!r}")
        return cls(
            root=gcroot_dir(env),
            ref=env["GITHUB_REF"],
            repo=sanitize(env["GITHUB_REPOSITORY"].rsplit("/", 1)[-1]),
            run_id=int(run_id),
        )

    def slot(self, name: str) -> Path:
        """The directory this job's roots of slot `name` go into."""
        name = sanitize(name)
        if is_master(self.ref):
            return (
                self.root
                / "master"
                / self.repo
                / name
                / f"{GENERATION_PREFIX}{self.run_id}"
            )
        return self.root / "mr" / str(self.run_id) / self.repo / name

    def finish(self, slot: Path) -> None:
        """Called once `slot` holds this run's roots: on master, the older
        runs' generations of the slot go."""
        if is_master(self.ref):
            drop_older_generations(slot.parent, self.run_id)


def gcroot_dir(env: dict[str, str]) -> Path:
    if env.get("CI_GCROOT_DIR"):
        return Path(env["CI_GCROOT_DIR"])
    if not env.get("HOME"):
        raise UsageError("neither CI_GCROOT_DIR nor HOME is set")
    return Path(env["HOME"]) / "gcroots"


def generation_run_id(path: Path) -> int | None:
    suffix = path.name.removeprefix(GENERATION_PREFIX)
    if path.name.startswith(GENERATION_PREFIX) and suffix.isdigit():
        return int(suffix)
    return None


def drop_older_generations(slot_parent: Path, run_id: int) -> list[Path]:
    """Deletes the generations of runs before `run_id`. A newer run's
    generation stays: that run drops this one when it completes. Errors are
    ignored, as another job may still be adding to a generation; what is
    left goes with the next run."""
    dropped = []
    for gen in sorted(slot_parent.iterdir()):
        older = generation_run_id(gen)
        if older is not None and older < run_id and not gen.is_symlink():
            shutil.rmtree(gen, ignore_errors=True)
            dropped.append(gen)
    return dropped


def input_paths(archive: dict) -> set[str]:
    """The store paths of every input in `nix flake archive --json` output,
    nested inputs included. The flake's own source (the top-level path) is
    left out: it is the checkout itself and needs no fetch, and for a
    git-crypt-unlocked checkout it holds decrypted files."""
    paths: set[str] = set()

    def walk(inputs: dict) -> None:
        for node in inputs.values():
            if node.get("path"):
                paths.add(node["path"])
            walk(node.get("inputs") or {})

    walk(archive.get("inputs") or {})
    return paths


# Given right after `nix` in every call that may evaluate.
NIX_OPTIONS = [
    "--option",
    "trace-import-from-derivation",
    "true",
    "--option",
    "eval-cache",
    "false",
]


# --- imports from derivation ------------------------------------------------


class IfdTrace:
    """Collects the DerivedPaths of nix's trace-import-from-derivation
    warnings from stderr, fed in chunks as they arrive. A derivation reported
    more than once (nix warns on every realisation request, and names only
    the first derivation of a context) is kept once, with the union of its
    outputs."""

    def __init__(self) -> None:
        self._pending = b""
        self._outputs: dict[str, list[str]] = {}

    def feed(self, chunk: bytes) -> None:
        *lines, self._pending = (self._pending + chunk).split(b"\n")
        for line in lines:
            self._parse(line)

    def close(self) -> None:
        if self._pending:
            self._parse(self._pending)
            self._pending = b""

    def _parse(self, line: bytes) -> None:
        text = ANSI_ESCAPE.sub("", line.decode("utf-8", errors="replace"))
        match = IFD_WARNING.search(text)
        if not match:
            return
        drv, sep, outputs = match.group(1).partition("^")
        if not sep or not drv.endswith(".drv") or not outputs:
            return
        known = self._outputs.setdefault(drv, [])
        for output in outputs.split(","):
            if output not in known:
                known.append(output)

    def derived_paths(self) -> list[str]:
        """`<drv>^<out>[,<out>...]`, one per derivation, in the order first
        seen."""
        return [f"{drv}^{','.join(outputs)}" for drv, outputs in self._outputs.items()]


def drv_name(drv: str) -> str:
    """`/nix/store/<hash>-uwsm-0.27.2.drv` -> `uwsm-0.27.2`."""
    base = Path(drv).name.removesuffix(".drv")
    return base.split("-", 1)[1] if "-" in base else base


def ifd_link_names(derived_paths: list[str]) -> dict[str, str]:
    """The link name in the slot for each DerivedPath: `ifd-<drv-name>`; when
    derivations of one name differ (several `SKILL.md`), each of them gets
    the first 8 characters of its hash appended."""
    drvs = [dp.partition("^")[0] for dp in derived_paths]
    counts: dict[str, int] = {}
    for drv in drvs:
        counts[drv_name(drv)] = counts.get(drv_name(drv), 0) + 1
    names = {}
    for dp, drv in zip(derived_paths, drvs):
        name = drv_name(drv)
        if counts[name] > 1:
            name = f"{name}-{Path(drv).name[:8]}"
        names[dp] = sanitize(IFD_LINK_PREFIX + name)
    return names


# --- nix calls -------------------------------------------------------------


def run(cmd: list[str], *, capture: bool = False) -> subprocess.CompletedProcess:
    """Runs `cmd`, stderr passed through. With `capture`, stdout is returned
    as text; otherwise it is passed through too."""
    return subprocess.run(
        cmd,
        stdout=subprocess.PIPE if capture else None,
        text=True,
        check=False,
    )


def write_stderr(data: bytes) -> None:
    view = memoryview(data)
    while view:
        view = view[os.write(2, view) :]


def run_traced(
    cmd: list[str], *, capture: bool = False, keep_stderr: bool = False
) -> tuple[subprocess.CompletedProcess, list[str]]:
    """Runs `cmd` like `run`, its stderr passed through unchanged as it
    arrives, and returns with it the DerivedPaths of the
    import-from-derivation warnings in that stderr. With `keep_stderr`, the
    result's stderr holds that stderr as text too."""
    trace = IfdTrace()
    kept: list[bytes] = []
    sys.stderr.flush()
    proc = subprocess.Popen(
        cmd, stdout=subprocess.PIPE if capture else None, stderr=subprocess.PIPE
    )

    def pump() -> None:
        fd = proc.stderr.fileno()
        while chunk := os.read(fd, 65536):
            write_stderr(chunk)
            trace.feed(chunk)
            if keep_stderr:
                kept.append(chunk)
        trace.close()

    pumper = threading.Thread(target=pump)
    pumper.start()
    stdout = proc.stdout.read().decode() if capture else None
    returncode = proc.wait()
    pumper.join()
    proc.stderr.close()
    if capture:
        proc.stdout.close()
    stderr = b"".join(kept).decode(errors="replace") if keep_stderr else None
    return (
        subprocess.CompletedProcess(cmd, returncode, stdout, stderr),
        trace.derived_paths(),
    )


def run_wrapped(
    nix_args: list[str], *, capture: bool = False, keep_stderr: bool = False
) -> tuple[subprocess.CompletedProcess, list[str]]:
    """`nix NIX_ARG...` traced, with the eval cache off. Returns the call's
    result and the DerivedPaths imported during its evaluation."""
    log("eval cache off for this call")
    return run_traced(
        ["nix", *NIX_OPTIONS, *nix_args], capture=capture, keep_stderr=keep_stderr
    )


class CommandFailed(Exception):
    def __init__(self, cmd: list[str], returncode: int):
        super().__init__(f"`{' '.join(cmd)}` exited with {returncode}")
        self.returncode = returncode


def checked(cmd: list[str], *, capture: bool = False) -> str:
    result = run(cmd, capture=capture)
    if result.returncode != 0:
        raise CommandFailed(cmd, result.returncode)
    return result.stdout or ""


def add_root(link: Path, store_path: str) -> None:
    checked(
        ["nix-store", "--realise", store_path, "--add-root", str(link)],
        capture=True,
    )


def root_ifd_outputs(slot: Path, derived_paths: list[str]) -> None:
    """Roots each DerivedPath in `slot`. Evaluation has realised them, so
    this builds nothing (and is not allowed to: an output that a failed
    evaluation never got is left out). A failure is logged and ignored: the
    job's own work does not depend on it."""
    for dp, name in ifd_link_names(derived_paths).items():
        cmd = [
            "nix",
            "build",
            dp,
            "--out-link",
            str(slot / name),
            "--max-jobs",
            "0",
            "--builders",
            "",
        ]
        if run(cmd, capture=True).returncode == 0:
            log(f"rooted {dp}, imported during evaluation, as {slot / name}")
        else:
            log(f"warning: could not root {dp}, imported during evaluation")


# --- subcommands -----------------------------------------------------------


def self_narhash_mismatch(stderr: str, checkout: Path) -> str | None:
    """The input's URL when nix's `stderr` reports a narHash mismatch while
    fetching a git+file input of `checkout` itself (the checkout or a
    directory above it), else None."""
    match = NARHASH_MISMATCH.search(ANSI_ESCAPE.sub("", stderr))
    if not match:
        return None
    url = urllib.parse.urlsplit(match.group(1))
    if url.scheme != "git+file":
        return None
    fetched = Path(urllib.parse.unquote(url.path)).resolve()
    checkout = checkout.resolve()
    if fetched == checkout or fetched in checkout.parents:
        return match.group(1)
    return None


def cmd_inputs(job: Job, nix_args: list[str]) -> int:
    # The flake.lock of the checkout stays as committed: later steps of the
    # job may read it.
    args = ["flake", "archive", "--json", "--no-write-lock-file", *nix_args]
    result, ifd = run_wrapped(args, capture=True, keep_stderr=True)
    # A nix bug: in a clean git tree with smudge filters (an unlocked
    # git-crypt checkout), `nix flake archive` hashes the flake itself twice
    # in one call, the smudged working tree when locking and the git objects
    # when fetching it by rev, and fails on the difference. Only the first
    # call per rev fails: that call puts the rev's hash in nix's fetcher
    # cache, and the next one uses it.
    mismatched = (
        self_narhash_mismatch(result.stderr or "", Path.cwd())
        if result.returncode != 0
        else None
    )
    if mismatched:
        log(
            f"warning: narHash mismatch of the checkout itself ({mismatched}),"
            " the known nix bug with smudge filters in a clean git tree"
            " (e.g. git-crypt unlocked); retrying once"
        )
        result, retried_ifd = run_wrapped(args, capture=True)
        ifd = list(dict.fromkeys(ifd + retried_ifd))
    slot = job.slot(FLAKE_INPUTS_NAME)
    slot.mkdir(parents=True, exist_ok=True)
    root_ifd_outputs(slot, ifd)
    if result.returncode != 0:
        raise CommandFailed(result.args, result.returncode)
    archive = json.loads(result.stdout)
    paths = sorted(input_paths(archive))
    # One link per store path, named after it, so jobs of a run that share
    # the slot add to it rather than overwrite each other's links.
    for path in paths:
        add_root(slot / Path(path).name, path)
    job.finish(slot)
    log(f"rooted {len(paths)} flake inputs in {slot}")
    return 0


def cmd_build(job: Job, installable: str, name: str, nix_args: list[str]) -> int:
    slot = job.slot(name)
    slot.mkdir(parents=True, exist_ok=True)
    result, ifd = run_wrapped(
        ["build", installable, "--out-link", str(slot / "result"), *nix_args]
    )
    root_ifd_outputs(slot, ifd)
    if result.returncode != 0:
        return result.returncode
    job.finish(slot)
    log(f"rooted {installable} in {slot}")
    return 0


def cmd_nix(job: Job, name: str, nix_args: list[str]) -> int:
    slot = job.slot(name)
    slot.mkdir(parents=True, exist_ok=True)
    result, ifd = run_wrapped(nix_args)
    root_ifd_outputs(slot, ifd)
    if result.returncode != 0:
        return result.returncode
    job.finish(slot)
    return 0


def prune(
    root: Path, now: float, mr_max_age: float, master_max_age: float
) -> list[Path]:
    """Deletes mr/ runs whose directory is at least `mr_max_age` seconds old,
    and master/ slots whose newest generation is at least `master_max_age`
    seconds old. Returns what it deleted."""
    deleted = []
    mr = root / "mr"
    if mr.is_dir():
        for run_dir in sorted(mr.iterdir()):
            if now - run_dir.lstat().st_mtime >= mr_max_age:
                shutil.rmtree(run_dir, ignore_errors=True)
                deleted.append(run_dir)
    master = root / "master"
    if master.is_dir():
        for repo in sorted(master.iterdir()):
            if not repo.is_dir() or repo.is_symlink():
                continue
            for slot in sorted(repo.iterdir()):
                if not slot.is_dir() or slot.is_symlink():
                    continue
                newest = max(
                    [slot.lstat().st_mtime]
                    + [gen.lstat().st_mtime for gen in slot.iterdir()]
                )
                if now - newest >= master_max_age:
                    shutil.rmtree(slot, ignore_errors=True)
                    deleted.append(slot)
            try:
                repo.rmdir()
            except OSError:
                # Not empty: it still has slots.
                pass
    return deleted


# --- command line ----------------------------------------------------------


def take_option(args: list[str], option: str) -> tuple[str | None, list[str]]:
    """Removes `option VALUE` or `option=VALUE` from `args`."""
    rest = []
    value = None
    i = 0
    while i < len(args):
        arg = args[i]
        if arg == option:
            if i + 1 >= len(args):
                raise UsageError(f"{option} needs a value")
            value = args[i + 1]
            i += 2
            continue
        if arg.startswith(option + "="):
            value = arg.split("=", 1)[1]
        else:
            rest.append(arg)
        i += 1
    return value, rest


def number_option(
    args: list[str], option: str, default: float
) -> tuple[float, list[str]]:
    value, rest = take_option(args, option)
    if value is None:
        return default, rest
    try:
        return float(value), rest
    except ValueError:
        raise UsageError(f"{option}: not a number: {value!r}") from None


def main(argv: list[str], env: dict[str, str]) -> int:
    if not argv or argv[0] in ("-h", "--help", "help"):
        print(USAGE, end="")
        return 0 if argv else 2
    command, args = argv[0], argv[1:]
    if command == "prune":
        hours, args = number_option(args, "--mr-max-age-hours", 168)
        days, args = number_option(args, "--master-max-age-days", 30)
        if args:
            raise UsageError(f"prune: unexpected arguments: {' '.join(args)}")
        root = gcroot_dir(env)
        for path in prune(root, time.time(), hours * 3600, days * 86400):
            log(f"deleted {path}")
        return 0
    job = Job.from_env(env)
    if command == "inputs":
        return cmd_inputs(job, args)
    if command == "build":
        name, args = take_option(args, "--name")
        if not args or args[0].startswith("-"):
            raise UsageError("build: the installable comes first")
        installable, nix_args = args[0], args[1:]
        return cmd_build(
            job,
            installable,
            name or name_from_installable(installable),
            nix_args,
        )
    if command == "nix":
        if "--" not in args:
            raise UsageError("nix: the nix arguments follow `--`")
        split = args.index("--")
        name, rest = take_option(args[:split], "--name")
        if rest:
            raise UsageError(f"nix: unexpected arguments: {' '.join(rest)}")
        if not args[split + 1 :]:
            raise UsageError("nix: no nix arguments after `--`")
        return cmd_nix(job, name or NIX_DEFAULT_NAME, args[split + 1 :])
    raise UsageError(f"unknown command {command!r}")


def entry() -> None:
    try:
        sys.exit(main(sys.argv[1:], dict(os.environ)))
    except UsageError as e:
        log(f"error: {e}")
        print(USAGE, end="", file=sys.stderr)
        sys.exit(2)
    except CommandFailed as e:
        log(f"error: {e}")
        sys.exit(e.returncode or 1)


if __name__ == "__main__":
    entry()
