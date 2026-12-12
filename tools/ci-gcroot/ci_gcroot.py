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

whether the outputs were built, substituted or already valid. nix warns
before it realises them, so as each warning arrives the outputs' validity
is queried (nix-store --check-validity): an output not valid yet is one that
evaluation had to fetch or build. stderr is passed through unchanged while
those lines are collected.

Eval-cache experiment. A cached evaluation imports nothing and warns of
nothing, so with the eval cache on, a rerun of a commit leaves its IFD
outputs unrooted; with it off, every call evaluates afresh. Each wrapped nix
call (inputs, build, nix) runs in one of two arms, chosen by a fair coin:
`off` (--option eval-cache false) or `on` (--option eval-cache true).
$CI_GCROOT_EVAL_CACHE=on|off overrides the coin. Tracing is on in both.

After the call, one sample per metric is pushed, best effort (a 2 s timeout;
a failure is a warning), in the Prometheus text format to
$CI_GCROOT_METRICS_URL (VictoriaMetrics' /api/v1/import/prometheus); unset
or empty, nothing is pushed. The builders' NixOS configuration sets it for
the runners. Metrics, each with the labels arm (on, off), repo, ref_class
(master, mr), subcommand (inputs, build, nix), slot (the slot name: the CI
matrix entry, a fixed set per repo; never the run id) and host:

  ci_gcroot_call_seconds    wall time of the wrapped nix call
  ci_gcroot_ifd_reported    derivations nix reported realising for IFD
  ci_gcroot_ifd_not_valid   of those, the ones with an output not valid yet
                            when the warning arrived (best effort: a fast
                            substitution can win the race)
  ci_gcroot_call_exit_code  the nix call's exit status

Comparing the arms in MetricsQL, e.g. over two weeks:

  mean wall time per arm and slot:
    sum by (arm, slot) (sum_over_time(ci_gcroot_call_seconds[14d]))
      / sum by (arm, slot) (count_over_time(ci_gcroot_call_seconds[14d]))
  IFD outputs that evaluation had to fetch or build, per arm (IFD that an
  'on' call leaves unrooted can be collected, and shows up here later):
    sum by (arm) (sum_over_time(ci_gcroot_ifd_not_valid[14d]))
  calls that reported any IFD (none does on an eval-cache hit), per arm:
    sum by (arm) (count_gt_over_time(ci_gcroot_ifd_reported[14d], 0))
"""

from __future__ import annotations

import json
import os
import random
import re
import shutil
import socket
import subprocess
import sys
import threading
import time
import urllib.parse
import urllib.request
from collections.abc import Callable
from dataclasses import dataclass
from pathlib import Path

MASTER_REF = "refs/heads/master"
FLAKE_INPUTS_NAME = "flake-inputs"
NIX_DEFAULT_NAME = "eval"
GENERATION_PREFIX = "run-"
IFD_LINK_PREFIX = "ifd-"

EVAL_CACHE_ARMS = ("off", "on")
EVAL_CACHE_ENV = "CI_GCROOT_EVAL_CACHE"
METRICS_URL_ENV = "CI_GCROOT_METRICS_URL"
METRICS_PUSH_TIMEOUT_SECONDS = 2.0
VALIDITY_CHECK_TIMEOUT_SECONDS = 5.0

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


def ref_class(ref: str) -> str:
    return "master" if is_master(ref) else "mr"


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


# --- the eval-cache experiment ----------------------------------------------


def eval_cache_arm(env: dict[str, str], rng: random.Random) -> str:
    """$CI_GCROOT_EVAL_CACHE when set, else a fair coin."""
    override = env.get(EVAL_CACHE_ENV)
    if override:
        if override not in EVAL_CACHE_ARMS:
            raise UsageError(
                f"{EVAL_CACHE_ENV} is {override!r}, not one of"
                f" {', '.join(EVAL_CACHE_ARMS)}"
            )
        return override
    return rng.choice(EVAL_CACHE_ARMS)


def nix_options(arm: str) -> list[str]:
    """Given right after `nix` in every call that may evaluate."""
    return [
        "--option",
        "trace-import-from-derivation",
        "true",
        "--option",
        "eval-cache",
        "true" if arm == "on" else "false",
    ]


@dataclass(frozen=True)
class Experiment:
    """The arm of this process's one wrapped nix call, and where its samples
    go (no push when `metrics_url` is empty)."""

    arm: str
    metrics_url: str
    host: str

    @classmethod
    def from_env(cls, env: dict[str, str], rng: random.Random) -> Experiment:
        return cls(
            arm=eval_cache_arm(env, rng),
            metrics_url=env.get(METRICS_URL_ENV, ""),
            host=socket.gethostname(),
        )


@dataclass(frozen=True)
class CallSample:
    arm: str
    repo: str
    ref_class: str
    subcommand: str
    slot: str
    host: str
    seconds: float
    ifd_reported: int
    ifd_not_valid: int
    exit_code: int
    timestamp: float


def label_value(value: str) -> str:
    return value.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n")


def metric_lines(sample: CallSample) -> str:
    """The sample in the Prometheus text format, one line per metric, each
    with the call's end as its timestamp (in milliseconds)."""
    labels = ",".join(
        f'{key}="{label_value(value)}"'
        for key, value in (
            ("arm", sample.arm),
            ("repo", sample.repo),
            ("ref_class", sample.ref_class),
            ("subcommand", sample.subcommand),
            ("slot", sample.slot),
            ("host", sample.host),
        )
    )
    millis = int(sample.timestamp * 1000)
    return "".join(
        f"{name}{{{labels}}} {value} {millis}\n"
        for name, value in (
            ("ci_gcroot_call_seconds", f"{sample.seconds:.3f}"),
            ("ci_gcroot_ifd_reported", sample.ifd_reported),
            ("ci_gcroot_ifd_not_valid", sample.ifd_not_valid),
            ("ci_gcroot_call_exit_code", sample.exit_code),
        )
    )


def push_metrics(
    url: str, body: str, timeout: float = METRICS_PUSH_TIMEOUT_SECONDS
) -> bool:
    """POSTs `body` to `url`. Any failure is logged as a warning, never
    raised: the job does not depend on it."""
    try:
        request = urllib.request.Request(
            url,
            data=body.encode(),
            method="POST",
            headers={"Content-Type": "text/plain"},
        )
        with urllib.request.urlopen(request, timeout=timeout) as response:
            response.read()
        return True
    except Exception as e:  # noqa: BLE001 -- best effort, whatever went wrong
        log(f"warning: could not push metrics to {url}: {e}")
        return False


def record_call(experiment: Experiment, sample: CallSample) -> None:
    if experiment.metrics_url:
        push_metrics(experiment.metrics_url, metric_lines(sample))


# --- imports from derivation ------------------------------------------------


DRV_OUTPUT = re.compile(r'\("([^"]*)","([^"]*)","[^"]*","[^"]*"\)')


def drv_output_paths(drv_text: str, outputs: list[str]) -> list[str] | None:
    """The store paths of `outputs` (`*`: all) in the ATerm of a derivation,
    or None when one has no known path (content-addressed) or is missing."""
    if not drv_text.startswith("Derive(["):
        return None
    # The outputs are the first list: up to the first `)],`.
    listed = drv_text[len("Derive([") : drv_text.find(")],") + 1]
    paths = dict(DRV_OUTPUT.findall(listed))
    wanted = list(paths) if "*" in outputs else outputs
    if not wanted or any(not paths.get(output) for output in wanted):
        return None
    return [paths[output] for output in wanted]


def outputs_valid_now(drv: str, outputs: list[str]) -> bool | None:
    """Whether every one of `outputs` of `drv` is a valid store path right
    now; None when that cannot be told."""
    try:
        paths = drv_output_paths(Path(drv).read_text(), outputs)
        if paths is None:
            return None
        result = subprocess.run(
            ["nix-store", "--check-validity", "--print-invalid", *paths],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=VALIDITY_CHECK_TIMEOUT_SECONDS,
            check=False,
        )
    except (OSError, UnicodeDecodeError, subprocess.SubprocessError):
        return None
    if result.returncode != 0:
        return None
    return not result.stdout.strip()


@dataclass(frozen=True)
class IfdReport:
    # `<drv>^<out>[,<out>...]`, one per derivation, in the order first seen.
    derived_paths: list[str]
    # How many of those had an output not valid when first reported.
    not_valid: int


class IfdTrace:
    """Collects the DerivedPaths of nix's trace-import-from-derivation
    warnings from stderr, fed in chunks as they arrive. A derivation reported
    more than once (nix warns on every realisation request, and names only
    the first derivation of a context) is kept once, with the union of its
    outputs. Each newly reported output is passed to `outputs_valid` at once;
    a derivation it answers False for counts as not valid."""

    def __init__(
        self,
        outputs_valid: Callable[[str, list[str]], bool | None] | None = None,
    ) -> None:
        self._pending = b""
        self._outputs: dict[str, list[str]] = {}
        self._outputs_valid = outputs_valid
        self._not_valid: set[str] = set()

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
        new = []
        for output in outputs.split(","):
            if output not in known and output not in new:
                new.append(output)
        known.extend(new)
        if new and self._outputs_valid and self._outputs_valid(drv, new) is False:
            self._not_valid.add(drv)

    def derived_paths(self) -> list[str]:
        """`<drv>^<out>[,<out>...]`, one per derivation, in the order first
        seen."""
        return [f"{drv}^{','.join(outputs)}" for drv, outputs in self._outputs.items()]

    def report(self) -> IfdReport:
        return IfdReport(self.derived_paths(), len(self._not_valid))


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
) -> tuple[subprocess.CompletedProcess, IfdReport]:
    """Runs `cmd` like `run`, its stderr passed through unchanged as it
    arrives, and returns with it the import-from-derivation warnings in that
    stderr. With `keep_stderr`, the result's stderr holds that stderr as
    text too."""
    trace = IfdTrace(outputs_valid_now)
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
        trace.report(),
    )


def run_wrapped(
    job: Job,
    experiment: Experiment,
    subcommand: str,
    name: str,
    nix_args: list[str],
    *,
    capture: bool = False,
    keep_stderr: bool = False,
) -> tuple[subprocess.CompletedProcess, list[str]]:
    """`nix NIX_ARG...` traced, in the experiment's arm, timed and recorded.
    Returns the call's result and the DerivedPaths imported during its
    evaluation."""
    log(f"eval cache {experiment.arm} for this call")
    started = time.monotonic()
    result, ifd = run_traced(
        ["nix", *nix_options(experiment.arm), *nix_args],
        capture=capture,
        keep_stderr=keep_stderr,
    )
    seconds = time.monotonic() - started
    try:
        record_call(
            experiment,
            CallSample(
                arm=experiment.arm,
                repo=job.repo,
                ref_class=ref_class(job.ref),
                subcommand=subcommand,
                slot=sanitize(name),
                host=experiment.host,
                seconds=seconds,
                ifd_reported=len(ifd.derived_paths),
                ifd_not_valid=ifd.not_valid,
                exit_code=result.returncode,
                timestamp=time.time(),
            ),
        )
    except Exception as e:  # noqa: BLE001 -- the job never depends on it
        log(f"warning: could not record the call: {e}")
    return result, ifd.derived_paths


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


def cmd_inputs(job: Job, experiment: Experiment, nix_args: list[str]) -> int:
    # The flake.lock of the checkout stays as committed: later steps of the
    # job may read it.
    args = ["flake", "archive", "--json", "--no-write-lock-file", *nix_args]
    result, ifd = run_wrapped(
        job,
        experiment,
        "inputs",
        FLAKE_INPUTS_NAME,
        args,
        capture=True,
        keep_stderr=True,
    )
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
        result, retried_ifd = run_wrapped(
            job, experiment, "inputs", FLAKE_INPUTS_NAME, args, capture=True
        )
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


def cmd_build(
    job: Job, experiment: Experiment, installable: str, name: str, nix_args: list[str]
) -> int:
    slot = job.slot(name)
    slot.mkdir(parents=True, exist_ok=True)
    result, ifd = run_wrapped(
        job,
        experiment,
        "build",
        name,
        ["build", installable, "--out-link", str(slot / "result"), *nix_args],
    )
    root_ifd_outputs(slot, ifd)
    if result.returncode != 0:
        return result.returncode
    job.finish(slot)
    log(f"rooted {installable} in {slot}")
    return 0


def cmd_nix(job: Job, experiment: Experiment, name: str, nix_args: list[str]) -> int:
    slot = job.slot(name)
    slot.mkdir(parents=True, exist_ok=True)
    result, ifd = run_wrapped(job, experiment, "nix", name, nix_args)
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
    experiment = Experiment.from_env(env, random.SystemRandom())
    if command == "inputs":
        return cmd_inputs(job, experiment, args)
    if command == "build":
        name, args = take_option(args, "--name")
        if not args or args[0].startswith("-"):
            raise UsageError("build: the installable comes first")
        installable, nix_args = args[0], args[1:]
        return cmd_build(
            job,
            experiment,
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
        return cmd_nix(job, experiment, name or NIX_DEFAULT_NAME, args[split + 1 :])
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
