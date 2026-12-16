"""Replay the PR snapshot adapter with real swl and mock Nix and fake-unlock.

Run: python3 scripts/pr-ci-snapshot.py /absolute/path/to/snapshot-capable/bin/swl
Requires PyYAML, Bash, git and jq; no Forgejo, Nix store, or secret access.
"""

import json
import os
import subprocess as sp
import sys
import tempfile
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from threading import Thread

import yaml

FORGEJO = Path(__file__).resolve().parents[1] / ".forgejo"
PIN = "1" * 40
ORIGINAL = '[{"name":"warm","label":"p:warm"},{"name":"cold","label":"p:cold"}]'
MISSES = '[{"name":"cold","label":"p:cold"}]'


def load(name):
    return yaml.load((FORGEJO / name).read_text(), Loader=yaml.BaseLoader)


def action(name):
    return load(f"actions/{name}/action.yaml")["runs"]["steps"]


def fixture(work, swl):
    jobs = load("workflows/fork-pr.yaml")["jobs"]
    producer, worker = jobs["define-matrix"]["steps"], jobs["nix-build"]["steps"]
    assert (
        producer[0]
        == worker[0]
        == {
            "uses": "actions/checkout@v4",
            "with": {"ref": "${{ github.event.pull_request.head.sha }}"},
        }
    )
    assert producer[1]["uses"] == worker[1]["uses"] == "./.forgejo/actions/pr-ci-env"
    assert producer[1]["with"] == {"capture-snapshot": "true"}
    assert worker[1]["with"] == {
        "input-snapshot": "${{ needs.define-matrix.outputs.input-snapshot }}"
    }
    assert producer[2] == worker[2] == {"uses": "./.forgejo/actions/fake-unlock"}
    assert producer[3] == worker[3] == {"run": "nix run .#ci-gcroot -- inputs"}
    assert worker[4]["uses"] == "./.forgejo/actions/build-nix"
    assert (
        producer[5]["env"]["SWL_INPUT_SNAPSHOT"]
        == jobs["define-matrix"]["outputs"]["input-snapshot"]
        == "${{ steps.pr-ci-env.outputs.input-snapshot }}"
    )
    setup, require_wrapper = action("pr-ci-env")
    (fake_unlock,) = action("fake-unlock")
    (build,) = action("build-nix")

    mock = """
import os, sys
from pathlib import Path

args = sys.argv[1:]
env = os.environ
if args[:7] == ['run', '--no-write-lock-file', '--inputs-from', '.', 'common#swl', '--', 'ci']:
    os.execv(env['FIXTURE_SWL'], [env['FIXTURE_SWL'], *args[6:]])
if args[-1:] == ['common#ci-matrix-gate']:
    assert args == ['build', '--no-update-lock-file', '--no-write-lock-file', '--no-link',
                    '--print-out-paths', '--inputs-from', '.', 'common#ci-matrix-gate'], args
    print(env['MOCK_BIN'].removesuffix('/bin'))
    sys.exit(0)
if Path(sys.argv[0]).name == 'ci-matrix-gate':
    assert args[0] == '--nixos-config-pr-fixture' and args[-1] == env['PR_HEAD_SHA'], args
    assert sys.stdin.read().strip() == env['ORIGINAL'], args
    if env['SWL_INPUT_SNAPSHOT']:
        assert args[1] == '--swl-snapshot' and len(args) == 4, args
        assert Path(args[2]).read_text() == env['SWL_INPUT_SNAPSHOT'] + '\\n'
        assert Path(args[2]).parent == Path(env['RUNNER_TEMP'])
    else:
        assert len(args) == 2, args
    print(env['MISSES'])
    sys.exit(int(env.get('GATE_STATUS', '0')))
if env.get('EXPECT_PIN'):
    i = args.index('--override-input')
    assert args[i+1:i+3] == ['common', env['EXPECT_PIN']], args
    args = [arg for arg in args[:i] + args[i+3:] if arg != '--no-write-lock-file']
    if env.get('PIN_UNAVAILABLE'):
        sys.exit(12)
assert '--override-input' not in args, args
if args == ['run', '.#env-aware-nix-run', '--', '.#ncf', '--', 'ci', 'fake-unlock']:
    fixture = Path('demo.jwe')
    assert fixture.read_text() == 'encrypted fixture'
    fixture.write_text('fake fixture')
else:
    assert Path('demo.jwe').read_text() == 'fake fixture', args
    if args[-1:] == ['.#ncf'] and args[0] == 'build':
        print(env['MOCK_BIN'].removesuffix('/bin'))
    elif args == ['run', '.#env-aware-nix-run', '--', '.#ncf', '--', 'ci', 'matrix']:
        print(env['ORIGINAL'])
    elif args[-2:] == ['build-path', 'cold']:
        print('.#ciMatrix.x86_64-linux.cold')
    elif args[-2:] == ['expand-matrix-entry', 'cold']:
        print('cold')
    elif args == ['run', '.#ci-gcroot', '--', 'build', '.#ciMatrix.x86_64-linux.cold', '--name', 'cold', '--print-out-paths']:
        print('/nix/store/mock-output')
    else:
        assert args in [['run', '.#ci-gcroot', '--', 'inputs'],
            ['run', '.#ci-gcroot', '--', 'nix', '--name', 'flake-check', '--', 'flake', 'check'],
            ['run', '.#check-no-flake-source-leak', '--', '--entry', 'cold', '/nix/store/mock-output']], args
"""
    bin_dir = work / "bin"
    bin_dir.mkdir()
    for tool in ("nix", "determinate-nix", "ci-matrix-gate"):
        executable = bin_dir / tool
        executable.write_text(f"#!{sys.executable}\n{mock}")
        executable.chmod(0o755)

    def git(repo, *args):
        return sp.check_output(
            [
                "git",
                "-c",
                "commit.gpgsign=false",
                "-c",
                "user.name=Fixture",
                "-c",
                "user.email=fixture@example.invalid",
                *args,
            ],
            cwd=repo,
            text=True,
        ).strip()

    seed, downstream, unstacked = (
        work / repo for repo in ("seed", "worker", "ordinary")
    )
    seed.mkdir()
    git(seed, "init", "-q")
    (seed / "flake.nix").write_text("{ outputs = { self }: {}; }\n")
    (seed / "demo.jwe").write_text("encrypted fixture")
    git(seed, "add", ".")
    git(seed, "commit", "-qm", "Unstacked")
    ordinary = git(seed, "rev-parse", "HEAD")
    manifest = '[inputs.common]\nrepo = "swan-lake-common"\nmr = 1\n'
    (seed / "swl.toml").write_text(manifest)
    git(seed, "add", "swl.toml")
    git(seed, "commit", "-qm", "Stacked")
    head = git(seed, "rev-parse", "HEAD")
    for repo, rev in ((downstream, head), (unstacked, ordinary)):
        git(work, "clone", "-q", seed, repo)
        git(repo, "checkout", "-q", "--detach", rev)

    output, path_file = work / "output", work / "path"
    env = dict(
        os.environ,
        PATH=f"{bin_dir}:{os.environ['PATH']}",
        RUNNER_TEMP=str(work),
        FORGEJO_OUTPUT=str(output),
        GITHUB_PATH=str(path_file),
        FIXTURE_SWL=str(swl),
        MOCK_BIN=str(bin_dir),
        PR_HEAD_SHA=head,
        SWL_INPUT_SNAPSHOT="",
        CAPTURE_SNAPSHOT="false",
        ORIGINAL=ORIGINAL,
        MISSES=MISSES,
        CONFIG_NAME="cold",
        PATHS_FILE="",
    )
    env.pop("SWL_FORGE_GIT", None)

    def run(step, checkout, job, status=0, *, activate=True):
        output.write_text("")
        path_file.write_text("")
        result = sp.run(
            ["bash", "--noprofile", "--norc", "-eo", "pipefail", "-c", step["run"]],
            cwd=checkout,
            env=job,
            text=True,
            capture_output=True,
            check=False,
        )
        assert result.returncode == status, result
        if activate:
            for path in path_file.read_text().splitlines():
                job["PATH"] = path + ":" + job["PATH"]
        return dict(line.split("=", 1) for line in output.read_text().splitlines())

    requests = []

    class Forge(BaseHTTPRequestHandler):
        def log_message(self, *_):
            pass

        def do_GET(self):
            requests.append(self.path)
            self.send_response(200)
            self.end_headers()
            self.wfile.write(
                json.dumps(
                    {
                        "number": 1,
                        "state": "open",
                        "head": {"sha": PIN if len(requests) == 1 else "2" * 40},
                    }
                ).encode()
            )

    with ThreadingHTTPServer(("127.0.0.1", 0), Forge) as server:
        Thread(target=server.serve_forever, daemon=True).start()
        env["SWL_FORGE_API"] = f"http://127.0.0.1:{server.server_port}/api/v1"
        capture = dict(env, CAPTURE_SNAPSHOT="true")
        outputs = run(setup, seed, capture)
        snapshot = outputs["input-snapshot"]
        assert json.loads(snapshot) == {
            "version": 1,
            "checkout": head,
            "inputs": [
                {"path": "common", "repo": "swan-lake-common", "mr": 1, "rev": PIN}
            ],
        }
        capture.update(
            SWL_INPUT_SNAPSHOT=snapshot,
            SNAPSHOT_BIN=outputs["snapshot-bin"],
            EXPECT_PIN="git+https://forgejo.lynx-lizard.ts.net/binarin/swan-lake-common?ref=refs/pull/1/head&rev="
            + PIN,
        )
        run(require_wrapper, seed, capture)
        run(fake_unlock, seed, capture)
        run(producer[3], seed, capture)
        run(producer[4], seed, capture)
        for extra, expected in (
            ({}, MISSES),
            ({"GATE_STATUS": "17"}, ORIGINAL),
            ({"MISSES": "[] []"}, ORIGINAL),
            ({"SWL_INPUT_SNAPSHOT": ""}, ORIGINAL),
        ):
            assert run(producer[5], seed, capture | extra) == {
                "configurations": expected
            }
        run(producer[5], seed, capture | {"GATE_STATUS": "3"}, status=3)
        assert not list(work.glob("swl-snapshot.*"))
        assert git(seed, "status", "--porcelain") == "M demo.jwe"

        for bad, status in (
            ("", 1),
            ("$(touch should-not-exist)", 2),
            (snapshot.replace(head, ordinary), 2),
        ):
            run(setup, downstream, env | {"SWL_INPUT_SNAPSHOT": bad}, status=status)
        assert not (downstream / "should-not-exist").exists()
        (downstream / "swl.toml").write_text(manifest + "\n")
        run(setup, downstream, env | {"SWL_INPUT_SNAPSHOT": snapshot}, status=1)
        (downstream / "swl.toml").write_text(manifest)
        job = env | {
            "SWL_INPUT_SNAPSHOT": snapshot,
            "EXPECT_PIN": capture["EXPECT_PIN"],
        }
        registered = run(setup, downstream, job, activate=False)
        run(
            require_wrapper,
            downstream,
            job | {"SNAPSHOT_BIN": registered["snapshot-bin"]},
            status=1,
        )
        assert git(downstream, "status", "--porcelain") == ""
        outputs = run(setup, downstream, job)
        assert outputs.keys() == {"snapshot-bin"}
        job["SNAPSHOT_BIN"] = outputs["snapshot-bin"]
        run(require_wrapper, downstream, job)
        run(fake_unlock, downstream, job)
        run(worker[3], downstream, job)
        run(build, downstream, job | {"PIN_UNAVAILABLE": "1"}, status=12)
        run(build, downstream, job)
        assert git(downstream, "status", "--porcelain") == "M demo.jwe"
        assert requests == ["/api/v1/repos/binarin/swan-lake-common/pulls/1"]
        server.shutdown()

    local = env | {
        "PR_HEAD_SHA": ordinary,
        "CAPTURE_SNAPSHOT": "true",
        "SNAPSHOT_BIN": "",
    }
    assert run(setup, unstacked, local) == {} and local["PATH"] == env["PATH"]
    run(require_wrapper, unstacked, local)
    run(fake_unlock, unstacked, local)
    run(producer[3], unstacked, local)
    run(producer[4], unstacked, local)
    assert run(producer[5], unstacked, local) == {"configurations": MISSES}
    run(build, unstacked, local)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="nixos-config-pr-snapshot-") as temp:
        fixture(Path(temp), Path(sys.argv[1]).resolve(strict=True))
    print("nixos-config PR snapshot adapter passed")
