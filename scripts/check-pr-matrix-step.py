#!/usr/bin/env python3
"""Run the step of fork-pr.yaml that defines the matrix, with a stand-in nix.

Usage: check-pr-matrix-step.py [fork-pr.yaml]. Needs PyYAML, bash and jq.
"""

import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path

import yaml

HEAD = "1" * 40
COMMON = "git+https://forge.example/common?rev=2"
A, B, C = ({"name": f"package-{n}", "label": f"p:{n}"} for n in "abc")

NIX = f"""#!{sys.executable}
import os, sys
args = sys.argv[1:]
if args == ["run", ".#env-aware-nix-run", "--", ".#ncf", "--", "ci", "matrix"]:
    print(os.environ["ORIGINAL"])
elif args[0] == "build" and args[-1] == ".#ncf":
    if os.environ.get("NCF_FAILS"):
        sys.exit(1)
    print("/ncf")
elif args[0] == "run":
    assert args[-4:] == [{COMMON + "#ci-matrix-gate"!r}, "--", "--nixos-config-pr-fixture", {HEAD!r}], args
    assert os.environ["PATH"].startswith("/ncf/bin:")
    assert sys.stdin.read().strip() == os.environ["ORIGINAL"]
    print(os.environ["MISSES"])
    sys.exit(int(os.environ["GATE_STATUS"]))
else:
    sys.exit(f"unexpected nix call: {{args}}")
"""


def main(workflow, work):
    jobs = yaml.safe_load(workflow.read_text())["jobs"]
    (step,) = (s for s in jobs["define-matrix"]["steps"] if s.get("id") == "define")
    (work / "nix").write_text(NIX)
    (work / "nix").chmod(0o755)
    output = work / "output"
    original = [A, B, C]

    def case(name, misses, expected, *, gate=0, status=0, **env):
        output.write_text("")
        result = subprocess.run(
            ["bash", "--noprofile", "--norc", "-eo", "pipefail", "-c", step["run"]],
            env=os.environ
            | {
                "PATH": f"{work}:{os.environ['PATH']}",
                "FORGEJO_OUTPUT": str(output),
                "PR_HEAD_SHA": HEAD,
                "SWL_COMMON": COMMON,
                "ORIGINAL": json.dumps(original),
                "MISSES": misses if isinstance(misses, str) else json.dumps(misses),
                "GATE_STATUS": str(gate),
            }
            | env,
            capture_output=True,
            text=True,
            check=False,
        )
        assert result.returncode == status, (name, result)
        written = output.read_text()
        if expected is None:
            assert written == "", (name, written)
        else:
            (line,) = written.splitlines()
            key, value = line.split("=", 1)
            assert (key, json.loads(value)) == ("configurations", expected), (
                name,
                written,
            )
        print(f"passed: {name}")

    case("some entries verified", [A, C], [A, C])
    case("all entries verified", [], [])
    case("a source leak", [], None, gate=3, status=3)
    case("the gate fails", [], original, gate=1)
    case("ncf does not build", [], original, NCF_FAILS="1")
    case("no output", "", original)
    case("two arrays", "[] []", original)
    case("not JSON", "[", original)
    case("not an array", "{}", original)
    case("another order", [B, A], original)
    case("a repeated entry", [A, A], original)
    case("an unknown entry", [A, {"name": "package-d", "label": "p:d"}], original)
    case("a changed label", [A | {"label": "p:z"}], original)


if __name__ == "__main__":
    default = Path(__file__).resolve().parents[1] / ".forgejo/workflows/fork-pr.yaml"
    with tempfile.TemporaryDirectory(prefix="pr-matrix-step-") as temporary:
        main(Path(sys.argv[1]) if sys.argv[1:] else default, Path(temporary))
