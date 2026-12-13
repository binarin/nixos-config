"""Tests for the CI matrix names and build paths of `ncf ci`."""

import json
import subprocess
from pathlib import Path

import pytest

from ncf.commands import ci
from ncf.commands.ci import expand_matrix_entry, get_build_path, run_matrix


@pytest.mark.parametrize(
    "entry,name",
    [
        ("deploy-system-acme", "deploy-system-acme"),
        ("test-nct-clippy", "test-nct-clippy"),
        ("d:system:acme", "deploy-system-acme"),
        ("d:user:b-adb-k", "deploy-user-b-adb-k"),
        ("c:iso", "nixos-config-iso"),
        ("h:me", "home-config-me"),
        ("p:ncf", "package-ncf"),
        ("s:default", "devshell-default"),
        ("m:host", "system-config-host"),
    ],
)
def test_matrix_entries_expand_to_their_ci_matrix_names(entry, name):
    assert expand_matrix_entry(entry) == name


def test_unknown_or_malformed_prefixes_are_refused():
    with pytest.raises(ValueError, match="Unknown prefix"):
        expand_matrix_entry("x:thing")
    with pytest.raises(ValueError, match="Invalid deploy entry"):
        expand_matrix_entry("d:acme")


def test_build_path_is_the_ci_matrix_attribute():
    assert get_build_path("package-ncf") == ".#ciMatrix.x86_64-linux.package-ncf"
    assert get_build_path("d:system:acme") == (
        ".#ciMatrix.x86_64-linux.deploy-system-acme"
    )


def test_matrix_is_the_flakes_ci_matrix_labels(monkeypatch, capsys):
    jobs = [
        {"label": "d:system:acme", "name": "deploy-system-acme"},
        {"label": "t:nct-clippy", "name": "test-nct-clippy"},
    ]
    commands = []

    def fake_run_command(cmd, cwd=None, **kwargs):
        commands.append(cmd)
        return subprocess.CompletedProcess(cmd, 0, stdout=json.dumps(jobs), stderr="")

    monkeypatch.setattr(ci.config, "find_repo_root", lambda: Path("/repo"))
    monkeypatch.setattr(ci, "run_command", fake_run_command)
    run_matrix()
    assert commands == [
        ["nix", "eval", "--json", ".#ciMatrixLabels.x86_64-linux"],
    ]
    assert json.loads(capsys.readouterr().out) == jobs
