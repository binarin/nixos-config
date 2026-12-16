"""Read-only proof of the nixos-config PR fake unlock, not a dirty-tree policy."""

import hashlib
import os
import re
import stat
import subprocess
from pathlib import Path

from .ci import generate_fake_content_for_file


class UnverifiedFixture(Exception):
    pass


def require(condition: bool, reason: str) -> None:
    if not condition:
        raise UnverifiedFixture(reason)


def git(*args: str, data: bytes = b"", committed_attrs: bool = False) -> bytes:
    env = dict(os.environ, GIT_OPTIONAL_LOCKS="0")
    options = ["--no-replace-objects"]
    if committed_attrs:
        env["GIT_ATTR_NOSYSTEM"] = "1"
        options += ["-c", "core.attributesFile=/dev/null"]
    result = subprocess.run(
        ["git", *options, *args], input=data, capture_output=True, env=env, check=False
    )
    require(result.returncode == 0, "git probe failed")
    return result.stdout


def blob_id(data: bytes) -> bytes:
    return hashlib.sha1(f"blob {len(data)}\0".encode() + data).hexdigest().encode()


def fixture_tree(commit: str, *, stacked: bool) -> dict[Path, tuple[bytes, bytes]]:
    """Derive the expected source from HEAD; the actual edited bytes aren't inputs."""
    tree = {}
    index = []
    paths = []
    for record in git("ls-tree", "-rz", commit).split(b"\0")[:-1]:
        entry, name = record.split(b"\t", 1)
        mode, kind, oid = entry.split()
        require(
            kind == b"blob"
            and mode in (b"100644", b"100755", b"120000")
            and re.fullmatch(rb"[A-Za-z0-9_+.@/-]+", name) is not None,
            "unsupported tracked path or type",
        )
        path = Path(name.decode("ascii"))
        require(
            not path.is_absolute()
            and path.as_posix().encode() == name
            and all(part not in ("..", ".git") for part in path.parts),
            "unsupported tracked path",
        )
        tree[path] = (mode, oid)
        paths.append(name)
        index.append(b"H " + mode + b" " + oid + b" 0\t" + name)
    actual_index = git("ls-files", "-v", "--stage", "-z").split(b"\0")[:-1]
    require(sorted(index) == sorted(actual_index), "index differs from HEAD")
    for name in ("flake.nix", "flake.lock"):
        require(tree.get(Path(name), (None,))[0] == b"100644", "missing flake files")
    manifest = Path("swl.toml")
    if stacked:
        require(
            tree.get(manifest, (None,))[0] in (b"100644", b"100755"),
            "missing regular committed swl.toml",
        )

    args = ("check-attr", "--all", "-z", "--stdin")
    data = b"\0".join([*sorted(paths), b""])
    attrs = git(*args, "--cached", data=data, committed_attrs=True)
    require(attrs == git(*args, data=data), "attributes differ from HEAD")
    fields = attrs.split(b"\0")[:-1]
    by_path: dict[Path, dict[bytes, bytes]] = {}
    for name, key, value in zip(*[iter(fields)] * 3, strict=True):
        by_path.setdefault(Path(name.decode("ascii")), {})[key] = value
    require(bool(by_path), "no git-crypt fixture paths")
    for path, attributes in by_path.items():
        mode, oid = tree[path]
        require(
            path != manifest
            and attributes == {b"filter": b"git-crypt", b"diff": b"git-crypt"}
            and mode in (b"100644", b"100755")
            and git("cat-file", "blob", oid.decode()).startswith(b"\0GITCRYPT\0"),
            "unsupported fixture attributes or blob",
        )
        tree[path] = (mode, blob_id(generate_fake_content_for_file(path).encode()))
    return tree


def file_stamp(info: os.stat_result) -> tuple[int, ...]:
    return (
        info.st_dev,
        info.st_ino,
        info.st_mode,
        info.st_size,
        info.st_mtime_ns,
        info.st_ctime_ns,
    )


def verify_tree(root: Path, tree: dict[Path, tuple[bytes, bytes]], *, checkout: bool):
    files = set()
    dirs = {parent for path in tree for parent in path.parents}
    stamps = {}

    def walk(directory: Path):
        for path in (root / directory).iterdir():
            relative = directory / path.name
            if checkout and relative == Path(".git"):
                continue
            info = path.lstat()
            stamps[relative] = file_stamp(info)
            mode = info.st_mode
            if stat.S_ISDIR(mode):
                require(relative in dirs, "unexpected directory")
                walk(relative)
                continue
            require(relative in tree, "unexpected file")
            expected_mode, oid = tree[relative]
            if stat.S_ISLNK(mode):
                require(expected_mode == b"120000", "unexpected symlink")
                contents = os.fsencode(os.readlink(path))
            else:
                executable = b"100755" if mode & stat.S_IXUSR else b"100644"
                require(
                    stat.S_ISREG(mode) and expected_mode == executable,
                    "tracked mode or type changed",
                )
                with os.fdopen(
                    os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK), "rb"
                ) as file:
                    require(
                        file_stamp(os.fstat(file.fileno())) == stamps[relative],
                        "tracked file changed",
                    )
                    contents = file.read()
            require(blob_id(contents) == oid, "tracked bytes differ from the fixture")
            files.add(relative)

    stamps[Path(".")] = file_stamp(root.lstat())
    walk(Path("."))
    require(files == tree.keys(), "missing tracked file")
    require(
        all(
            stamp == file_stamp((root / path).lstat()) for path, stamp in stamps.items()
        ),
        "tree changed during proof",
    )
    return sorted(stamps.items())


def verify_pr_fixture(
    commit: str, source: Path | None = None, *, stacked: bool = False
) -> str:
    """Verify fixture/HEAD, returning an opaque local index/config change stamp."""
    require(re.fullmatch(r"[0-9a-f]{40}", commit) is not None, "invalid PR head")
    local_env = git("rev-parse", "--local-env-vars").decode().splitlines()
    require(
        all(name not in os.environ for name in [*local_env, "GIT_ATTR_SOURCE"]),
        "Git environment override",
    )
    require(
        git("rev-parse", "--show-prefix") == b"\n"
        and git("rev-parse", "--verify", "HEAD") == (commit + "\n").encode()
        and stat.S_ISDIR(Path(".git").lstat().st_mode)
        and git("rev-parse", "--absolute-git-dir").rstrip()
        == os.fsencode(Path.cwd() / ".git"),
        "not the expected standalone PR checkout",
    )
    require(
        (stacked or not os.path.lexists("swl.toml"))
        and not any(
            os.path.lexists(path)
            for path in (".git/info/attributes", ".git/info/grafts")
        )
        and not git("for-each-ref", "refs/replace"),
        "unsupported attributes, replacement refs or swl overlay",
    )
    config_keys = git("config", "--null", "--name-only", "--list").split(b"\0")
    require(
        not any(
            key.startswith(
                (b"filter.", b"diff.git-crypt.", b"include", b"core.sparsecheckout")
            )
            for key in config_keys
        ),
        "unsupported Git filters or configuration",
    )

    def stamp():
        # Detect changes without reading any auth settings in .git/config.
        fields = []
        for path in (".git/index", ".git/config"):
            info = Path(path).lstat()
            require(stat.S_ISREG(info.st_mode), "unsupported Git index or config")
            fields.extend(
                (info.st_ino, info.st_size, info.st_mtime_ns, info.st_ctime_ns)
            )
        return hashlib.sha256(repr(fields).encode()).hexdigest()

    before = stamp()
    tree = fixture_tree(commit, stacked=stacked)
    checkout = verify_tree(Path.cwd(), tree, checkout=True)
    if source is not None:
        require(
            source.parent == Path("/nix/store")
            and stat.S_ISDIR(source.lstat().st_mode),
            "not an acquired flake source",
        )
        verify_tree(source, tree, checkout=False)
    require(before == stamp(), "Git index or config changed during proof")
    # Local change detector only; cross-checkout identity is the acquired store path.
    return hashlib.sha256(repr((before, checkout)).encode()).hexdigest()
