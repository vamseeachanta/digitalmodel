import os
import shlex
import stat
from pathlib import Path

import yaml

from tests.example_snapshot import example_snapshot

ROOT = Path(__file__).resolve().parents[1]


def test_file_is_owned_and_in_ci_command():
    """The workflows shard owns this file and its executed command collects it."""
    from scripts.ci.detect_touched_domains import (
        parse_domains, path_matches_root, touched_domains,
    )

    path = Path(__file__).relative_to(ROOT).as_posix()
    domains = parse_domains(ROOT / "tests/DOMAINS.md")
    assert [d.name for d in touched_domains([path], domains)] == ["workflows"]
    helper = "tests/example_snapshot.py"
    assert [d.name for d in touched_domains([helper], domains)] == ["workflows"]
    gate = yaml.safe_load(
        (ROOT / ".claude/quality-gates.yaml").read_text(encoding="utf-8")
    )["gates"]["tests-workflows"]
    assert gate["enabled"] is True
    assert any(path_matches_root(path, root) for root in gate["test_roots"])
    assert any(path_matches_root(path, token) for token in shlex.split(gate["command"])
               if token.startswith("tests/"))


def test_new_empty_directory_changes_snapshot(tmp_path):
    (tmp_path / "input.yml").write_bytes(b"abc")
    before = example_snapshot(tmp_path)

    empty = tmp_path / "empty"
    empty.mkdir()
    after = example_snapshot(tmp_path)

    assert after != before
    directory_type, _, mtime_ns = after[empty.relative_to(tmp_path)]
    assert directory_type == stat.S_IFDIR
    assert mtime_ns == empty.stat().st_mtime_ns


def test_same_size_rewrite_changes_snapshot(tmp_path):
    path = tmp_path / "input.yml"
    path.write_bytes(b"abc")
    before = example_snapshot(tmp_path)
    original = path.stat()

    assert before[path.relative_to(tmp_path)] == (stat.S_IFREG, 3, original.st_mtime_ns)

    path.write_bytes(b"xyz")
    # Set a distinct mtime even on filesystems with coarse timestamp resolution.
    os.utime(path, ns=(original.st_atime_ns, original.st_mtime_ns + 2_000_000_000))

    after = example_snapshot(tmp_path)
    assert after[path.relative_to(tmp_path)] == (stat.S_IFREG, 3, path.stat().st_mtime_ns)
    assert after != before


def test_unchanged_folder_has_equal_snapshots(tmp_path):
    nested = tmp_path / "nested"
    nested.mkdir()
    (nested / "input.yml").write_bytes(b"abc")
    before = example_snapshot(tmp_path)

    assert example_snapshot(tmp_path) == before
