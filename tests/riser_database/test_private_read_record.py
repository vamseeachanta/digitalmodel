"""#6726: in-context runs record a digest of every private reference file read.

The recorder lives in this directory's ``conftest.py``. These tests use a
temporary root in place of the private checkout, so they run standalone.
"""
from __future__ import annotations

import hashlib
import json
import subprocess

import pytest


@pytest.fixture
def fake_private_root(tmp_path, private_read_record):
    root = tmp_path / "private"
    (root / "wikis").mkdir(parents=True)
    private_read_record.roots.append(root.resolve())
    before = dict(private_read_record.reads)
    yield root
    private_read_record.roots.remove(root.resolve())
    private_read_record.reads.clear()
    private_read_record.reads.update(before)


def test_read_under_private_root_records_sha256(fake_private_root, private_read_record):
    page = fake_private_root / "wikis" / "registry.md"
    page.write_bytes(b"RSU-0001\n")  # no newline translation on Windows
    assert str(page.resolve()) not in private_read_record.reads  # writes are not reads
    assert page.read_text(encoding="utf-8") == "RSU-0001\n"
    expected = hashlib.sha256(b"RSU-0001\n").hexdigest()
    assert private_read_record.reads[str(page.resolve())] == expected


def test_read_outside_private_roots_not_recorded(tmp_path, private_read_record):
    other = tmp_path / "public.txt"
    other.write_text("x", encoding="utf-8")
    other.read_text(encoding="utf-8")
    assert str(other.resolve()) not in private_read_record.reads


def test_record_lists_relative_paths_revision_and_combined_digest(
    fake_private_root, private_read_record
):
    subprocess.run(["git", "init", "-q", str(fake_private_root)], check=True)
    page = fake_private_root / "wikis" / "a.md"
    page.write_bytes(b"alpha")
    page.read_bytes()
    entry = next(
        r for r in private_read_record.as_dict()["roots"]
        if r["root"] == str(fake_private_root.resolve())
    )
    assert entry["files"] == [
        {"path": "wikis/a.md", "sha256": hashlib.sha256(b"alpha").hexdigest()}
    ]
    assert entry["revision"] is None  # a repository with no commit has no revision
    assert entry["uncommitted"] == ["wikis/a.md"]
    record = private_read_record.as_dict()
    assert len(record["combined_sha256"]) == 64


def test_record_is_written_as_json(fake_private_root, private_read_record, tmp_path):
    page = fake_private_root / "wikis" / "b.md"
    page.write_bytes(b"beta")
    page.read_bytes()
    out = tmp_path / "out" / "record.json"
    private_read_record.write(out)
    data = json.loads(out.read_text(encoding="utf-8"))
    paths = [f["path"] for r in data["roots"] for f in r["files"]]
    assert "wikis/b.md" in paths
    assert data["file_count"] == len(private_read_record.reads)


def test_deny_list_name_in_temp_dir_not_recorded(tmp_path, private_read_record):
    deny = tmp_path / ".legal-deny-list.yaml"
    deny.write_text("names: []\n", encoding="utf-8")
    deny.read_text(encoding="utf-8")
    assert str(deny.resolve()) not in private_read_record.reads


def _conftest(record):
    import sys

    return sys.modules[type(record).__module__]


def _git(cwd, *args):
    subprocess.run(
        ["git", "-c", "user.name=t", "-c", "user.email=t@example.invalid",
         "-c", "core.autocrlf=false", "-c", "commit.gpgsign=false", *args],
        cwd=cwd, check=True, capture_output=True,
    )


@pytest.fixture
def committed_root(tmp_path, private_read_record):
    """A content root at ``knowledge/`` of a repository with one commit."""
    repo = tmp_path / "hub"
    root = repo / "knowledge"
    (root / "wikis").mkdir(parents=True)
    _git(repo, "init", "-q")
    (repo / ".gitignore").write_bytes(b"*.secret.md\n")
    for name in ["clean.md", "edited.md", "has space.md", "caf\u00e9.md", "[x].md"]:
        (root / "wikis" / name).write_bytes(b"v1\n")
    _git(repo, "add", "-A")
    _git(repo, "commit", "-q", "-m", "v1")
    for name in ["edited.md", "has space.md", "caf\u00e9.md", "[x].md"]:
        (root / "wikis" / name).write_bytes(b"v2\n")
    (root / "wikis" / "local.secret.md").write_bytes(b"ignored\n")
    (root / "wikis" / "new.md").write_bytes(b"untracked\n")
    private_read_record.roots.append(root.resolve())
    before = dict(private_read_record.reads)
    yield root
    private_read_record.roots.remove(root.resolve())
    private_read_record.reads.clear()
    private_read_record.reads.update(before)


def _entry(record, root):
    return next(r for r in record.as_dict()["roots"] if r["root"] == str(root.resolve()))


def test_uncommitted_lists_every_file_the_revision_does_not_hold(
    committed_root, private_read_record
):
    names = ["clean.md", "edited.md", "has space.md", "caf\u00e9.md", "[x].md",
             "local.secret.md", "new.md"]
    for name in names:
        (committed_root / "wikis" / name).read_bytes()
    entry = _entry(private_read_record, committed_root)
    assert entry["revision"] is not None and len(entry["revision"]) == 40
    assert sorted(entry["uncommitted"]) == sorted(
        f"wikis/{n}" for n in names if n != "clean.md"
    )


def test_uncommitted_is_empty_for_a_clean_file(committed_root, private_read_record):
    (committed_root / "wikis" / "clean.md").read_bytes()
    assert _entry(private_read_record, committed_root)["uncommitted"] == []


def test_uncommitted_is_unknown_when_git_fails_after_rev_parse(
    committed_root, private_read_record, monkeypatch
):
    (committed_root / "wikis" / "edited.md").read_bytes()
    module = _conftest(private_read_record)
    real = module._git

    def failing(root, *args):
        return None if args[0] in {"status", "ls-tree", "hash-object"} else real(root, *args)

    monkeypatch.setattr(module, "_git", failing)
    entry = _entry(private_read_record, committed_root)
    assert entry["revision"] is not None  # rev-parse still worked
    assert entry["uncommitted"] is None


def test_uncommitted_is_unknown_outside_a_repository(
    fake_private_root, private_read_record, monkeypatch
):
    page = fake_private_root / "wikis" / "c.md"
    page.write_bytes(b"gamma")
    page.read_bytes()
    monkeypatch.setenv("GIT_CEILING_DIRECTORIES", str(fake_private_root.parent))
    entry = _entry(private_read_record, fake_private_root)
    assert entry["revision"] is None
    assert entry["uncommitted"] is None
