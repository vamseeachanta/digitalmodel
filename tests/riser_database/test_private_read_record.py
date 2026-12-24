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
    page.write_text("RSU-0001\n", encoding="utf-8")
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
