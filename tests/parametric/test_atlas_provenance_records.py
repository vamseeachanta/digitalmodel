"""Each atlas keeps its own provenance record; the index is built from them.

``atlases/historical-provenance.json`` was one shared file that every atlas pull
request edited, so two atlas pull requests conflicted on it. Each atlas now keeps
its record beside its manifest (``atlases/<family>/<hash>/provenance.json``) and
the index is built from those records. The build must reproduce the last
committed index byte for byte: the split changes no entry and no order.
"""

from __future__ import annotations

import json
import subprocess
from pathlib import Path

import pytest

from digitalmodel.parametric import historical_provenance as history

ROOT = Path(__file__).resolve().parents[2]


def _git(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(["git", "-C", str(ROOT), *args], capture_output=True)


def _last_committed_index() -> tuple[str, bytes, str | None]:
    """The committed index file: at the base, else just before the split.

    Returns the commit holding the file, its bytes and the commit whose records
    must rebuild it (None for the working tree).
    """
    base = history.base_revision(ROOT)
    if base is not None:
        shown = _git("show", f"{base}:{history.INDEX}")
        if shown.returncode == 0:
            return base, shown.stdout, None
    split = _git("log", "-1", "--format=%H", "--diff-filter=D", "HEAD", "--", history.INDEX)
    commit = split.stdout.decode().strip()
    if split.returncode or not commit:
        pytest.skip("No committed index in the available history")
    shown = _git("show", f"{commit}^:{history.INDEX}")
    if shown.returncode:
        pytest.skip("The commit before the split is not in the available history")
    return f"{commit}^", shown.stdout, commit


def test_the_rebuilt_index_equals_the_committed_file():
    holder, committed, split = _last_committed_index()
    if split is None:
        rebuilt = history.render_index(history.load_index(ROOT))
    else:
        rebuilt = history.render_index(history.index_at(ROOT, split))
    assert rebuilt.encode("utf-8") == committed, f"rebuild differs from {holder}"


def test_the_index_is_not_committed_and_every_entry_has_its_record():
    tracked = _git("ls-files", "--", history.INDEX).stdout.decode().strip()
    assert tracked == "", "the index is built from the per-atlas records"
    for row in history.load_index(ROOT)["atlases"]:
        record = ROOT / history.record_path(row["manifest"])
        assert json.loads(record.read_text(encoding="utf-8"))["entry"] == row


def _repository(root: Path) -> None:
    for folder in ("first", "second"):
        (root / "atlases" / "demo" / folder).mkdir(parents=True)
        (root / "atlases" / "demo" / folder / "manifest.yaml").write_text("provenance: {}\n")
    index = {"schema": history.INDEX_SCHEMA, "snapshot_semantics": history.SNAPSHOT_SEMANTICS,
             "citation_corrections": {"atlases/demo/second/manifest.yaml": "c.json"},
             "atlases": [{"manifest": "atlases/demo/second/manifest.yaml", "n": 1},
                         {"manifest": "atlases/demo/first/manifest.yaml", "n": 2}]}
    (root / history.INDEX).write_text(history.render_index(index), encoding="utf-8")


def test_a_write_changes_only_that_atlas_record_and_keeps_the_order(tmp_path):
    _repository(tmp_path)
    before = (tmp_path / history.INDEX).read_text(encoding="utf-8")
    history.write_record({"manifest": "atlases/demo/first/manifest.yaml", "n": 2}, tmp_path)
    # The unsplit file was split once; rewriting an entry keeps its place.
    assert (tmp_path / history.INDEX).read_text(encoding="utf-8") == before
    second = (tmp_path / "atlases/demo/second/provenance.json").read_bytes()
    history.write_record({"manifest": "atlases/demo/third/manifest.yaml", "n": 3}, tmp_path)
    assert (tmp_path / "atlases/demo/second/provenance.json").read_bytes() == second
    rows = history.load_index(tmp_path)["atlases"]
    assert [row["n"] for row in rows] == [1, 2, 3]
    history.remove_record("atlases/demo/third/manifest.yaml", tmp_path)
    assert not (tmp_path / "atlases/demo/third").exists()
    assert (tmp_path / history.INDEX).read_text(encoding="utf-8") == before


def test_a_revision_is_read_from_either_layout(tmp_path):
    def git(*args):
        return subprocess.run(["git", "-C", str(tmp_path), "-c", "user.name=t",
                               "-c", "user.email=t@example.invalid", *args],
                              check=True, capture_output=True, text=True).stdout.strip()

    _repository(tmp_path)
    git("init", "-q", "-b", "main")
    git("add", ".")
    git("commit", "-qm", "unsplit")
    unsplit = git("rev-parse", "HEAD")
    expected = history.load_index(tmp_path)
    history.write_record({"manifest": "atlases/demo/first/manifest.yaml", "n": 2}, tmp_path)
    git("rm", "-q", "--cached", history.INDEX)
    git("add", "atlases")
    git("commit", "-qm", "split")
    assert history.index_at(tmp_path, unsplit) == expected
    assert history.index_at(tmp_path, git("rev-parse", "HEAD")) == expected
    (tmp_path / "atlases/demo/first/provenance.json").write_text('{"entry": {}}\n')
    git("commit", "-qam", "broken record")
    with pytest.raises(history.EvidenceError, match="Invalid provenance record"):
        history.index_at(tmp_path, git("rev-parse", "HEAD"))


def _one_atlas(root: Path) -> None:
    (root / "atlases" / "demo" / "a").mkdir(parents=True)
    index = {"schema": history.INDEX_SCHEMA, "snapshot_semantics": history.SNAPSHOT_SEMANTICS,
             "atlases": [{"manifest": "atlases/demo/a/manifest.yaml"}]}
    (root / history.INDEX).write_text(history.render_index(index), encoding="utf-8")


def _remove_the_last_record_then_write_another(root: Path) -> None:
    history.remove_record("atlases/demo/a/manifest.yaml", root)
    assert not list((root / "atlases").glob("*/*/provenance.json"))
    assert history.load_index(root)["atlases"] == []
    assert json.loads((root / history.INDEX).read_text(encoding="utf-8"))["atlases"] == []
    history.write_record({"manifest": "atlases/demo/b/manifest.yaml"}, root)
    assert [row["manifest"] for row in history.load_index(root)["atlases"]] == [
        "atlases/demo/b/manifest.yaml"]
    assert not (root / "atlases/demo/a/provenance.json").exists()


def test_removing_the_last_record_leaves_an_empty_index_that_stays_empty(tmp_path):
    _one_atlas(tmp_path)
    _remove_the_last_record_then_write_another(tmp_path)


def test_a_checkout_splits_only_a_tracked_index_never_the_built_copy(tmp_path):
    def git(*args):
        subprocess.run(["git", "-C", str(tmp_path), "-c", "user.name=t",
                        "-c", "user.email=t@example.invalid", *args],
                       check=True, capture_output=True, text=True)

    _one_atlas(tmp_path)
    git("init", "-q", "-b", "main")
    git("add", ".")
    git("commit", "-qm", "unsplit")
    _remove_the_last_record_then_write_another(tmp_path)
    # The built copy is untracked once the split is committed; a stale one
    # left beside zero records must not be split back into records.
    git("rm", "-q", "--cached", history.INDEX)
    history.remove_record("atlases/demo/b/manifest.yaml", tmp_path)
    stale = {"schema": history.INDEX_SCHEMA, "snapshot_semantics": history.SNAPSHOT_SEMANTICS,
             "atlases": [{"manifest": "atlases/demo/a/manifest.yaml"}]}
    (tmp_path / history.INDEX).write_text(history.render_index(stale), encoding="utf-8")
    history.write_record({"manifest": "atlases/demo/c/manifest.yaml"}, tmp_path)
    assert not (tmp_path / "atlases/demo/a/provenance.json").exists()
    assert [row["manifest"] for row in history.load_index(tmp_path)["atlases"]] == [
        "atlases/demo/c/manifest.yaml"]
