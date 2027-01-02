"""Every computed atlas has its provenance entry, and every entry matches its atlas (#5385).

#5377 rebuilt ``esp_pump_hydraulics`` and passed its gate without an entry in
``atlases/historical-provenance.json``; main then failed
``test_inventory_covers_every_computed_manifest``. The pull-request gate runs
this file whenever an atlas or a file of its basis changes (``ATLAS_TESTS`` in
``scripts/ci/fast_gate.py``). It reads the working tree only, so it needs no
Git history and finishes in about a second. ``refresh --apply`` writes the
entry (``historical_provenance.regeneration_record``).
"""

from __future__ import annotations

import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.parametric import historical_provenance as history
from digitalmodel.parametric import refresh

ROOT = Path(__file__).resolve().parents[2]


def _index() -> dict:
    return history.load_index(ROOT)


def test_every_computed_atlas_has_an_entry_and_every_entry_an_atlas():
    assert history.inventory_gaps(ROOT) == {"missing": [], "unlisted": []}


def test_every_entry_matches_its_committed_artifacts():
    for record in _index()["atlases"]:
        history.verify_artifacts(record, ROOT)


def _made_up_repository(root: Path) -> str:
    manifest = root / "atlases" / "made_up" / "0123456789ab" / "manifest.yaml"
    manifest.parent.mkdir(parents=True)
    manifest.write_text(
        yaml.safe_dump(
            {
                "provenance": {
                    "workflow_id": "made-up",
                    "code_version": "0123abcd",
                    "content_fingerprint": "f" * 64,
                }
            }
        ),
        encoding="utf-8",
    )
    library = root / "atlases" / "made_up_library" / "0123456789ab" / "manifest.yaml"
    library.parent.mkdir(parents=True)
    library.write_text(
        yaml.safe_dump({"provenance": {"workflow_id": "licensed"}}), encoding="utf-8"
    )
    (root / history.INDEX).write_text(
        json.dumps({"atlases": []}, indent=2) + "\n", encoding="utf-8"
    )
    return manifest.relative_to(root).as_posix()


def test_a_made_up_atlas_without_its_entry_fails_and_passes_with_it(tmp_path):
    manifest = _made_up_repository(tmp_path)
    assert history.inventory_gaps(tmp_path) == {"missing": [manifest], "unlisted": []}

    history.write_record({"manifest": manifest, "workflow_id": "made-up"}, tmp_path)
    assert history.inventory_gaps(tmp_path) == {"missing": [], "unlisted": []}
    # Writing it again replaces the entry; it is never duplicated.
    history.write_record({"manifest": manifest, "workflow_id": "made-up"}, tmp_path)
    assert len(history.load_index(tmp_path)["atlases"]) == 1


def test_an_entry_whose_atlas_is_gone_is_reported(tmp_path):
    manifest = _made_up_repository(tmp_path)
    history.write_record({"manifest": manifest}, tmp_path)
    history.write_record(
        {"manifest": "atlases/removed/0123456789ab/manifest.yaml"}, tmp_path
    )
    assert history.inventory_gaps(tmp_path)["unlisted"] == [
        "atlases/removed/0123456789ab/manifest.yaml"
    ]


@pytest.fixture(scope="module")
def current_regenerations():
    """Pair each current atlas entry with the record rebuilt from this checkout."""
    committed = {row["manifest"]: row for row in _index()["atlases"]}
    entries = []
    for workflow in refresh.parametric_workflow_ids():
        status = refresh.refresh_status(workflow)
        manifest = (
            f"atlases/{status.get('basename')}/{status.get('atlas_id')}/manifest.yaml"
        )
        row = committed.get(manifest)
        if status["stale"] or row is None or "source_publication" not in row:
            continue
        record = history.regeneration_record(workflow, manifest, ROOT)
        entries.append((row, record))
    assert entries, "no current atlas has a regeneration entry to compare"
    return entries


def test_refresh_writes_the_entry_that_was_written_by_hand(current_regenerations):
    """For each current atlas with a regeneration entry, the generated entry equals
    the committed one. Only the digests of the registry, refresh.py and generate.py
    may differ: they are checked but do not enter the content fingerprint."""
    for row, record in current_regenerations:
        manifest = row["manifest"]
        assert set(record) == set(row), manifest
        assert {k: v for k, v in record.items() if k != "sources"} == {
            k: v for k, v in row.items() if k != "sources"
        }, manifest
        # Pre-split publications retained the whole registry. A new publication
        # also pins its own row, without depending on unrelated workflows.
        row_file = f"docs/registry/workflows/{row['workflow_id']}.yaml"
        assert set(record["sources"]) == set(row["sources"]) | {row_file}, manifest
        assert record["sources"][row_file] == history.sha256((ROOT / row_file).read_bytes())
        unhashed = {history.REGISTRY, row_file, history.REFRESH, history.WRAPPER}
        for name in set(row["sources"]) - unhashed:
            assert record["sources"][name] == row["sources"][name], (manifest, name)


def test_a_record_whose_sources_do_not_rebuild_its_fingerprint_is_refused(
    tmp_path, monkeypatch
):
    row = next(r for r in _index()["atlases"] if "source_publication" in r)
    original = history.source_record

    def tampered(workflow_id, read):
        record = original(workflow_id, read)
        record["basis"]["spec"]["response"] = "tampered"
        return record

    monkeypatch.setattr(history, "source_record", tampered)
    with pytest.raises(history.EvidenceError):
        history.regeneration_record(row["workflow_id"], row["manifest"], ROOT)


def test_apply_records_the_rebuilt_atlas(monkeypatch, tmp_path):
    """``refresh --apply`` writes the entry of each atlas it rebuilt and left current."""
    written = []
    monkeypatch.setattr(refresh, "REPO_ROOT", tmp_path)
    monkeypatch.setattr(refresh, "DEFAULT_ATLAS_ROOT", tmp_path / "atlases")
    (tmp_path / "atlases").mkdir()
    (tmp_path / history.INDEX).write_text('{"atlases": []}\n', encoding="utf-8")
    monkeypatch.setattr(refresh, "parametric_workflow_ids", lambda: ["w"])
    monkeypatch.setattr(refresh, "LIBRARY_EXPECTATIONS", {})
    states = iter([True, False])
    monkeypatch.setattr(
        refresh,
        "refresh_status",
        lambda wid: {
            "stale": next(states),
            "reason": "",
            "basename": "b",
            "atlas_id": "0123456789ab",
            "current": "c",
            "stored": "s",
        },
    )
    monkeypatch.setattr(refresh, "_rebuild_atlas", lambda wid: None)
    monkeypatch.setattr(
        history,
        "regeneration_record",
        lambda wid, manifest, root: {"manifest": manifest, "workflow_id": wid},
    )
    monkeypatch.setattr(
        history, "write_record", lambda record, root: written.append((record, root))
    )
    assert refresh.main(["--apply"]) == 0
    assert written == [
        (
            {"manifest": "atlases/b/0123456789ab/manifest.yaml", "workflow_id": "w"},
            tmp_path,
        )
    ]


def test_new_entries_match_the_merge_result():
    """An entry new to this change must match the checked-out tree (#5404).

    The pull-request gate checks out the merge of the branch into main. If main
    changed a recorded source before the merge, the entry matches no commit of
    main after a squash merge; this check fails in the gate instead.
    """
    base = history.base_index(ROOT)
    if base is None:
        pytest.skip("no base commit to compare the provenance index with")
    for record in history.unpublished_entries(_index(), base):
        try:
            history.verify_checkout(record, ROOT)
        except history.EvidenceError as error:
            pytest.fail(
                f"{record['manifest']}: {error}. Run `python -m digitalmodel.parametric.refresh "
                "--apply`: it rewrites this branch's entry after a docstring or comment edit "
                "and removes atlases this branch built that a later build superseded "
                "(never a folder on main)."
            )


@pytest.mark.parametrize(
    "source", [history.REGISTRY, history.REFRESH, "docs/registry/workflows/{workflow}.yaml"]
)
def test_an_entry_whose_recorded_source_differs_from_the_merge_result_is_refused(
    current_regenerations, source,
):
    # The registry and refresh code can change without changing a fingerprint.
    # Start from a verified checkout so that only the selected digest is stale.
    _, row = current_regenerations[0]
    assert history.verify_checkout(row, ROOT) == row["content_fingerprint"]
    stale = json.loads(json.dumps(row))
    name = source.format(workflow=row["workflow_id"])
    assert name in stale["sources"]
    stale["sources"][name] = "0" * 64
    base = {"atlases": [row]}
    assert history.unpublished_entries({"atlases": [stale]}, base) == [stale]
    with pytest.raises(history.EvidenceError, match=f"Source digest mismatch: {name}"):
        history.verify_checkout(stale, ROOT)
    # The same entry already on the base is not re-checked against the tree.
    assert history.unpublished_entries({"atlases": [row]}, base) == []


def test_the_committed_header_holds_no_rows():
    """Rows live in their atlas folders, so two pull requests never edit one list."""
    from scripts.maintenance import split_atlas_provenance as split

    assert split.main(["--check"]) == 0
    header = json.loads((ROOT / history.INDEX).read_text(encoding="utf-8"))
    assert header["atlases"] == []
    assert len(history.load_index(ROOT)["atlases"]) == len(list(ROOT.glob("atlases/*/*/provenance.json")))


def test_a_row_left_in_the_header_cannot_shadow_its_folder_record(tmp_path):
    manifest = _made_up_repository(tmp_path)
    history.write_record({"manifest": manifest, "workflow_id": "made-up"}, tmp_path)
    (tmp_path / history.INDEX).write_text(
        json.dumps({"atlases": [{"manifest": manifest, "workflow_id": "other"}]}), encoding="utf-8")
    with pytest.raises(history.EvidenceError, match="listed twice"):
        history.load_index(tmp_path)


def test_a_record_in_another_atlas_folder_is_refused(tmp_path):
    manifest = _made_up_repository(tmp_path)
    history.write_record({"manifest": manifest, "workflow_id": "made-up"}, tmp_path)
    stray = tmp_path / "atlases/made_up_library/0123456789ab/provenance.json"
    stray.write_text(history.record_text({"manifest": manifest}), encoding="utf-8")
    with pytest.raises(history.EvidenceError, match="names another atlas"):
        history.load_index(tmp_path)


def test_write_record_moves_a_header_row_and_keeps_the_citation_link(tmp_path):
    manifest = _made_up_repository(tmp_path)
    (tmp_path / history.INDEX).write_text(
        json.dumps({"atlases": [{"manifest": manifest, "workflow_id": "old"}]}), encoding="utf-8")
    path = tmp_path / history.record_path(manifest)
    history.write_record({"manifest": manifest, "workflow_id": "new"}, tmp_path)
    assert json.loads((tmp_path / history.INDEX).read_text())["atlases"] == []
    path.write_text(history.record_text({"manifest": manifest}, "c.json"), encoding="utf-8")
    history.write_record({"manifest": manifest, "workflow_id": "newer"}, tmp_path)
    assert json.loads(path.read_text())["citation_correction"] == "c.json"
    assert history.load_index(tmp_path)["citation_corrections"] == {manifest: "c.json"}
    history.remove_record(manifest, tmp_path)
    assert not path.exists()


def test_index_at_reads_either_layout_at_a_revision(tmp_path):
    """A base from before the split still gives the same rows (#5404 comparisons)."""
    import subprocess

    def git(*args):
        return subprocess.check_output(
            ["git", "-c", "user.name=t", "-c", "user.email=t@example.invalid",
             "-c", "commit.gpgsign=false", *args], cwd=tmp_path, text=True).strip()

    manifest = _made_up_repository(tmp_path)
    row = {"manifest": manifest, "workflow_id": "made-up"}
    (tmp_path / history.INDEX).write_text(json.dumps({"atlases": [row]}), encoding="utf-8")
    git("init", "-q", "-b", "main")
    git("add", ".")
    git("commit", "-qm", "single file")
    single = git("rev-parse", "HEAD")
    from scripts.maintenance import split_atlas_provenance as split

    split.split(tmp_path)
    git("add", ".")
    git("commit", "-qm", "per atlas")
    assert history.index_at(tmp_path, single)["atlases"] == [row]
    assert history.index_at(tmp_path, "HEAD")["atlases"] == [row]
    assert history.load_index(tmp_path)["atlases"] == [row]
