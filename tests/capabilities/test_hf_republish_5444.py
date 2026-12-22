"""data/hf_publish matches main, and the upload stops when it does not (#5444, PRO-120)."""

import json
import os

import pytest

from scripts.hf import republish_capability_datasets as rp


def test_folder_matches_main(monkeypatch):
    # Replay the published build's inputs, including its recorded platform.
    # The byte comparison still includes every provenance field and digest.
    monkeypatch.setattr(rp.capability_bundle.platform, "system", lambda: "Linux")
    monkeypatch.setattr(rp.capability_bundle.platform, "machine", lambda: "x86_64")
    assert rp.check() == []


@pytest.mark.parametrize("repo_id", rp.DATASETS)
def test_card_records_commit_date_standard_and_edition(repo_id):
    folder = rp._folder(repo_id)
    record = json.loads((folder / rp.RECORD).read_text(encoding="utf-8"))
    card = (folder / "README.md").read_text(encoding="utf-8")
    assert len(record["commit"]) == 40 and record["commit"] in card
    assert record["date"] in card
    for standard in record["standards"]:
        assert f"| {standard['table']} | {standard['id']} | {standard['edition']} |" in card


def test_website_column_names_are_kept():
    # aceengineer-website config/capabilities.yaml highlight_columns.
    import pandas as pd

    atlas = pd.read_parquet(rp._folder(rp.ATLAS_REPO) / "mooring_fatigue/train.parquet")
    assert {"sn_curve", "stress_MPa", "n_cycles", "damage"} <= set(atlas.columns)
    row = json.loads(
        (rp._folder(rp.CORROSION_REPO) / "cathodic_protection/train.jsonl")
        .read_text(encoding="utf-8").splitlines()[0]
    )
    assert {"structure", "climate", "coating", "design_life_years",
            "anode_mass_kg", "anode_count"} <= set(row)


def test_main_values_in_the_folder():
    # 4-leg jacket, temperate, bare, 10 years: 65 anodes and 341.8 A (published 64, 312.4 A);
    # studless chain at 11 MPa, 1e4 cycles: damage 2.218e-4 (published class D 1.849e-6).
    import pandas as pd

    rows = [json.loads(line) for line in
            (rp._folder(rp.CORROSION_REPO) / "cathodic_protection/train.jsonl")
            .read_text(encoding="utf-8").splitlines()]
    first = next(r for r in rows if r["structure"] == "4-leg jacket" and r["climate"] == "temperate"
                 and r["coating"] == "bare" and r["design_life_years"] == 10)
    assert (first["anode_count"], first["current_final_a"]) == (65, 341.8)
    grid = pd.read_parquet(rp._folder(rp.ATLAS_REPO) / "mooring_fatigue/train.parquet")
    hit = grid[(grid.sn_curve == "DNVGL-OS-E301:studless_chain") & (grid.stress_MPa == 11.0)
               & (grid.n_cycles == 1e4)]
    assert hit.damage.iloc[0] == pytest.approx(2.218333e-4, rel=1e-6)


def test_check_reports_a_changed_or_extra_file(tmp_path, monkeypatch):
    import shutil

    copy = tmp_path / "hf_publish"
    shutil.copytree(rp.FOLDER, copy)
    monkeypatch.setattr(rp, "FOLDER", copy)
    target = rp._folder(rp.CORROSION_REPO) / "cathodic_protection/train.jsonl"
    target.write_bytes(target.read_bytes().replace(b'"anode_count": 65', b'"anode_count": 64', 1))
    (rp._folder(rp.ATLAS_REPO) / "stray.txt").write_text("x", encoding="utf-8")
    problems = rp.check()
    assert any("cathodic_protection/train.jsonl differs from main" in p for p in problems)
    assert any("stray.txt not expected" in p for p in problems)


def test_upload_stops_before_any_call_when_the_folder_differs(tmp_path, monkeypatch):
    import shutil

    copy = tmp_path / "hf_publish"
    shutil.copytree(rp.FOLDER, copy)
    monkeypatch.setattr(rp, "FOLDER", copy)
    (rp._folder(rp.ATLAS_REPO) / "README.md").write_text("edited", encoding="utf-8")

    class NoCalls:
        def __getattr__(self, name):
            raise AssertionError(f"Hub called: {name}")

    with pytest.raises(SystemExit, match="does not match main"):
        rp.upload(api=NoCalls())


def test_published_without_network_is_skipped():
    class Offline:
        def hf_hub_download(self, **kwargs):
            raise OSError("no network")

    status = rp.published(api=Offline())
    assert all(s.startswith("skipped") for s in status.values())


def test_published_reports_a_difference(tmp_path):
    class Stale:
        def hf_hub_download(self, filename, cache_dir, **kwargs):
            path = tmp_path / filename.replace("/", "_")
            path.write_bytes(b"old")
            return str(path)

    status = rp.published(api=Stale())
    assert all(s.startswith("differs") for s in status.values())


@pytest.mark.network
@pytest.mark.skipif(os.environ.get("CAPABILITY_NETWORK_CHECK") != "1",
                    reason="live Hub comparison runs in capability-datasets-published.yml")
def test_published_revision_matches_main():
    status = rp.published()
    assert not any(s.startswith("differs") for s in status.values()), status


@pytest.mark.parametrize("repo_id", rp.DATASETS)
def test_build_record_digests_are_the_folder_files(repo_id):
    # Codex review on #5449: the README digest must be that of the uploaded card.
    import hashlib

    folder = rp._folder(repo_id)
    record = json.loads((folder / rp.RECORD).read_text(encoding="utf-8"))
    for name, digest in record["files"].items():
        assert hashlib.sha256((folder / name).read_bytes()).hexdigest() == digest, name
    assert set(record["files"]) == {
        p.relative_to(folder).as_posix() for p in folder.rglob("*") if p.is_file()
    } - {rp.RECORD}


def test_stale_atlas_is_refused(monkeypatch):
    from digitalmodel.parametric import refresh

    real = refresh.refresh_status

    def stale(workflow_id, *args, **kwargs):
        status = real(workflow_id, *args, **kwargs)
        if status.get("basename") == "mooring_fatigue":
            status = {**status, "stale": True, "reason": "basis changed since build"}
        return status

    monkeypatch.setattr(refresh, "refresh_status", stale)
    with pytest.raises(ValueError, match="atlas basis is not current"):
        rp.expected_files(rp.ATLAS_REPO, "0" * 40, "2026-12-20")


def test_check_rejects_changed_build_platform(monkeypatch):
    monkeypatch.setattr(rp.capability_bundle.platform, "system", lambda: "DifferentOS")
    monkeypatch.setattr(rp.capability_bundle.platform, "machine", lambda: "different-machine")
    problems = rp.check()
    assert any("manifest.json differs from main" in problem for problem in problems)
    assert any("build_record.json differs from main" in problem for problem in problems)
