"""JSON checkpoints refuse values they would change (PR #5852 review, round 3)."""

import pathlib

import pytest

from digitalmodel.workflows.automation.go_by_folder.checkpoint import (
    CheckpointManager,
)


def _files(manager):
    d = manager.checkpoint_dir
    return {p.name: p.read_bytes() for p in sorted(d.iterdir())}


def test_supported_values_round_trip_through_primary_and_backup(tmp_path):
    cfg = {
        "literal": "set()",
        "n": 3,
        "x": 2.5,
        "flag": False,
        "none": None,
        "items": [1, "a", [True], {"k": None}],
    }
    m = CheckpointManager(tmp_path)
    m.initialize(tmp_path / "src", cfg)
    assert m.save(force=True)
    primary = CheckpointManager(tmp_path).load().config
    assert m.save(force=True)
    (m.checkpoint_dir / "checkpoint.json").write_text("{}")  # bad checksum
    backup = CheckpointManager(tmp_path).load().config
    assert primary == backup == cfg


@pytest.mark.parametrize(
    "value",
    [set(), (1, 2), frozenset({1}), pathlib.PurePosixPath("/a"), b"x", object()],
    ids=["set", "tuple", "frozenset", "path", "bytes", "object"],
)
def test_save_refuses_values_json_would_change(tmp_path, value):
    m = CheckpointManager(tmp_path)
    m.initialize(tmp_path / "src", {"ok": 1})
    assert m.save(force=True)
    assert m.save(force=True)  # backup exists too
    before = _files(m)

    m.state.config = {"nested": [{"v": value}]}
    assert m.save(force=True) is False
    assert _files(m) == before  # primary, backup and checksum untouched


def test_reviewer_example_no_longer_saves_lossy_config(tmp_path):
    m = CheckpointManager(tmp_path)
    cfg = {"exclude": set(), "pair": (1, 2), "literal": "set()"}
    m.initialize(tmp_path / "src", cfg)
    assert m.save(force=True) is False
    assert CheckpointManager(tmp_path).load() is None  # nothing lossy written


def _two_phases(tmp_path):
    m = CheckpointManager(tmp_path)
    m.initialize(tmp_path / "src", {})
    m.update_phase_progress("scan", files=1)
    m.update_phase_progress("copy", files=2)
    assert m.save(force=True)
    return m


@pytest.mark.parametrize("to_phase", ["scan", None])
def test_rollback_reports_failure_when_save_is_refused(tmp_path, to_phase):
    m = _two_phases(tmp_path)
    m.update_progress(counts={7: "files"})  # refused by save
    progress_before = {k: dict(v) for k, v in m.state.phase_progress.items()}

    assert m.rollback(to_phase) is False
    assert m.state.current_phase == "copy"
    assert m.state.phase_progress == progress_before
    assert CheckpointManager(tmp_path).load().current_phase == "copy"


@pytest.mark.parametrize("to_phase", ["scan", None])
def test_rollback_success_is_persisted(tmp_path, to_phase):
    m = _two_phases(tmp_path)
    assert m.rollback(to_phase) is True
    loaded = CheckpointManager(tmp_path).load()
    assert loaded.current_phase == "scan"
    assert list(loaded.phase_progress) == ["scan"]
