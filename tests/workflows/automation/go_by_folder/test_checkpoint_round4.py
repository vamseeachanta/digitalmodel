"""Checkpoint fixes from PR #5852 review, round 4."""

from dataclasses import dataclass

import pytest

from digitalmodel.workflows.automation.go_by_folder.checkpoint import (
    CheckpointManager,
)


@dataclass
class Policy:
    enabled: bool


def _files(manager):
    d = manager.checkpoint_dir
    return {p.name: p.read_bytes() for p in sorted(d.iterdir())}


def _saved_twice(tmp_path, cfg):
    m = CheckpointManager(tmp_path)
    m.initialize(tmp_path / "src", cfg)
    assert m.save(force=True)
    assert m.save(force=True)  # backup exists too
    return m


# Point 1: a dataclass nested in state is checked before asdict flattens it.
def test_nested_dataclass_is_refused_and_files_kept(tmp_path):
    m = _saved_twice(tmp_path, {"ok": 1})
    before = _files(m)

    m.state.config = {"policy": Policy(False)}
    assert m.save(force=True) is False
    assert _files(m) == before
    assert m.state.config["policy"] == Policy(False)  # caller's object intact


# Point 2: a surrogate pair is two Python characters but JSON reads one.
@pytest.mark.parametrize(
    "cfg",
    [
        {"\ud83d\ude00": 1, "\U0001f600": 2},  # keys collide after reading
        {"v": "\ud83d\ude00"},  # value shrinks from 2 characters to 1
        {"v": ["\udc80"]},  # lone surrogate
    ],
    ids=["pair-key", "pair-value", "lone"],
)
def test_surrogates_are_refused_and_files_kept(tmp_path, cfg):
    m = _saved_twice(tmp_path, {"ok": 1})
    before = _files(m)

    m.state.config = cfg
    assert m.save(force=True) is False
    assert _files(m) == before


def test_astral_character_still_round_trips(tmp_path):
    cfg = {"\U0001f600": "\U0001f600"}
    _saved_twice(tmp_path, cfg)
    assert CheckpointManager(tmp_path).load().config == cfg


# Point 3: a refused final save neither completes nor cleans up.
def _copy_phase_then_lossy(tmp_path, cfg):
    m = CheckpointManager(tmp_path)
    m.initialize(tmp_path / "src", cfg)
    m.update_phase_progress("copy", files=2)
    assert m.save(force=True)
    m.update_progress(pair=(1, 2))  # refused by the next save
    return m


@pytest.mark.parametrize(
    "cfg",
    [{"remove_checkpoint_on_success": False}, {}],
    ids=["retain", "default-cleanup"],
)
def test_mark_complete_refused_save_keeps_state_and_files(tmp_path, cfg):
    m = _copy_phase_then_lossy(tmp_path, cfg)
    progress_before = dict(m.state.progress)
    before = _files(m)

    assert m.mark_complete() is False
    assert m.state.current_phase == "copy"
    assert m.state.progress == progress_before
    assert _files(m) == before  # directory not removed, files unchanged
    assert CheckpointManager(tmp_path).load().current_phase == "copy"


@pytest.mark.parametrize(
    "cfg, dir_exists",
    [({"remove_checkpoint_on_success": False}, True), ({}, False)],
    ids=["retain", "default-cleanup"],
)
def test_mark_complete_success(tmp_path, cfg, dir_exists):
    m = CheckpointManager(tmp_path)
    m.initialize(tmp_path / "src", cfg)
    assert m.mark_complete() is True
    assert m.checkpoint_dir.exists() is dir_exists
    if dir_exists:
        assert CheckpointManager(tmp_path).load().current_phase == "completed"
