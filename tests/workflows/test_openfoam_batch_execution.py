from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.workflows.openfoam_batch_execution import (
    checkpoint_matches,
    execute_mpi_plan,
    file_sha256,
    make_checkpoint,
)


def test_checkpoint_v2_requires_identity_owner_case_and_completed() -> None:
    checkpoint = make_checkpoint(
        identity_sha256="a" * 64, owner_token="token", case="case-1",
        row={"name": "case-1", "status": "completed"},
    )
    assert checkpoint_matches(checkpoint, "a" * 64, "token", "case-1")
    assert not checkpoint_matches(checkpoint, "b" * 64, "token", "case-1")
    assert not checkpoint_matches(checkpoint, "a" * 64, "foreign", "case-1")
    assert not checkpoint_matches({**checkpoint, "schema": 1}, "a" * 64, "token", "case-1")
    failed = {**checkpoint, "row": {"name": "case-1", "status": "failed"}}
    assert not checkpoint_matches(failed, "a" * 64, "token", "case-1")
    assert checkpoint["run_identity"]["identity_sha256"] == "a" * 64


def test_checkpoint_contains_no_external_path(tmp_path: Path) -> None:
    checkpoint = make_checkpoint(
        identity_sha256="a" * 64, owner_token="token", case="case-1",
        row={"name": "case-1", "status": "completed", "case_dir": "<external-work>/case-1"},
    )
    assert str(tmp_path) not in str(checkpoint)


def test_mpi_launch_revalidates_bound_executable(tmp_path: Path) -> None:
    tool = tmp_path / "blockMesh"
    tool.write_bytes(b"approved")
    item = {"index": 0, "name": "case", "case": {}}

    def mutate(argv, cwd, log, timeout, expected_executable=None):
        tool.write_bytes(b"changed")
        path, digest = expected_executable
        if file_sha256(path) != digest:
            raise RuntimeError("selected executable changed")
        return 0

    with pytest.raises(RuntimeError, match="changed"):
        execute_mpi_plan(item, tmp_path, [["blockMesh"]], "solver", mutate, 10,
                         tool_bindings={"blockMesh": (tool, file_sha256(tool))})


def test_mpi_executes_verified_absolute_path(tmp_path: Path) -> None:
    tool = tmp_path / "blockMesh"
    tool.write_bytes(b"approved")
    item = {"index": 0, "name": "case", "case": {}}
    launched = []

    def capture(argv, cwd, log, timeout, expected_executable=None):
        launched.append(argv)
        return 0

    execute_mpi_plan(item, tmp_path, [["blockMesh"]], "solver", capture, 10,
                     tool_bindings={"blockMesh": (tool, file_sha256(tool))})
    assert launched == [[str(tool)]]


# --------------------------------------------------------------------------- #
#  fatal-marker propagation (issue 1576)                                      #
# --------------------------------------------------------------------------- #
# OpenFOAM utilities can exit 0 and still have written a fatal error to their
# log. The MPI path previously trusted the return code alone, so a solve that
# died at start-up was recorded as completed.
def _stage_row(tmp_path: Path, log_text: str) -> dict:
    item = {"index": 0, "name": "case", "case": {}}

    def runner(argv, cwd, log, timeout, expected_executable=None):
        Path(log).write_text(log_text)
        return 0

    return execute_mpi_plan(item, tmp_path, [["blockMesh"]], "solver", runner, 10)


def test_fatal_error_in_log_fails_the_stage_despite_zero_exit(tmp_path: Path) -> None:
    result = _stage_row(tmp_path, "start\n--> FOAM FATAL ERROR\nend\n")

    assert result["status"] == "failed"
    assert "blockMesh" in result["error"]


def test_fatal_io_error_in_log_fails_the_stage_despite_zero_exit(tmp_path: Path) -> None:
    result = _stage_row(tmp_path, "start\n--> FOAM FATAL IO ERROR\nend\n")

    assert result["status"] == "failed"
    assert "blockMesh" in result["error"]


def test_clean_log_with_zero_exit_completes(tmp_path: Path) -> None:
    assert _stage_row(tmp_path, "End\nFinalising parallel run\n")["status"] == "completed"


@pytest.mark.parametrize("mode", ["pool", "mpi"])
@pytest.mark.parametrize("build_fails", [False, True])
def test_checkpoint_failure_preserves_attempt(tmp_path, monkeypatch, mode, build_fails):
    """One attempt and one failed commit retain both independent outcomes (#2128)."""
    from digitalmodel.workflows import openfoam_batch_execution as batch

    item = {"index": 0, "name": "demo", "case": {}, "work_dir": tmp_path / "case",
            "settings": {"solver": "simpleFoam"}}
    events = []

    def build(case):
        events.append("build")
        case["work_dir"].mkdir()
        (case["work_dir"] / "trace").write_bytes(b"attempt")
        if build_fails:
            raise ValueError("mesh unavailable")
        return case["work_dir"]

    def fail_commit(source, target):
        events.append("commit")
        raise OSError("private storage path")

    monkeypatch.setattr(batch.os, "replace", fail_commit)
    result, = batch.run_cases([item], {}, mode=mode, workers=2, mock=True, builder=build)
    assert events == ["build", "commit"]
    assert result["status"] == "failed"
    assert result["name"] == "demo"
    assert "checkpoint" in result["error"]
    assert "OSError" in result["error"]
    assert "private storage path" not in result["error"]
    if build_fails:
        assert "mesh unavailable" in result["error"]
    else:
        assert result["solver"] == "simpleFoam"
        assert result["mock"] is True
        assert "completed" in result["error"]
        if mode == "mpi":
            assert result["mpi_plan"]
    assert (item["work_dir"] / "trace").read_bytes() == b"attempt"
    assert batch.load_checkpoint(item["work_dir"]) is None
    assert list(item["work_dir"].glob("_result.json.*.tmp"))
