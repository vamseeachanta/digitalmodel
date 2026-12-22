"""Post-ladder severe non-orthogonality gate (#2047).

Log wording is from OpenFOAM-11 ``polyMesh::checkFaceOrthogonality`` and the
OpenCFD v2312 log committed under ``docs/reports/issue-1173-kcs-paused-runs``.
The counts in the synthetic logs are arbitrary test values, not mesh evidence.
"""

from __future__ import annotations

import subprocess
from pathlib import Path

import pytest

from digitalmodel.solvers.openfoam.ladder_mesh_gate import (
    LadderMeshGateError,
    evaluate_ladder_gate,
    parse_non_orthogonality,
)
from digitalmodel.solvers.openfoam.runner import (
    OpenFOAMRunConfig,
    OpenFOAMRunner,
    OpenFOAMRunStatus,
)

REPO = Path(__file__).resolve().parents[3]
V2312_LOG = (
    REPO / "docs/reports/issue-1173-kcs-paused-runs/"
    "kcs_prod_yplus-mesh-logs/log.checkMesh"
)


def _log(max_deg="86.07", avg="7.5", severe=None, threshold="70", errors=None):
    lines = [
        "Checking geometry...",
        f"    Mesh non-orthogonality Max: {max_deg} average: {avg}",
    ]
    if severe is not None:
        lines.append(
            f"   *Number of severely non-orthogonal (> {threshold} degrees) "
            f"faces: {severe}."
        )
    if errors is not None:
        lines.append(f" ***Number of non-orthogonality errors: {errors}.")
    lines += ["    Non-orthogonality check OK.", "", "Mesh OK.", "End"]
    return "\n".join(lines) + "\n"


# --------------------------------------------------------------------------- #
#  Parser
# --------------------------------------------------------------------------- #

def test_parses_committed_v2312_log() -> None:
    record = parse_non_orthogonality(V2312_LOG.read_text())
    assert record.max_deg == pytest.approx(71.5671)
    assert record.average_deg == pytest.approx(6.20191)
    assert record.severe_faces == 26
    assert record.severe_threshold_deg == 70.0
    assert record.error_faces == 0


def test_missing_severe_line_means_zero_when_max_line_present() -> None:
    record = parse_non_orthogonality(_log(max_deg="62.1", avg="4.0"))
    assert record.severe_faces == 0
    assert record.severe_threshold_deg is None


def test_error_line_is_counted() -> None:
    record = parse_non_orthogonality(_log(max_deg="91.2", severe="40", errors="3"))
    assert record.severe_faces == 40
    assert record.error_faces == 3


@pytest.mark.parametrize(
    "text",
    [
        "",
        "Mesh OK.\nEnd\n",  # truncated: the orthogonality check never printed
        _log(max_deg="nan"),
        _log(max_deg="inf"),
        _log(severe="-4"),
        _log(severe="12.5"),
        _log() + _log(),  # two mesh checks in one log
    ],
)
def test_unreadable_logs_raise(text: str) -> None:
    with pytest.raises(LadderMeshGateError):
        parse_non_orthogonality(text)


# --------------------------------------------------------------------------- #
#  Verdict
# --------------------------------------------------------------------------- #

def test_count_at_limit_passes_and_above_fails() -> None:
    assert evaluate_ladder_gate(_log(severe="56"), 56).passed
    result = evaluate_ladder_gate(_log(severe="57"), 56)
    assert not result.passed
    assert "57 severely" in result.message and "limit 56" in result.message


def test_any_non_orthogonality_error_fails_under_a_generous_limit() -> None:
    assert not evaluate_ladder_gate(_log(severe="1", errors="1"), 1000).passed


@pytest.mark.parametrize("limit", [-1, True, 2.0, "10", None])
def test_invalid_limits_raise(limit) -> None:
    with pytest.raises(LadderMeshGateError):
        evaluate_ladder_gate(_log(severe="1"), limit)


# --------------------------------------------------------------------------- #
#  Runner integration (subprocess mocked; no OpenFOAM needed)
# --------------------------------------------------------------------------- #

def _make_case(tmp_path: Path) -> Path:
    case = tmp_path / "case"
    for sub in ("system", "constant", "0", "0.orig"):
        (case / sub).mkdir(parents=True)
    (case / "system" / "controlDict").write_text("application interFoam;\n")
    return case


def _patch(monkeypatch, ladder_log: str, calls: list[list[str]]) -> None:
    monkeypatch.setattr(
        "digitalmodel.solvers.openfoam.runner.shutil.which",
        lambda name, *, path: f"/usr/bin/{name}",
    )
    checks = {"n": 0}

    def fake_run(argv, **kwargs):
        calls.append(list(argv))
        out = "End\n"
        if argv[0] == "checkMesh":
            checks["n"] += 1
            out = ladder_log if checks["n"] == 1 else _log(max_deg="60", avg="3")
        return subprocess.CompletedProcess(argv, 0, stdout=out, stderr="")

    monkeypatch.setattr(
        "digitalmodel.solvers.openfoam.runner.subprocess.run", fake_run
    )


def _plan(**kwargs) -> list[str]:
    runner = OpenFOAMRunner(
        OpenFOAMRunConfig(dtchull_pipeline=True, solver="interFoam", **kwargs)
    )
    return [argv[0] for _s, argv in runner._stage_plan("interFoam", False)]


def test_plan_unchanged_without_a_limit() -> None:
    names = _plan()
    assert names.count("checkMesh") == 1
    assert names.index("checkMesh") > names.index("snappyHexMesh")


def test_plan_inserts_check_between_ladder_and_snappy() -> None:
    names = _plan(ladder_max_severe_faces=100)
    first = names.index("checkMesh")
    assert names.count("checkMesh") == 2
    last_refine = len(names) - 1 - names[::-1].index("refineMesh")
    assert last_refine < first < names.index("snappyHexMesh")


@pytest.mark.usefixtures("foam_install")
def test_gate_failure_stops_before_snappy(tmp_path: Path, monkeypatch) -> None:
    case = _make_case(tmp_path)
    calls: list[list[str]] = []
    _patch(monkeypatch, _log(severe="10023"), calls)
    cfg = OpenFOAMRunConfig(
        dtchull_pipeline=True, ladder_max_severe_faces=9078, to_vtk=False
    )
    result = OpenFOAMRunner(cfg).run(case)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "10023 severely" in result.error_message
    assert result.stages[-1].name == "checkMesh (ladder gate)"
    assert all(argv[0] != "snappyHexMesh" for argv in calls)
    assert (case / "log.checkMesh.ladder").is_file()


def test_gate_pass_keeps_ladder_log_and_continues(
    tmp_path: Path, monkeypatch, foam_install
) -> None:
    case = _make_case(tmp_path)
    calls: list[list[str]] = []
    _patch(monkeypatch, _log(severe="56", max_deg="76.0"), calls)
    cfg = OpenFOAMRunConfig(
        dtchull_pipeline=True, ladder_max_severe_faces=9078, to_vtk=False
    )
    result = OpenFOAMRunner(cfg).run(case)
    assert result.status is OpenFOAMRunStatus.COMPLETED
    assert result.metadata["openfoam_path"] == str(foam_install)
    assert "faces: 56." in (case / "log.checkMesh.ladder").read_text()
    assert "Max: 60" in (case / "log.checkMesh").read_text()


@pytest.mark.usefixtures("foam_install")
def test_unreadable_ladder_log_fails_closed(tmp_path: Path, monkeypatch) -> None:
    case = _make_case(tmp_path)
    _patch(monkeypatch, "Mesh OK.\nEnd\n", [])
    cfg = OpenFOAMRunConfig(
        dtchull_pipeline=True, ladder_max_severe_faces=9078, to_vtk=False
    )
    result = OpenFOAMRunner(cfg).run(case)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "ladder gate" in result.error_message


@pytest.mark.parametrize(
    "kwargs",
    [
        {"ladder_max_severe_faces": 10},  # no ladder without dtchull_pipeline
        {"dtchull_pipeline": True, "ladder_max_severe_faces": -1},
        {"dtchull_pipeline": True, "ladder_max_severe_faces": True},
    ],
)
def test_invalid_configuration_fails_before_running(tmp_path: Path, kwargs) -> None:
    case = _make_case(tmp_path)
    result = OpenFOAMRunner(OpenFOAMRunConfig(dry_run=True, **kwargs)).run(case)
    assert result.status is OpenFOAMRunStatus.FAILED
