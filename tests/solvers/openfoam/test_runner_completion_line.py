"""A stage succeeds only on a log holding OpenFOAM's 'End' line (#7149, C4).

Exit code 0 and no error marker used to be enough. A log in a layout the
runner was never checked against (empty, truncated, or not an OpenFOAM log)
then counted as a completed stage.
"""

from __future__ import annotations

import subprocess
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.runner import (
    COMPLETION_LINE,
    OpenFOAMRunner,
    OpenFOAMRunStatus,
)

_REPO = Path(__file__).resolve().parents[3]
_OBSERVED = _REPO / "docs" / "reports" / "issue-1959-solver-start"


def _detect(output, name="blockMesh", *, check_divergence=False):
    return OpenFOAMRunner._detect_error(
        name, 0, output, check_divergence=check_divergence
    )


@pytest.mark.parametrize(
    "log", ["log.blockMesh", "log.setFields", "log.interFoam.fixed"]
)
def test_observed_v2312_logs_complete(log):
    text = (_OBSERVED / log).read_text()
    name = log.split(".")[1]
    assert _detect(text, name, check_divergence=name == "interFoam") is None


@pytest.mark.parametrize(
    "log", ["log.blockMesh", "log.setFields", "log.interFoam.fixed"]
)
def test_observed_log_without_end_line_is_refused(log):
    lines = (_OBSERVED / log).read_text().splitlines(keepends=True)
    truncated = "".join(x for x in lines if x.strip() != COMPLETION_LINE)
    message = _detect(truncated, log.split(".")[1])
    assert message is not None and "completion line" in message


@pytest.mark.parametrize(
    "output",
    [
        None,
        "",
        "\n\n",
        "Time = 0.1\nExecutionTime = 0.84 s\n",
        "end\n",
        "END\n",
        "Ending\n",
        "End of run\n",
        "The End\n",
        "Endtime = 1\n",
    ],
)
def test_unfamiliar_layout_is_not_a_success(output):
    message = _detect(output)
    assert message is not None and "completion line" in message


@pytest.mark.parametrize(
    "output",
    [
        "End\n",
        "End",  # last line without newline
        "End\r\n",  # Windows line ending
        "End\n\nFinalising parallel run\n",  # mpirun master after End
        "End\n--> FOAM Warning : late stderr\n",  # stderr appended after stdout
    ],
)
def test_end_on_its_own_line_completes(output):
    assert _detect(output) is None


def test_exit_code_and_markers_still_win_over_missing_end():
    assert "exit code 3" in OpenFOAMRunner._detect_error(
        "blockMesh", 3, "", check_divergence=False
    )
    assert "FOAM FATAL ERROR" in _detect("--> FOAM FATAL ERROR\n")
    assert "bounding" in _detect(
        "bounding k, min: -1\n", "interFoam", check_divergence=True
    )
    # a marker is reported even when the End line is present
    assert "FOAM FATAL ERROR" in _detect("--> FOAM FATAL ERROR\nEnd\n")


@pytest.mark.usefixtures("foam_install")
def test_runner_fails_a_stage_whose_log_lacks_end(tmp_path: Path, monkeypatch):
    case = tmp_path / "case"
    for sub in ("system", "constant", "0"):
        (case / sub).mkdir(parents=True)
    (case / "system" / "controlDict").write_text("application simpleFoam;\n")
    monkeypatch.setattr(
        "digitalmodel.solvers.openfoam.runner.shutil.which",
        lambda name, **kwargs: f"/usr/bin/{name}",
    )

    def fake_run(argv, **kwargs):
        return subprocess.CompletedProcess(argv, 0, stdout="Time = 1\n", stderr="")

    monkeypatch.setattr(
        "digitalmodel.solvers.openfoam.runner.subprocess.run", fake_run
    )
    result = OpenFOAMRunner().run(case)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "completion line" in result.stages[0].error_message


# OpenCFD foamToVTK.C ends with Info<< "\nEnd: " << elapsedCpuTime << " s, "
# << memInfo.peak() << " kB (peak)\n" (v2412 lines 879-883, v2512 899-903).
_FOAM_TO_VTK_TAIL = "Wrote in 0.12 s, 50312 kB\n\nEnd: 0.25 s, 52400 kB (peak)\n\n"


@pytest.mark.parametrize(
    "output",
    [
        _FOAM_TO_VTK_TAIL,
        "End: 0.25 s, 52400 kB (peak)",
        "End: 1 s, 0 kB (peak)\r\n",
        "End: 1.5e-05 s, 7 kB (peak)\n",
        "End\n",  # the plain line still counts
    ],
)
def test_foam_to_vtk_documented_end_line_completes(output):
    assert _detect(output, "foamToVTK") is None


@pytest.mark.parametrize(
    "output",
    [
        "End: soon\n",
        "End: 0.25 s\n",
        "End: 0.25 s, 52400 kB\n",
        "End: nan s, 52400 kB (peak)\n",
        "end: 0.25 s, 52400 kB (peak)\n",
        "Wrote in 0.12 s, 50312 kB\n",
    ],
)
def test_foam_to_vtk_malformed_end_line_is_refused(output):
    message = _detect(output, "foamToVTK")
    assert message is not None and "completion line" in message


def test_foam_to_vtk_end_line_is_not_accepted_for_other_stages():
    message = _detect("End: 0.25 s, 52400 kB (peak)\n", "blockMesh")
    assert message is not None and "completion line" in message


def test_foam_to_vtk_markers_still_win():
    assert "FOAM FATAL ERROR" in _detect(
        "--> FOAM FATAL ERROR\n" + _FOAM_TO_VTK_TAIL, "foamToVTK"
    )


@pytest.mark.parametrize(
    "code",
    [None, float("nan"), float("inf"), True, False, 0.5, 0j, "0",
     np.timedelta64(0, "s"), np.datetime64(0, "s"), np.bool_(False)],
)
def test_invalid_return_code_fails_closed(code):
    message = OpenFOAMRunner._detect_error("blockMesh", code, "End\n")
    assert message is not None and "return code" in message


@pytest.mark.parametrize("code", [0, np.int32(0), np.int64(0), 0.0])
def test_zero_return_code_of_any_integer_type_completes(code):
    assert OpenFOAMRunner._detect_error("blockMesh", code, "End\n") is None


@pytest.mark.parametrize("code", [np.int32(1), -1, 255])
def test_nonzero_return_code_of_any_integer_type_fails(code):
    assert "non-zero exit code" in OpenFOAMRunner._detect_error(
        "blockMesh", code, "End\n"
    )


@pytest.mark.parametrize("output", [b"End\n", True, 0])
def test_non_text_log_fails_closed(output):
    message = OpenFOAMRunner._detect_error("blockMesh", 0, output)
    assert message is not None


@pytest.mark.usefixtures("foam_install")
def test_runner_completes_with_native_foam_to_vtk_output(
    tmp_path: Path, monkeypatch
):
    case = tmp_path / "case"
    for sub in ("system", "constant", "0"):
        (case / sub).mkdir(parents=True)
    (case / "system" / "controlDict").write_text("application simpleFoam;\n")
    monkeypatch.setattr(
        "digitalmodel.solvers.openfoam.runner.shutil.which",
        lambda name, **kwargs: f"/usr/bin/{name}",
    )

    def fake_run(argv, **kwargs):
        out = _FOAM_TO_VTK_TAIL if argv[0] == "foamToVTK" else "Time = 1\nEnd\n"
        return subprocess.CompletedProcess(argv, 0, stdout=out, stderr="")

    monkeypatch.setattr(
        "digitalmodel.solvers.openfoam.runner.subprocess.run", fake_run
    )
    result = OpenFOAMRunner().run(case)
    assert [s.name for s in result.stages][-1] == "foamToVTK"
    assert result.status is OpenFOAMRunStatus.COMPLETED, [
        s.error_message for s in result.stages
    ]
