"""A stage succeeds only on a log holding OpenFOAM's 'End' line (#7149, C4).

Exit code 0 and no error marker used to be enough. A log in a layout the
runner was never checked against (empty, truncated, or not an OpenFOAM log)
then counted as a completed stage.
"""

from __future__ import annotations

import subprocess
from pathlib import Path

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
