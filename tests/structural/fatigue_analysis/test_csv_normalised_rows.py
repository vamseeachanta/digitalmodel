"""Issue #4265 item 2: the workflow S-N CSV holds log10 intercepts and slopes.

The legacy archive stores the second-branch intercept as a linear value under
the ``Log a2~`` heading and the second slope as ``10**m2`` (``m2 = 100000``).
The workflow copy is a calculation input, so its fields must mean what their
headings say, and a multi-slope row without the legacy checkpoint is accepted
only when both branches meet at the tabulated knee.

Comparators are hand calculations from the row's own constants
(``N = A / S**m``, S in MPa, N in cycles) and knee continuity in log10 N.
"""

import csv
from math import log10
from pathlib import Path

import pytest

from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import (
    FatigueAnalysis,
)

ROOT = Path(__file__).resolve().parents[3]
WORKFLOW_CSV = ROOT / "examples/workflows/fatigue-analysis/fatigue_curves.csv"
LABEL = "DnV 2005 C2 Seawater CP"
# Half a unit in the third decimal of each tabulated log intercept, twice.
KNEE_TOLERANCE_LOG10_N = 0.001


def workflow_row():
    with WORKFLOW_CSV.open(newline="", encoding="utf-8") as stream:
        rows = [row for row in csv.DictReader(stream) if row["Curve Label"] == LABEL]
    assert len(rows) == 1
    return rows[0]


def normalised_row(**changes):
    """The C2 row in log10 form, from its own archived constants."""
    row = {
        "Curve Label": "synthetic two-slope row",
        "# of Slopes": 2,
        "a1": 7.96159e11,
        "Log a1~": 11.901,
        "m1": 3,
        "Transfer Cycles 1": 1_000_000,
        "Transfer Stress 1 (Mpa)": 92.68298234,
        "Log a2~": 15.835,
        "m2": 5,
    }
    row.update(changes)
    return row


def test_workflow_fields_match_their_headings():
    row = workflow_row()
    # Slope 5 is the archive's encoded 100000 = 10**5; the log intercept is
    # log10 of its linear 6.83912E+15, also recorded at the 1 MPa checkpoint.
    assert float(row["m2"]) == 5
    assert float(row["Log a2~"]) == pytest.approx(log10(6.83912e15), abs=5e-4)
    assert float(row["Log a1~"]) == pytest.approx(log10(float(row["a1"])), abs=5e-4)


def test_workflow_branches_meet_at_tabulated_knee():
    row = workflow_row()
    log_n_knee = log10(float(row["Transfer Cycles 1"]))
    log_s_knee = log10(float(row["Transfer Stress 1 (Mpa)"]))
    first = float(row["Log a1~"]) - float(row["m1"]) * log_s_knee
    second = float(row["Log a2~"]) - float(row["m2"]) * log_s_knee
    assert abs(first - log_n_knee) <= KNEE_TOLERANCE_LOG10_N
    assert abs(second - log_n_knee) <= KNEE_TOLERANCE_LOG10_N


@pytest.mark.parametrize(
    ("stress_mpa", "branch"), [(120.0, 1), (92.7, 1), (80.0, 2), (45.0, 2)]
)
def test_normalised_row_hand_lives(stress_mpa, branch):
    row = normalised_row()
    a, m = (row["a1"], 3) if branch == 1 else (10 ** row["Log a2~"], 5)
    life = FatigueAnalysis().get_cycles_to_failure(row, stress_mpa)
    assert life == pytest.approx(a / stress_mpa**m, rel=1e-12)


@pytest.mark.parametrize("stress_mpa", [120.0, 80.0, 45.0])
def test_workflow_file_lives_are_hand_lives(stress_mpa):
    solver = FatigueAnalysis()
    cfg = solver.get_default_sn_cfg()
    cfg["fatigue_data"]["io"] = str(WORKFLOW_CSV)
    cfg["inputs"]["fatigue_curve"] = LABEL
    curve = solver.get_fatigue_curve(cfg)
    row = workflow_row()
    a1, a2 = float(row["a1"]), 10 ** float(row["Log a2~"])
    knee = (a1 / a2) ** (1 / (3 - 5))
    expected = a1 / stress_mpa**3 if stress_mpa >= knee else a2 / stress_mpa**5
    assert solver.get_cycles_to_failure(curve, stress_mpa) == pytest.approx(expected, rel=1e-12)


def test_sentinel_second_slope_is_rejected():
    # m2 = 100000 left in a row whose intercepts are already log10 values.
    with pytest.raises(ValueError, match="knee"):
        FatigueAnalysis().get_cycles_to_failure(normalised_row(m2=100000), 50.0)


@pytest.mark.parametrize("m2", [0, -5, float("nan")])
def test_non_positive_second_slope_is_rejected(m2):
    with pytest.raises(ValueError):
        FatigueAnalysis().get_cycles_to_failure(normalised_row(m2=m2), 50.0)


def test_discontinuous_knee_is_rejected():
    # 0.002 in log10 N exceeds the 0.001 tolerance at the knee.
    with pytest.raises(ValueError, match="knee"):
        FatigueAnalysis().get_cycles_to_failure(normalised_row(**{"Log a2~": 15.837}), 50.0)


def test_linear_intercept_under_log_heading_is_rejected():
    # The archive's linear 6.83912E+15 under "Log a2~" without its checkpoint.
    with pytest.raises(ValueError):
        FatigueAnalysis().get_cycles_to_failure(
            normalised_row(**{"Log a2~": 6.83912e15}), 50.0
        )


def test_log_a1_disagreeing_with_a1_is_rejected():
    with pytest.raises(ValueError, match="Log a1"):
        FatigueAnalysis().get_cycles_to_failure(normalised_row(**{"Log a1~": 12.301}), 120.0)


def test_missing_knee_cycles_is_rejected():
    row = normalised_row()
    del row["Transfer Cycles 1"]
    with pytest.raises(ValueError):
        FatigueAnalysis().get_cycles_to_failure(row, 50.0)
