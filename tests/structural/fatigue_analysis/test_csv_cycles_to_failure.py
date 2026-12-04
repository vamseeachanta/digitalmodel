from pathlib import Path

import pytest

from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import (
    FatigueAnalysis,
)


@pytest.mark.parametrize(
    ("stress_mpa", "cycles"),
    [(120.0, 460_740.162), (92.68298234, 1_000_000)],
)
def test_c2_first_branch_at_and_above_knee(stress_mpa, cycles):
    solver = FatigueAnalysis()
    cfg = solver.get_default_sn_cfg()
    cfg["fatigue_data"]["io"] = str(
        Path(__file__).resolve().parents[3]
        / "examples/workflows/fatigue-analysis/fatigue_curves.csv"
    )
    curve = solver.get_fatigue_curve(cfg)

    assert solver.get_cycles_to_failure(curve, stress_mpa) == pytest.approx(cycles)


def test_second_branch_below_knee():
    # Synthetic branches meet at 100 MPa and 1,000,000 cycles.
    curve = {
        "# of Slopes": 2,
        "Transfer Stress 1 (Mpa)": 100,
        "a1": 1e12,
        "m1": 3,
        "Log a2~": 16,
        "m2": 5,
    }

    assert FatigueAnalysis().get_cycles_to_failure(curve, 50) == pytest.approx(32_000_000)
