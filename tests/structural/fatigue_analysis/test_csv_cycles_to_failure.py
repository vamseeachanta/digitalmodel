from pathlib import Path

import pandas as pd
import pytest
import yaml

from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import (
    FatigueAnalysis,
)


ROOT = Path(__file__).resolve().parents[3]
WORKFLOW = ROOT / "examples/workflows/fatigue-analysis"
CATALOG = ROOT / "docs/domains/legacy/sn_curves/Cal/fatigue_data.csv"


def load_curve(solver, path, label="DnV 2005 C2 Seawater CP"):
    cfg = solver.get_default_sn_cfg()
    cfg["fatigue_data"]["io"] = str(path)
    cfg["inputs"]["fatigue_curve"] = label
    return solver.get_fatigue_curve(cfg)


@pytest.mark.parametrize(
    "path", [WORKFLOW / "fatigue_curves.csv", CATALOG], ids=["workflow", "catalog"]
)
@pytest.mark.parametrize(
    ("stress_mpa", "cycles"),
    [(120.0, 460_740.162), (92.68298234, 1_000_000), (80.0, 2_087_133.789)],
)
def test_c2_cycles(path, stress_mpa, cycles):
    solver = FatigueAnalysis()
    curve = load_curve(solver, path)
    assert solver.get_cycles_to_failure(curve, stress_mpa) == pytest.approx(cycles)


@pytest.mark.parametrize("checkpoint", [True, False])
def test_raw_workflow_row_still_uses_decoded_second_branch(checkpoint):
    row = pd.read_csv(WORKFLOW / "fatigue_curves.csv").iloc[0].to_dict()
    if not checkpoint:
        del row["N - Low Stress Range"]
    assert FatigueAnalysis().get_cycles_to_failure(row, 80) == pytest.approx(2_087_133.789)
    assert row["m2"] == 100000


def test_identical_branches_use_the_same_power_law():
    curve = {"# of Slopes": 2, "a1": 1e12, "m1": 3, "Log a2~": 12, "m2": 3}
    solver = FatigueAnalysis()
    assert solver.get_cycles_to_failure(curve, 50) == pytest.approx(8e6)
    with pytest.raises(ValueError, match="parallel"):
        solver.get_cycles_to_failure({**curve, "Log a2~": 12.0001}, 50)


def test_nearly_parallel_branches_do_not_overflow_at_finite_stress():
    curve = {
        "# of Slopes": 2, "a1": 1e12, "m1": 3,
        "Log a2~": 12.00000000004, "m2": 3.0000000000001,
    }
    # The intersection is above 10**399 MPa. Only the low branch applies.
    life = FatigueAnalysis().get_cycles_to_failure(curve, 50)
    assert life == pytest.approx(10**curve["Log a2~"] / 50**curve["m2"], rel=1e-13)


def test_raw_linear_intercept_with_plain_slope_and_no_checkpoint():
    curve = {
        "# of Slopes": 2, "a1": 1e12, "Log a1~": 12, "m1": 3,
        "Log a2~": 1e16, "m2": 5, "Transfer Cycles 1": 1e6,
        "Transfer Stress 1 (Mpa)": 100,
    }
    assert FatigueAnalysis().get_cycles_to_failure(curve, 50) == pytest.approx(3.2e7)


def test_workflow_damage():
    cfg = yaml.safe_load((WORKFLOW / "input.yml").read_text())
    cfg["fatigue_data"]["io"] = str(ROOT / cfg["fatigue_data"]["io"])
    damage = FatigueAnalysis().router(cfg)["fatigue_analysis"]["damage"]
    expected = 500_000 / 460_740.162 + 2_000_000 / 2_087_133.789 + 5_000_000 / 37_062_751.274
    assert damage == pytest.approx(expected)


@pytest.fixture(params=[3, 4])
def four_slope_curve(request, tmp_path):
    # Synthetic N = A/S**m branches intersect exactly at 100, 10 and 1 MPa.
    # Archive four-slope rows fail the loader's existing knee checks; their
    # exclusion is tested separately rather than treating them as valid inputs.
    m = request.param
    row = {
        "Curve Label": "synthetic-four-slope",
        "# of Slopes": 4,
        "a1": 1e14,
        "Log a1~": 14,
        "m1": m,
        "Log a2~": 1e20,
        "m2": m + 3,
        "Log a3~": 1e17,
        "m3": m,
        "Log a4~": 1e17,
        "m4": m + 2,
        "Transfer Stress 1 (Mpa)": 100,
        "Transfer Cycles 1": 1e14 / 100**m,
        "Transfer Stress 2 (Mpa)": 10,
        "Transfer Cycles 2": 1e17 / 10**m,
        "CAFL (Mpa)": 1,
        "Transfer Cycles 3": 1e17,
    }
    source = tmp_path / "four-slope.csv"
    pd.DataFrame([row]).to_csv(source, index=False)
    return load_curve(FatigueAnalysis(), source, row["Curve Label"])


@pytest.mark.parametrize(
    ("stress_mpa", "intercept", "slope_increment"),
    [(120, 1e14, 0), (100, 1e14, 0), (80, 1e20, 3), (5, 1e17, 0), (0.5, 1e17, 2)],
)
def test_four_slope_curve(four_slope_curve, stress_mpa, intercept, slope_increment):
    # Independent N = A/S**m evaluation on each of the four active branches.
    cycles = intercept / stress_mpa ** (four_slope_curve["m1"] + slope_increment)
    assert FatigueAnalysis().get_cycles_to_failure(
        four_slope_curve, stress_mpa
    ) == pytest.approx(cycles)


def test_unverified_archive_four_slope_curves_are_excluded(caplog):
    from digitalmodel.infrastructure.base_solvers.fatigue._legacy_sn_csv import (
        load_curve_data,
    )

    raw = pd.read_csv(CATALOG)
    labels = set(raw.loc[raw["# of Slopes"] == 4, "Curve Label"])
    assert len(labels) == 8
    curves = load_curve_data(CATALOG)
    assert labels.isdisjoint(curves["Curve Label"])
    assert all(any(label in message for message in caplog.messages) for label in labels)


@pytest.mark.parametrize("stress_mpa", [120, 50])
def test_normalized_multislope_curve_without_legacy_checkpoint(stress_mpa):
    # Synthetic N = A/S**m branches meet at S = 100 MPa, N = 1e6 cycles.
    curve = {
        "# of Slopes": 2,
        "Transfer Stress 1 (Mpa)": 100,
        "Transfer Cycles 1": 1e6,
        "a1": 1e12,
        "m1": 3,
        "Log a2~": 16,
        "m2": 5,
    }

    a, m = (1e12, 3) if stress_mpa >= 100 else (1e16, 5)
    assert FatigueAnalysis().get_cycles_to_failure(curve, stress_mpa) == pytest.approx(
        a / stress_mpa**m
    )


@pytest.mark.parametrize(
    ("label", "knee_column"),
    [
        ("DnV 2005 C2 Seawater CP", "Transfer Stress 1 (Mpa)"),
    ],
)
def test_life_decreases_across_tabulated_knees(label, knee_column):
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, label)
    knee = float(curve[knee_column])
    lives = [solver.get_cycles_to_failure(curve, knee + offset) for offset in (-0.01, 0, 0.01)]
    assert lives[0] > lives[1] > lives[2]


@pytest.mark.parametrize(
    "knee_column",
    ["Transfer Stress 1 (Mpa)", "Transfer Stress 2 (Mpa)", "CAFL (Mpa)"],
)
def test_four_slope_life_decreases_across_knees(four_slope_curve, knee_column):
    knee = float(four_slope_curve[knee_column])
    lives = [
        FatigueAnalysis().get_cycles_to_failure(four_slope_curve, knee + offset)
        for offset in (-0.01, 0, 0.01)
    ]
    assert lives[0] > lives[1] > lives[2]


@pytest.mark.parametrize("branch", [1, 2, 3])
def test_adjoining_branches_meet_at_equation_intersection(four_slope_curve, branch):
    solver = FatigueAnalysis()
    curve = four_slope_curve
    branches = [
        (curve["a1"], abs(curve["m1"])),
        (10 ** curve["Log a2~"], abs(curve["m2"])),
        (10 ** curve["Log a3~"], abs(curve["m3"])),
        (10 ** curve["Log a4~"], abs(curve["m4"])),
    ]
    a_high, m_high = branches[branch - 1]
    a_low, m_low = branches[branch]
    intersection = (a_high / a_low) ** (1 / (m_high - m_low))
    life = a_high / intersection**m_high
    below, at, above = [
        solver.get_cycles_to_failure(curve, intersection * factor)
        for factor in (1 - 1e-8, 1, 1 + 1e-8)
    ]
    assert below > at > above
    assert at == pytest.approx(life, rel=1e-12)
    assert below == pytest.approx(a_low / (intersection * (1 - 1e-8))**m_low, rel=1e-12)
    assert above == pytest.approx(a_high / (intersection * (1 + 1e-8))**m_high, rel=1e-12)
    assert below == pytest.approx(life, rel=1e-6)
    assert above == pytest.approx(life, rel=1e-6)
