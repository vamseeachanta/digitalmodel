import csv
from math import log10
from pathlib import Path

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


def test_workflow_damage():
    cfg = yaml.safe_load((WORKFLOW / "input.yml").read_text())
    cfg["fatigue_data"]["io"] = str(ROOT / cfg["fatigue_data"]["io"])
    damage = FatigueAnalysis().router(cfg)["fatigue_analysis"]["damage"]
    expected = 500_000 / 460_740.162 + 2_000_000 / 2_087_133.789 + 5_000_000 / 37_062_751.274
    assert damage == pytest.approx(expected)


def branch_laws(curve):
    """Read the catalog's legacy linear intercepts and slope magnitudes."""
    return [
        (curve["a1"], abs(curve["m1"])),
        (curve["Log a2~"], abs(log10(curve["m2"]))),
        (curve["Log a3~"], abs(curve["m3"])),
        (curve["Log a4~"], abs(curve["m4"])),
    ][:int(curve["# of Slopes"])]


@pytest.mark.parametrize(("stress_mpa", "branch"), [(120, 2), (100, 3), (80, 3), (40, 4)])
def test_bp_four_slope_curve(stress_mpa, branch):
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, "BP 2008 B Seawater CP")
    a, m = branch_laws(curve)[branch - 1]
    assert solver.get_cycles_to_failure(curve, stress_mpa) == pytest.approx(a / stress_mpa**m)


KNEE_COLUMNS = ("Transfer Stress 1 (Mpa)", "Transfer Stress 2 (Mpa)", "CAFL (Mpa)")


@pytest.mark.parametrize("branch", [1, 2, 3])
def test_bp_f_knee(branch):
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, "BP 2008 F Seawater CP")
    knee = float(curve[KNEE_COLUMNS[branch - 1]])
    (a_high, m_high), (a_low, m_low) = branch_laws(curve)[branch - 1:branch + 1]
    intersection = (a_high / a_low) ** (1 / (m_high - m_low))
    offsets = (-0.5, -0.01, -1e-8, 0, 1e-8, 0.01, 0.5)
    lives = [solver.get_cycles_to_failure(curve, knee + offset) for offset in offsets]

    assert all(left > right for left, right in zip(lives, lives[1:]))
    for offset, life in zip(offsets, lives):
        stress = knee + offset
        a, m = (a_high, m_high) if stress >= intersection else (a_low, m_low)
        assert life == pytest.approx(a / stress**m, rel=1e-12)


@pytest.mark.parametrize("count_field", ["blank", "omitted"])
@pytest.mark.parametrize("branch", [1, 2, 3])
def test_bp_f_missing_transfer_cycles(tmp_path, count_field, branch):
    solver = FatigueAnalysis()
    label = "BP 2008 F Seawater CP"
    row = load_curve(solver, CATALOG, label)
    knee = float(row[KNEE_COLUMNS[branch - 1]])
    laws = branch_laws(row)
    column = f"Transfer Cycles {branch}"
    if count_field == "blank":
        row[column] = ""
    else:
        del row[column]
    path = tmp_path / "curves.csv"
    with path.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=row)
        writer.writeheader()
        writer.writerow(row)

    cfg = solver.get_default_sn_cfg()
    cfg["fatigue_data"]["io"] = str(path)
    cfg["inputs"]["fatigue_curve"] = label
    curve = solver.get_fatigue_curve(cfg)
    (a_high, m_high), (a_low, m_low) = laws[branch - 1:branch + 1]
    intersection = (a_high / a_low) ** (1 / (m_high - m_low))
    for offset in (-0.1, 0, 0.1):
        stress = knee + offset
        a, m = (a_high, m_high) if stress >= intersection else (a_low, m_low)
        life = a / stress**m
        cfg["inputs"]["SN"] = [{"s": stress, "n_cycles": 500_000}]
        damage = solver.router(cfg)["fatigue_analysis"]["damage"]
        assert damage == pytest.approx(500_000 / life, rel=1e-12)
        assert solver.get_cycles_to_failure(curve, stress) == pytest.approx(life, rel=1e-12)


@pytest.mark.parametrize(
    ("stress_mpa", "cycles"),
    [
        (120, 1.02e21 / 120**7),
        (100, 10_000_000),
        (80, 1e15 / 80**4),
        (40, 3.08e18 / 40**6),
    ],
)
def test_bp_four_slope_curve_hand_values(stress_mpa, cycles):
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, "BP 2008 B Seawater CP")
    assert solver.get_cycles_to_failure(curve, stress_mpa) == pytest.approx(cycles)


@pytest.mark.parametrize("stress_mpa", [120, 50])
def test_unsupported_multislope_convention_is_rejected(stress_mpa):
    # A log-intercept export has no verified legacy checkpoint.
    curve = {
        "# of Slopes": 2,
        "Transfer Stress 1 (Mpa)": 100,
        "a1": 1e12,
        "m1": 3,
        "Log a2~": 16,
        "m2": 5,
    }

    with pytest.raises(ValueError, match="checkpoint"):
        FatigueAnalysis().get_cycles_to_failure(curve, stress_mpa)


def multislope_labels(*, positive_encoded_slope):
    with CATALOG.open(newline="", encoding="utf-8") as stream:
        return [
            row["Curve Label"]
            for row in csv.DictReader(stream)
            if int(row["# of Slopes"]) > 1
            and (float(row["m2"]) > 0) == positive_encoded_slope
        ]


@pytest.mark.parametrize("label", multislope_labels(positive_encoded_slope=True))
def test_catalog_life_decreases_across_tabulated_knees(label):
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, label)
    for column in KNEE_COLUMNS[:int(curve["# of Slopes"]) - 1]:
        knee = float(curve[column])
        lives = [
            solver.get_cycles_to_failure(curve, knee + offset)
            for offset in (-0.6, -0.5, -0.01, 0, 0.01, 0.5, 0.6)
        ]
        assert all(left > right for left, right in zip(lives, lives[1:])), column


@pytest.mark.parametrize(
    ("label", "knee_column"),
    [
        ("DnV 2005 C2 Seawater CP", "Transfer Stress 1 (Mpa)"),
        *[
            (f"BP 2008 {grade} Seawater CP", column)
            for grade in ("B", "F")
            for column in ("Transfer Stress 1 (Mpa)", "Transfer Stress 2 (Mpa)", "CAFL (Mpa)")
        ],
    ],
)
def test_life_decreases_across_tabulated_knees(label, knee_column):
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, label)
    knee = float(curve[knee_column])
    lives = [solver.get_cycles_to_failure(curve, knee + offset) for offset in (-0.01, 0, 0.01)]
    assert lives[0] > lives[1] > lives[2]


@pytest.mark.parametrize("grade", ["B", "F"])
@pytest.mark.parametrize("branch", [1, 2, 3])
def test_adjoining_branches_meet_at_equation_intersection(grade, branch):
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, f"BP 2008 {grade} Seawater CP")
    (a_high, m_high), (a_low, m_low) = branch_laws(curve)[branch - 1:branch + 1]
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


@pytest.mark.parametrize("label", multislope_labels(positive_encoded_slope=False))
def test_catalog_zero_encoded_slope_is_rejected(label):
    # Zero cannot represent 10**slope; this row has no usable second branch.
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, label)
    assert curve["m2"] == 0
    knee = float(curve["Transfer Stress 1 (Mpa)"])
    for offset in (-0.01, 0, 0.01):
        with pytest.raises(ValueError):
            solver.get_cycles_to_failure(curve, knee + offset)
