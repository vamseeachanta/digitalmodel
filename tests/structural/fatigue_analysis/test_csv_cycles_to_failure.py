import csv
from pathlib import Path
from tempfile import NamedTemporaryFile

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


@pytest.mark.parametrize(
    ("stress_mpa", "cycles"),
    [
        (120, 1.02e21 / 120**7),
        (100, 10_000_000),
        (80, 1e15 / 80**4),
        (40, 3.08e18 / 40**6),
    ],
)
def test_bp_four_slope_curve(stress_mpa, cycles):
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, "BP 2008 B Seawater CP")
    assert solver.get_cycles_to_failure(curve, stress_mpa) == pytest.approx(cycles)


@pytest.mark.parametrize(
    ("knee", "cycles", "lower_stress_law", "higher_stress_law"),
    [
        (63, 1_007_810.532, (9.88e14, 5), (2.52e11, 3)),
        (40, 10_000_000, (6.33e11, 3), (9.88e14, 5)),
        (18, 100_000_000, (1.90e14, 5), (6.33e11, 3)),
    ],
)
def test_bp_f_knee(knee, cycles, lower_stress_law, higher_stress_law):
    solver = FatigueAnalysis()
    curve = load_curve(solver, CATALOG, "BP 2008 F Seawater CP")
    offsets = (-0.5, -0.01, -1e-8, 0, 1e-8, 0.01, 0.5)
    lives = [solver.get_cycles_to_failure(curve, knee + offset) for offset in offsets]

    assert lives[3] == cycles
    assert all(left > right for left, right in zip(lives, lives[1:]))
    assert lives[2] == pytest.approx(cycles, rel=1e-8)
    assert lives[4] == pytest.approx(cycles, rel=1e-8)
    for stress, life, (a, m) in (
        (knee - 0.5, lives[0], lower_stress_law),
        (knee + 0.5, lives[-1], higher_stress_law),
    ):
        assert life == pytest.approx(a / stress**m, rel=1e-12)


@pytest.mark.parametrize("count_field", ["blank", "omitted"])
def test_bp_f_missing_first_transfer_cycles(request, count_field):
    solver = FatigueAnalysis()
    label = "BP 2008 F Seawater CP"
    row = load_curve(solver, CATALOG, label)
    if count_field == "blank":
        row["Transfer Cycles 1"] = ""
    else:
        del row["Transfer Cycles 1"]
    with NamedTemporaryFile("w", suffix=".csv", newline="", encoding="utf-8", delete=False) as stream:
        path = Path(stream.name)
        request.addfinalizer(path.unlink)
        writer = csv.DictWriter(stream, fieldnames=row)
        writer.writeheader()
        writer.writerow(row)

    cfg = solver.get_default_sn_cfg()
    cfg["fatigue_data"]["io"] = str(path)
    cfg["inputs"]["fatigue_curve"] = label
    cfg["inputs"]["SN"] = [{"s": 63.1, "n_cycles": 500_000}]
    damage = solver.router(cfg)["fatigue_analysis"]["damage"]
    assert damage == pytest.approx(500_000 / (2.52e11 / 63.1**3), rel=1e-12)

    curve = solver.get_fatigue_curve(cfg)
    assert solver.get_cycles_to_failure(curve, 63) == pytest.approx(
        2.52e11 / 63**3, rel=1e-12
    )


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
