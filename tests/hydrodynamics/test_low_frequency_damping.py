"""Checks of low-frequency damping against hand arithmetic, closed forms and published tests."""
import csv
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics import low_frequency_damping as lf
from digitalmodel.hydrodynamics import low_frequency_damping_report as report
from digitalmodel.hydrodynamics.section_radiation_2d import solve_section_radiation

SHIP = lf.Hull(180, 30, 5, 10, 22_140_000)
REPO = Path(__file__).resolve().parents[2]


def test_critical_damping_and_period_by_hand():
    # 2 x 40e6 kg x 0.2 rad/s = 16e6 N s/m; stiffness 40e6 x 0.2^2 = 1.6e6 N/m
    assert lf.critical_damping(25e6, 15e6, 10 * math.pi) == pytest.approx(16e6)
    assert lf.natural_period(25e6, 15e6, 1.6e6) == pytest.approx(10 * math.pi)


def test_crossflow_drag_share_by_hand():
    # 2 / (3 pi) x Cd a / (Cb B (1 + Ma/M)) with Cd 2, a 1.5, Cb 0.8, B 30, Ma = M
    ratio = lf.crossflow_damping(SHIP, 2, 1.5, 50) / lf.critical_damping(SHIP.mass_kg, SHIP.mass_kg, 50)
    assert ratio == pytest.approx(2 / (3 * math.pi) * 2 * 1.5 / (0.8 * 30 * 2))
    assert ratio == pytest.approx(0.0132629, rel=1e-5)


def test_current_limits_and_conversions():
    still = lf.crossflow_damping(SHIP, 1, 1, 50)
    assert lf.crossflow_damping_with_current(SHIP, 1, 1, 50, 0) == pytest.approx(still, rel=1e-4)
    # small sway: 0.5 x 1025 x 180 x 5 x 1 m/s
    assert lf.crossflow_damping_with_current(SHIP, 1, 1e-4, 50, 1) == pytest.approx(461_250, rel=1e-6)
    assert lf.surge_drag_damping(50e3, 1) == 100e3
    assert lf.yaw_from_sway(1, 180) == 2700


def test_blockage_limits():
    gap = 0.01                               # channel term plus the narrow-gap end correction
    expected = 30 * 9.99 / (2 * gap) + 10 / math.pi * (1 - math.log(4 * gap / 10))
    assert lf.blockage(30, 9.99, 10) == pytest.approx(expected, rel=1e-4)
    assert lf.blockage(30, 0.001, 10) == pytest.approx(30 * 0.001 / 20, rel=0.02)


def test_closed_gap_recovers_flat_plate_added_mass():
    result = lf.long_wave_sway(SHIP, 20_000, blockage_m=1e9)
    own = SHIP.rho * 180 * 30 * 5
    assert result.added_mass_kg + own == pytest.approx(SHIP.rho * math.pi * 90**2 * 10, rel=0.02)


@pytest.mark.parametrize("mode,bank", [("sway", None), ("yaw", None), ("sway", 40.0)])
def test_damping_equals_radiated_energy(mode, bank):
    near = lf.long_wave_sway(SHIP, 40, mode=mode, bank_m=bank).damping
    assert lf.long_wave_radiated_damping(SHIP, 40, mode=mode, bank_m=bank) == pytest.approx(near, rel=1e-3)


def test_partial_bank_reflection_lies_between_open_water_and_a_bank():
    open_water = lf.long_wave_sway(SHIP, 40)
    bank = lf.long_wave_sway(SHIP, 40, bank_m=40)
    none = lf.long_wave_sway(SHIP, 40, bank_m=40, bank_reflection=0)
    half = lf.long_wave_sway(SHIP, 40, bank_m=40, bank_reflection=0.5)
    assert none.damping == pytest.approx(open_water.damping, rel=1e-12)
    assert lf.long_wave_sway(SHIP, 40, bank_m=40, bank_reflection=1) == bank
    assert bank.damping < half.damping < open_water.damping
    with pytest.raises(ValueError, match="bank_reflection"):
        lf.long_wave_sway(SHIP, 40, bank_m=40, bank_reflection=1.1)


def test_surge_closed_form_against_far_field_sum():
    omega = 2 * math.pi / 40
    k = omega / math.sqrt(lf.G * 10)
    theta = 2 * math.pi * (np.arange(2000) + 0.5) / 2000
    mean = np.mean(np.sin(k * 180 / 2 * np.cos(theta))**2)
    assert lf.long_wave_surge_damping(SHIP, 40) == pytest.approx(1025 * omega * 150**2 / 10 * mean, rel=1e-6)


@pytest.mark.parametrize("depth,period", [(6.4, 3.0), (10.0, 8.0)])
def test_section_against_full_depth_piston(depth, period):
    _, damping = lf.section_sway(10, depth, depth, period)
    assert damping == pytest.approx(lf.piston_damping(depth, period), rel=0.01)


@pytest.mark.parametrize("beam,draft,period,depth", [(10, 5, 5, 20), (10, 5, 6, 30), (20, 2, 4, 15)])
def test_section_against_deep_water_panel_solver(beam, draft, period, depth):
    down = [(beam / 2, -draft * i / 20) for i in range(20)]
    bottom = [(beam / 2 - beam * i / 40, -draft) for i in range(40)]
    up = [(-beam / 2, -draft + draft * i / 20) for i in range(21)]
    panels = solve_section_radiation(down + bottom + up, 2 * math.pi / period)
    added, damping = lf.section_sway(beam, draft, depth, period, cells_draft=10)
    assert added == pytest.approx(panels.added_mass[0, 0], rel=0.05)
    assert damping == pytest.approx(panels.damping[0, 0], rel=0.05)


def test_section_meets_long_wave_formula():
    # Endless hull: jump J solves J / (2 C) - i k J / 2 = 1, B = rho h w Re-part of the jump
    omega = 2 * math.pi / 60
    k = omega / math.sqrt(lf.G * 10)
    jump = 1 / (1 / (2 * lf.blockage(32, 5, 10)) - 0.5j * k)
    long_wave = 1025 * 10 * omega * jump.imag
    assert lf.section_sway(32, 5, 10, 60)[1] == pytest.approx(long_wave, rel=0.10)


def test_published_added_mass_trend():
    # Kilner (1960), Table 1: a towing-flume model, so open water should read low.
    rows = report.kilner_table()
    assert [r[2] for r in rows] == [4.00, 2.89, 2.36, 2.14]
    assert all(0.70 < r[3] / r[2] < 1.0 for r in rows)
    assert [r[3] for r in rows] == sorted((r[3] for r in rows), reverse=True)


def test_damping_rises_as_clearance_falls():
    rows = [r for r in report.clearance_table() if r["draft_m"] == 10]
    values = [r["wave_percent"] for r in rows]
    assert values == sorted(values, reverse=True)


def test_bad_input_is_refused():
    with pytest.raises(ValueError, match="depth must exceed draft"):
        lf.Hull(180, 30, 10, 10, 1e7)
    with pytest.raises(ValueError, match="mass_kg"):
        lf.Hull(180, 30, 5, 10, -1)
    with pytest.raises(ValueError, match="section_sway"):
        lf.long_wave_sway(SHIP, 5)


def test_page_matches_the_script(tmp_path):
    report.write(tmp_path)
    docs = REPO / report.DOCS
    for name in (f"{report.STEM}.md", f"{report.STEM}.html", f"figures/{report.STEM}.svg"):
        assert (tmp_path / name).read_text(encoding="utf-8") == (docs / name).read_text(encoding="utf-8")
    new, old = (list(csv.reader((p / f"{report.STEM}.csv").open(encoding="utf-8"))) for p in (tmp_path, docs))
    assert new[0] == old[0] and len(new) == len(old)
    for a, b in zip(new[1:], old[1:]):
        assert [float(x or 0) for x in a] == pytest.approx([float(x or 0) for x in b], rel=1e-4)


def test_clearance_coefficient_ratio():
    # B(shallow)/B(deep) = 1910.332 / 155.169. Force also depends on period.
    assert "damping coefficient grows 12.3 times" in report.markdown()


def test_drag_resolution():
    assert lf.crossflow_damping_with_current(SHIP, 1, 1, 60, 0, points=2) == pytest.approx(41000)
    with pytest.raises(ValueError, match="points"):
        lf.crossflow_damping_with_current(SHIP, 1, 1, 60, 1, points=2)


@pytest.mark.parametrize("bank", [5, math.nan])
def test_bank_inside_hull(bank):
    with pytest.raises(ValueError, match="bank"):
        lf.long_wave_sway(SHIP, 60, bank_m=bank)


@pytest.mark.parametrize("current", [True, math.inf, math.nan])
def test_current_input(current):
    with pytest.raises((TypeError, ValueError), match="current"):
        lf.crossflow_damping_with_current(SHIP, 1, 1, 60, current)
