"""Corrosion allowance and remaining life (#5003), checked against hand calculations.

Reference case: 12 in pipe, OD 323.9 mm, nominal wall 12.700 mm, 25-year life.

Splash, DNV-ST-F101 riser rate 0.3 mm/yr:  CA = 0.3 x 25 = 7.500 mm; wall left 5.200 mm
Splash, DNV-RP-B401 rate 0.4 mm/yr:        CA = 0.4 x 25 = 10.000 mm; wall left 2.700 mm
Submerged under CP, rate 0:                CA = 0.000 mm
Submerged without CP, rate 0.1 mm/yr:      CA = 0.1 x 25 = 2.500 mm; wall left 10.200 mm
Internal, DNV-ST-F101 C-Mn minimum:        CA = 3.000 mm; wall left 9.700 mm
NORSOK M-001 maximum 6 mm: both splash allowances exceed it, the others do not.
Splash spread: 10.0 / 7.5 = 4/3; splash (F101) over submerged free: 7.5 / 2.5 = 3.

ASME B31.4, X52 (SMYS 358.5 MPa), P = 15 MPa, F = 0.72, E = 1:
  t = 15 x 323.9 / (2 x 0.72 x 358.5) = 4858.5 / 516.24 = 9.41132 mm
  t_n = t + A, A = 3.000 mm -> 12.41132 mm (fits the 12.700 mm wall)

API 570: readings 12.700 mm (installation) and 12.100 mm 8 years later:
  rate = 0.600 / 8 = 0.075 mm/yr
  remaining life = (12.100 - 9.41132) / 0.075 = 2.68868 / 0.075 = 35.849 yr
  interval = min(35.849 / 2, 10) = 10 yr (Class 2 maximum governs)
API 579 FCA at 0.075 mm/yr over 10 yr = 0.750 mm.
"""

from __future__ import annotations

import csv
import math
from pathlib import Path

import pytest

from digitalmodel.corrosion_allowance import (
    RULES,
    allowance_from_rate,
    allowance_table,
    b314_nominal_wall,
    b314_pressure_wall,
    bases_for,
    future_corrosion_allowance,
    load_register,
    rate_from_readings,
    reference_spread,
    remaining_life_api570,
    spread_summary,
)
from digitalmodel.corrosion_allowance import lookup
from digitalmodel.corrosion_allowance.sources import MissingCodeValue

REPO = Path(__file__).resolve().parents[2]
CSV_PATH = REPO / "docs/domains/corrosion/corrosion-allowance-lookup.csv"
T_B314 = 15.0 * 323.9 / (2 * 0.72 * 358.5)


def _by(rows, zone, code):
    (match,) = [r for r in rows if r.row.zone == zone and r.row.basis.code == code]
    return match


def test_allowance_from_rate_hand():
    assert allowance_from_rate(0.3, 25.0) == pytest.approx(7.5)
    # 10-year coating credit: 0.4 x (25 - 10) = 6.0 mm
    assert allowance_from_rate(0.4, 25.0, 10.0) == pytest.approx(6.0)
    # credit longer than the life gives zero, not a negative allowance
    assert allowance_from_rate(0.4, 10.0, 15.0) == 0.0
    with pytest.raises(ValueError):
        allowance_from_rate(-0.1, 25.0)


def test_reference_case_allowances_and_wall_left():
    rows = reference_spread()
    expected = {
        ("splash", "DNV-ST-F101"): (7.5, 5.2, True),
        ("splash", "DNV-RP-B401"): (10.0, 2.7, True),
        ("submerged_cp", "DNV-RP-B401"): (0.0, 12.7, False),
        ("submerged_free", "DNV-RP-B401"): (2.5, 10.2, False),
        ("internal", "DNV-ST-F101"): (3.0, 9.7, False),
    }
    for (zone, code), (ca, left, above) in expected.items():
        s = _by(rows, zone, code)
        assert s.row.allowance_mm == pytest.approx(ca), (zone, code)
        assert s.wall_after_mm == pytest.approx(left), (zone, code)
        assert s.row.above_norsok_max is above, (zone, code)
    for code in ("API RP 1111", "ASME B31.4", "ASME B31.8"):
        s = _by(rows, "internal", code)
        assert s.row.allowance_mm is None and s.wall_after_mm is None
        assert s.row.governs == "not prescribed"


def test_wall_fraction_uses_supplied_wall():
    # 20 mm wall, splash F101 7.5 mm: (20 - 7.5) / 20 = 0.625; CP row: 1.0
    rows = reference_spread(wall_mm=20.0)
    assert _by(rows, "splash", "DNV-ST-F101").wall_fraction == pytest.approx(0.625)
    assert _by(rows, "submerged_cp", "DNV-RP-B401").wall_fraction == pytest.approx(1.0)
    assert _by(reference_spread(), "splash", "DNV-ST-F101").wall_fraction == pytest.approx(5.2 / 12.7)


def test_reference_spread_ratios():
    summ = spread_summary(reference_spread())
    assert summ["splash_code_ratio"] == pytest.approx(4.0 / 3.0)
    assert summ["splash_over_submerged_free"] == pytest.approx(3.0)
    assert summ["submerged_cp_mm"] == 0.0


def test_b314_wall_hand():
    t = b314_pressure_wall(15.0, 323.9, 358.5)
    assert t == pytest.approx(9.41132, abs=5e-6)
    assert b314_nominal_wall(t, 3.0) == pytest.approx(12.41132, abs=5e-6)
    assert b314_nominal_wall(t, 3.0) < 12.7


def test_api570_remaining_life_hand():
    assert rate_from_readings(12.7, 12.1, 8.0) == pytest.approx(0.075)
    res = remaining_life_api570(12.7, 12.1, 8.0, T_B314)
    assert res.rate_mm_per_yr == pytest.approx(0.075)
    assert res.remaining_life_yr == pytest.approx((12.1 - T_B314) / 0.075)
    assert res.remaining_life_yr == pytest.approx(35.849, abs=5e-4)
    assert res.plan.next_inspection_interval_years == pytest.approx(10.0)
    assert all("[to verify]" in b for b in res.basis)
    # half-life governs when the remaining life is short: (10 - 9.41132)/0.075 = 7.849 yr -> 3.925 yr
    short = remaining_life_api570(12.7, 10.0, 36.0, T_B314)
    assert short.plan.next_inspection_interval_years == pytest.approx((10.0 - T_B314) / 0.075 / 2)


def test_api570_edge_cases():
    assert math.isinf(remaining_life_api570(12.7, 12.7, 5.0, 9.0).remaining_life_yr)
    below = remaining_life_api570(12.7, 9.0, 5.0, 9.41132)
    assert below.remaining_life_yr == 0.0 and below.plan.screening_status == "fail"
    with pytest.raises(ValueError, match="thickness increased"):
        remaining_life_api570(12.1, 12.7, 5.0, 9.0)


def test_api579_fca_hand():
    assert future_corrosion_allowance(0.075, 10.0) == pytest.approx(0.75)
    with pytest.raises(ValueError):
        future_corrosion_allowance(0.075, -1.0)


def test_register_states_and_null_values():
    reg = load_register()
    assert {v.clause_status for v in reg.values()} == {"to verify"}
    with pytest.raises(MissingCodeValue):
        reg["norsok.ca.cs_min"].require()
    with pytest.raises(MissingCodeValue):
        reg["f101.rate.riser_splash_hot"].require()
    for bases in RULES.values():
        for b in bases:
            assert b.key in reg


def test_rules_coverage():
    assert bases_for("splash", "pipeline") == ()
    assert bases_for("internal", "structure") == ()
    with pytest.raises(ValueError):
        bases_for("tidal", "riser")
    rows = allowance_table("splash", "structure", 40.0)
    assert [r.allowance_mm for r in rows] == [pytest.approx(16.0)]


def test_committed_csv_matches_generator():
    with open(CSV_PATH, newline="", encoding="utf-8") as fh:
        committed = list(csv.DictReader(fh))
    assert committed == lookup.build_rows()
    # spot row: riser, splash, 25 yr, DNV-ST-F101 -> 7.500 mm
    (row,) = [r for r in committed if (r["zone"], r["service"], r["design_life_yr"], r["code"])
              == ("splash", "riser", "25", "DNV-ST-F101")]
    assert row["allowance_mm"] == "7.500" and row["above_norsok_max"] == "true"
