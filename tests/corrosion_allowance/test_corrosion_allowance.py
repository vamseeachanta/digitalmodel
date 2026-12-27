"""Corrosion allowance and remaining life (#5003), checked against hand calculations.

Reference case: 12 in pipe, OD 323.9 mm, nominal wall 12.700 mm, 25-year life.
Code values as read in the PR #5037 review (DNV-OS-F101 2013, NORSOK M-001 2004,
DNV-OS-J101 2007).

Riser splash, DNV-OS-F101 Sec. 6 D204 minimum:   3.000 mm; wall left 9.700 mm
Riser submerged under CP, Sec. 6 D201:          0.000 mm
Riser internal, Sec. 6 D203 minimum:            3.000 mm; wall left 9.700 mm
Structure splash, NORSOK M-001 4.3.4 (life 25 > 17.5):
  thin coating  (25 - 5)  x 0.4 = 8.000 mm
  thick coating (25 - 10) x 0.4 = 6.000 mm
Structure splash, DNV-OS-J101 Sec. 11 B200: 0.3 x 25 = 7.500 mm, 0.5 x 25 = 12.500 mm
Mooring chain, NORSOK M-001 5.9: splash 0.4 x 25 = 10.000 mm, submerged 0.1 x 25 = 2.500 mm
Splash spread: 12.5 / 3.0 = 4.1667; NORSOK thin/thick 8/6 = 4/3; J101 0.5/0.3 = 5/3.
NORSOK M-001 4.3.1 maximum 10 mm (submarine pipelines): riser rows are below it.
NORSOK 4.3.4 at 15 years: thin 5.000 mm (minimum); thick not held.
NORSOK 4.3.4 at 40 years: thin (40 - 5) x 0.4 = 14.000 mm.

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

import numpy as np
import pytest

from digitalmodel.corrosion_allowance import (
    RULES,
    allowance_from_rate,
    allowance_table,
    b314_nominal_wall,
    b314_pressure_wall,
    bases_for,
    norsok_splash_allowance,
    future_corrosion_allowance,
    load_register,
    rate_from_readings,
    reference_spread,
    remaining_life_api570,
    spread_summary,
)
from digitalmodel.corrosion_allowance import lookup
from digitalmodel.corrosion_allowance.allowance import evaluate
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


@pytest.mark.parametrize("arg", ["rate_mm_per_yr", "design_life_yr", "coating_credit_yr"])
@pytest.mark.parametrize("flag", [True, False, np.bool_(True)])
def test_allowance_from_rate_refuses_bool(arg, flag):
    # Issue #5998: True passed as a 1 mm/yr rate gave a 25 mm allowance.
    kwargs = {"rate_mm_per_yr": 0.3, "design_life_yr": 25.0, "coating_credit_yr": 0.0}
    kwargs[arg] = flag
    with pytest.raises(ValueError, match=arg):
        allowance_from_rate(**kwargs)


@pytest.mark.parametrize("bad", [math.nan, math.inf, "0.3", None])
def test_allowance_from_rate_refuses_non_finite_and_non_numbers(bad):
    with pytest.raises(ValueError, match="rate_mm_per_yr"):
        allowance_from_rate(bad, 25.0)


def test_allowance_from_rate_numpy_scalars():
    assert allowance_from_rate(np.int32(1), np.int64(25)) == pytest.approx(25.0)
    assert allowance_from_rate(np.float32(0.25), 20, np.int32(4)) == pytest.approx(4.0)
    assert isinstance(allowance_from_rate(np.int32(1), np.int32(25)), float)


def _row(rows, zone, service, key, coating=""):
    (match,) = [r for r in rows if (r.row.zone, r.row.service, r.row.basis.key, r.row.basis.coating)
                == (zone, service, key, coating)]
    return match


def test_reference_case_allowances_and_wall_left():
    rows = reference_spread()
    expected = {
        ("splash", "riser", "f101.ca.riser_splash_min", ""): (3.0, 9.7),
        ("submerged_cp", "riser", "f101.ca.external_submerged_cp", ""): (0.0, 12.7),
        ("internal", "riser", "f101.ca.internal_cmn_min", ""): (3.0, 9.7),
        ("splash", "structure", "norsok.splash.rate", "thin"): (8.0, None),
        ("splash", "structure", "norsok.splash.rate", "thick"): (6.0, None),
        ("splash", "structure", "j101.rate.splash_low", ""): (7.5, None),
        ("splash", "structure", "j101.rate.splash_high", ""): (12.5, None),
        ("splash", "mooring_chain", "norsok.chain.rate_splash", ""): (10.0, None),
        ("submerged_free", "mooring_chain", "norsok.chain.rate_submerged", ""): (2.5, None),
    }
    for key, (ca, left) in expected.items():
        s = _row(rows, *key)
        assert s.row.allowance_mm == pytest.approx(ca), key
        if left is None:
            assert s.wall_after_mm is None and s.row.above_norsok_max is None, key
        else:
            assert s.wall_after_mm == pytest.approx(left), key
            assert s.row.above_norsok_max is False, key
        assert s.row.clause_status == "confirmed", key
    for code in ("API RP 1111", "ASME B31.4", "ASME B31.8"):
        s = _by(rows, "internal", code)
        assert s.row.allowance_mm is None and s.wall_after_mm is None
        assert s.row.governs == "not prescribed"


def test_wall_fraction_uses_supplied_wall():
    # 20 mm wall: riser splash (20 - 3) / 20 = 0.85; riser under CP 1.0
    rows = reference_spread(wall_mm=20.0)
    assert _by(rows, "splash", "DNV-OS-F101").wall_fraction == pytest.approx(0.85)
    assert _by(rows, "submerged_cp", "DNV-OS-F101").wall_fraction == pytest.approx(1.0)
    assert _by(reference_spread(), "splash", "DNV-OS-F101").wall_fraction == pytest.approx(9.7 / 12.7)


def test_reference_spread_ratios():
    summ = spread_summary(reference_spread())
    assert summ["splash_min_mm"] == pytest.approx(3.0)
    assert summ["splash_max_mm"] == pytest.approx(12.5)
    assert summ["splash_ratio"] == pytest.approx(12.5 / 3.0)
    assert summ["norsok_thin_over_thick"] == pytest.approx(4.0 / 3.0)
    assert summ["j101_high_over_low"] == pytest.approx(5.0 / 3.0)


def test_spread_summary_short_life_without_thick_coating_minimum():
    # 15 yr: NORSOK thick coating is "not held" (no minimum transcribed), so the
    # thin/thick ratio has no value; the other rows still give numbers [H]:
    # riser 3.0, thin max(5, 10 x 0.4) = 5.0, J101 0.3 x 15 = 4.5 and 0.5 x 15 = 7.5,
    # chain 0.4 x 15 = 6.0 mm.
    summ = spread_summary(reference_spread(design_life_yr=15.0))
    assert summ["splash_min_mm"] == pytest.approx(3.0)
    assert summ["splash_max_mm"] == pytest.approx(7.5)
    assert summ["splash_ratio"] == pytest.approx(2.5)
    assert summ["norsok_thin_over_thick"] is None
    assert summ["j101_high_over_low"] == pytest.approx(5.0 / 3.0)


def test_spread_summary_zero_life_has_no_ratio():
    # 0 yr: every rate row gives 0 mm, so the ratios divide by zero [H].
    summ = spread_summary(reference_spread(design_life_yr=0.0))
    assert summ["splash_min_mm"] == pytest.approx(0.0)
    assert summ["splash_max_mm"] == pytest.approx(5.0)
    assert summ["splash_ratio"] is None
    assert summ["j101_high_over_low"] is None
    assert summ["norsok_thin_over_thick"] is None


def test_norsok_splash_rule_hand():
    assert norsok_splash_allowance(15.0, "thin") == (pytest.approx(5.0), "code minimum")
    assert norsok_splash_allowance(17.5, "thin") == (pytest.approx(5.0), "code minimum")
    assert norsok_splash_allowance(25.0, "thin") == (pytest.approx(8.0), "rate")
    assert norsok_splash_allowance(40.0, "thin") == (pytest.approx(14.0), "rate")
    assert norsok_splash_allowance(25.0, "thick") == (pytest.approx(6.0), "rate")
    assert norsok_splash_allowance(15.0, "thick") == (None, "not held")
    with pytest.raises(ValueError):
        norsok_splash_allowance(25.0, "none")


def test_norsok_max_applies_to_pipe_rows_only():
    # 10 mm maximum (4.3.1, submarine pipelines); structure rows are not checked
    (row,) = allowance_table("splash", "riser", 50.0)
    assert row.above_norsok_max is False
    assert all(r.above_norsok_max is None for r in allowance_table("splash", "structure", 50.0))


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
    confirmed = {k for k, v in reg.items() if v.clause_status == "confirmed"}
    assert {"f101.ca.internal_cmn_min", "f101.ca.riser_splash_min", "f101.ca.external_submerged_cp",
            "norsok.ca.cs_max", "norsok.splash.rate", "j101.rate.splash_low"} <= confirmed
    assert reg["norsok.ca.cs_max"].value == 10.0
    assert reg["b401.rate.submerged_cp"].clause_status == "to verify"
    # values the review found are not in the documents are gone
    for gone in ("b401.rate.splash", "b401.rate.submerged_free", "f101.rate.riser_splash"):
        assert gone not in reg
    with pytest.raises(MissingCodeValue):
        reg["norsok.ca.cs_min"].require()
    with pytest.raises(MissingCodeValue):
        reg["norsok.splash.min_thick_coating"].require()
    for bases in RULES.values():
        for b in bases:
            assert b.key in reg


def test_rules_coverage():
    assert bases_for("splash", "pipeline") == ()
    assert bases_for("internal", "structure") == ()
    assert bases_for("submerged_free", "riser") == ()
    with pytest.raises(ValueError):
        bases_for("tidal", "riser")
    rows = allowance_table("splash", "mooring_chain", 40.0)
    assert [r.allowance_mm for r in rows] == [pytest.approx(16.0)]


def test_committed_csv_matches_generator():
    with open(CSV_PATH, newline="", encoding="utf-8") as fh:
        committed = list(csv.DictReader(fh))
    assert committed == lookup.build_rows()
    # spot rows: structure splash, 25 yr, NORSOK thin -> 8.000 mm; thick, 15 yr -> not held
    def pick(life, coating):
        (row,) = [r for r in committed if (r["zone"], r["service"], r["design_life_yr"], r["code"], r["coating"])
                  == ("splash", "structure", life, "NORSOK M-001", coating)]
        return row
    assert pick("25", "thin")["allowance_mm"] == "8.000"
    assert pick("15", "thick")["allowance_mm"] == "" and pick("15", "thick")["governs"] == "not held"


@pytest.mark.parametrize(
    "wall, allowance",
    [
        (float("nan"), 3.0),
        (9.41132, float("nan")),
        (float("inf"), 3.0),
        (9.41132, float("inf")),
        (float("nan"), float("nan")),
    ],
)
def test_b314_nominal_wall_refuses_non_finite(wall, allowance):
    # issue #5997: NaN passed the <= / < guards and returned NaN
    with pytest.raises(ValueError):
        b314_nominal_wall(wall, allowance)


def test_b314_nominal_wall_numpy_types():
    np = pytest.importorskip("numpy")
    assert b314_nominal_wall(np.float32(9.5), np.int32(3)) == pytest.approx(12.5)
    assert b314_nominal_wall(np.int64(10), 0) == pytest.approx(10.0)
    with pytest.raises(ValueError):
        b314_nominal_wall(np.float64("nan"), np.int32(3))


def test_weld_efficiency_is_fraction():
    # 49 CFR 195.106(e), unit efficiency. B31.4 pressure wall with F = .72.
    assert b314_pressure_wall(10, 323.9, 450, 1) == pytest.approx(3239 / 648)
    with pytest.raises(ValueError):
        b314_pressure_wall(10, 323.9, 450, 100)


def test_integer_wall_operands():
    assert b314_pressure_wall(np.int16(30), np.int16(1219), 550) == pytest.approx(36570 / 792)
    assert b314_nominal_wall(np.int8(120), np.int8(10)) == 130


def test_internal_basis_cannot_use_external_cp():
    assert allowance_table("internal", "pipeline", 25)[0].allowance_mm == 3
    with pytest.raises(ValueError):
        evaluate("internal", "pipeline", bases_for("submerged_cp", "pipeline")[0], 25)


def test_class2_interval_cannot_exceed_register():
    result = remaining_life_api570(11, 10, 5, 2, 20)
    assert result.remaining_life_yr == 40
    assert result.plan.next_inspection_interval_years == 10


def test_spread_requires_one_life():
    rows = reference_spread(50)
    assert spread_summary(rows)["splash_max_mm"] == 25
    with pytest.raises(ValueError):
        spread_summary(rows + reference_spread(25))


@pytest.mark.parametrize("args", [(False, 25), (.15, True)])
def test_flags_are_not_fca_inputs(args):
    with pytest.raises((TypeError, ValueError)):
        future_corrosion_allowance(*args)


@pytest.mark.parametrize("call", [
    lambda: b314_pressure_wall(True, 323.9, 450),
    lambda: b314_nominal_wall(8, False),
    lambda: reference_spread(wall_mm=True),
    lambda: reference_spread(design_life_yr=True),
    lambda: allowance_table("internal", "pipeline", 25, False),
])
def test_flags_are_not_design_inputs(call):
    with pytest.raises((TypeError, ValueError)):
        call()


def test_failed_lookup_preserves_previous_file(tmp_path, monkeypatch):
    path = lookup.write_csv(tmp_path / "lookup.csv")
    before = path.read_bytes()
    assert len(before.splitlines()) == 127

    def unavailable():
        raise FileNotFoundError

    monkeypatch.setattr(lookup, "build_rows", unavailable)
    with pytest.raises(FileNotFoundError):
        lookup.write_csv(path)
    assert path.read_bytes() == before
    assert list(tmp_path.iterdir()) == [path]
