"""Tests of the phase 2 wind benchmarks (issue #4974).

Printed examples: ASCE 7-02 Tables C6-4/C6-5, EN 1991-1-4 Figures D.4/D.5, UFC
4-159-03 section 4-4.1. The other checks are hand calculations written out below.
"""

from __future__ import annotations

import math
from dataclasses import replace
from pathlib import Path

import pytest

from digitalmodel.wind import benchmarks as bm
from digitalmodel.wind import coefficients as co
from digitalmodel.wind.averaging import FroyaTypeModel, GustCurveModel
from digitalmodel.wind.benchmark_report import blocks, render
from digitalmodel.wind.comparison import DesignWind
from digitalmodel.wind.crosswind import en1991_crosswind
from digitalmodel.wind.gust import asce7_flexible_gust_factor, en1991_cscd
from digitalmodel.wind.sources import load_register

PAGE = Path(__file__).resolve().parents[2] / "docs/domains/wind/benchmark-structures.md"


@pytest.fixture(scope="module")
def reg():
    return load_register()


@pytest.fixture(scope="module")
def results(reg):
    return bm.run_all(reg)


# ------------------------------------------------------------- printed examples


def test_asce7_gust_effect_example():
    # ASCE 7-02 C6.5.8 example: inputs Table C6-4, results Table C6-5.
    ft = co.FT
    g = asce7_flexible_gust_factor(
        gust_speed=132 * ft, height=600 * ft, width=100 * ft, depth=100 * ft, natural_frequency=0.2,
        damping_ratio=0.01, exposure=dict(alpha_bar=0.33, b_bar=0.3, c=0.45, l_ft=180, eps_bar=0.5, z_min_ft=60))
    assert g.turbulence_intensity == pytest.approx(0.302, abs=5e-4)
    assert g.background == pytest.approx(0.589, abs=1e-3)
    assert g.mean_hourly_speed / ft == pytest.approx(87.83, rel=0.01)  # table rounds alpha_bar = 1/3
    assert g.resonance == pytest.approx(0.580, rel=0.02)
    assert g.value == pytest.approx(1.01, abs=0.005)


@pytest.mark.parametrize("b,h,expected,eps,decrement,ws_wt", [
    (10, 59.5, 0.95, 700, 0.03, 1.0),  # Figure D.4, concrete chimneys
    (10, 77.5, 1.00, 700, 0.03, 1.0),
    (10, 91.5, 1.05, 700, 0.03, 1.0),
    (10, 50.0, 0.95, 1000, 0.02, 0.5),  # Figure D.5, steel chimneys with liners, h/b < 18
    (10, 67.0, 1.00, 1000, 0.02, 0.5),
    (10, 89.0, 1.10, 1000, 0.02, 0.5),
])
def test_en1991_cscd_against_annex_d(reg, b, h, expected, eps, decrement, ws_wt):
    # Solid lines: category II, vb = 28 m/s, delta_a = 0, frequency by Expression (F.3).
    n1 = eps * b / h**2 * math.sqrt(ws_wt)
    result = en1991_cscd(reg, co.EN1991Profile.from_register(reg), basic_speed=28.0, height=h, width=b,
                         natural_frequency=n1, log_decrement=decrement)
    assert result.value == pytest.approx(expected, abs=0.01)


def test_ufc_destroyer_example(reg):
    # UFC 4-159-03 4-4.1: As = 1203 m2, Ah = 1036.1 m2, hs = 23.9 m, hh = 6.43 m -> Cyw = 0.940 C.
    cyw = co.ufc_transverse_drag(reg, 1.0, 1036.1, 1203.0, 1036.1 / 6.43, 23.9)
    assert cyw == pytest.approx(0.940, abs=5e-4)


# ------------------------------------------------------------- transcribed values


def test_profiles(reg):
    en, asce = co.EN1991Profile.from_register(reg), co.ASCE7Profile.from_register(reg)
    # cr(10) = 0.19 ln(10/0.05) = 0.19 x 5.298317 = 1.006680
    assert en.roughness_factor(10.0) == pytest.approx(1.006680, rel=1e-6)
    assert en.roughness_factor(1.0) == en.roughness_factor(2.0)  # zmin = 2 m
    # ASCE 7-02 Table 6-3, exposure C: 0.85 at 15 ft, 1.26 at 100 ft, 1.39 at 160 ft (its Note 2
    # formula gives 1.397 there; the printed table is cut to two decimals)
    for z_ft, kz in ((15, 0.85), (100, 1.26), (160, 1.39), (5, 0.85)):
        assert asce.kz(z_ft * co.FT) == pytest.approx(kz, abs=0.01)


def test_froya_converts_the_meg4_wind(reg):
    # U0 = 24.83 m/s: Iu = 0.06 (1 + 0.043 x 24.83) = 0.12406; ln(30/3600) = -4.78749
    # factor 1 + 0.41 x 0.12406 x 4.78749 = 1.24352; 24.83 x 1.24352 = 30.877 m/s = 60.02 kn
    model = FroyaTypeModel.from_mapping("dnv", reg["froya.dnv.coefficients"])
    assert model.speed(24.83, "30 s", 10.0) == pytest.approx(30.877, abs=2e-3)
    assert model.convert(60.0 * bm.KNOT, "30 s", "1 h", 10.0) / bm.KNOT == pytest.approx(48.26, abs=0.02)


def test_durst_curve(reg):
    curve = GustCurveModel.from_sourced("durst", reg["durst.asce7.curve"])
    assert curve.ratio("3 s") == pytest.approx(1.52, abs=0.01)
    ratios = [r for _, r in curve.points]
    assert ratios == sorted(ratios, reverse=True) and ratios[-1] == 1.0


def test_cylinder_coefficients(reg):
    # Figure 7.28: 1.2 at Re 1e5; k/b = 1e-3 at Re 1e7: 1.2 - 0.36 / 1.4 = 0.942857; floor 0.4 at 5e5
    assert co.en1991_cylinder_cf0(reg, 1.0e5, 1e-5) == 1.2
    assert co.en1991_cylinder_cf0(reg, 1.0e7, 1e-3) == pytest.approx(0.942857, rel=1e-6)
    assert co.en1991_cylinder_cf0(reg, 4.5e5, 1e-5) == pytest.approx(0.4, abs=0.001)
    # Table 7.16: 50 m x 2 m -> 0.7 x 25 = 17.5; 10 m x 1 m -> 10; 32.5 m -> halfway, 0.85 x 32.5
    assert co.en1991_effective_slenderness(50, 2) == pytest.approx(17.5)
    assert co.en1991_effective_slenderness(10, 1) == 10
    assert co.en1991_effective_slenderness(32.5, 1) == pytest.approx(27.625)
    # DNV 6.7.1.5: k/D = 1e-3 -> (29 - 12) / 20 = 0.85
    assert co.dnv_cylinder_cds(reg, 1e-3) == pytest.approx(0.85)
    assert co.dnv_cylinder_cds(reg, 2.5e-5) == 0.65


def test_frame_coefficients(reg):
    # DNV Table 5-1: beta = 1.6 x 0.25 = 0.4; alpha = 2.5 is halfway between 0.82 and 0.84
    assert co.dnv_shielding(reg, 2.5, 0.25) == pytest.approx(0.83)
    assert co.dnv_shielding(reg, 0.2, 0.125) == pytest.approx(0.96)
    with pytest.raises(ValueError, match="above the range"):
        co.dnv_shielding(reg, 1.0, 0.6)
    assert co.dnv_frame_ce(reg, 0.15) == pytest.approx(1.85)
    assert co.dnv_frame_ce(reg, 0.1, 1e5) == 1.2 and co.dnv_frame_ce(reg, 0.1, 1e6) == 0.7
    assert co.asce7_lattice_cf(reg, 0.05) == 2.0 and co.asce7_lattice_cf(reg, 0.2) == 1.8
    # D sqrt(q): 0.2 x sqrt(900) = 6 > 5.3; 0.1 x 30 = 3 < 5.3
    assert co.asce7_lattice_cf(reg, 0.2, round_diameter=0.2, q=900.0) == 0.9
    assert co.asce7_lattice_cf(reg, 0.2, round_diameter=0.1, q=900.0) == 1.3


# ------------------------------------------------------------- cross-wind response


def test_crosswind_approach_1_hand_calc(reg):
    # h = 50, b = 2, n = 0.75, m = 1250, delta = 0.1: Sc = 2 x 1250 x 0.1 / (1.25 x 4) = 50
    # Vcr = 0.75 x 2 / 0.18 = 8.3333 m/s; Re = 1.1111e6 -> clat = 0.2
    # small amplitude: Lj/b = 6, x = 6/25 = 0.24; Kw = 0.72 (1 - 0.24 + 0.0192) = 0.561024
    # y/b = 0.13 x 0.561024 x 0.2 / (0.0324 x 50) = 0.00900409; y = 0.0180082 m
    r = en1991_crosswind(reg, 1, height=50, diameter=2, natural_frequency=0.75, mass_per_length=1250,
                         log_decrement=0.1)
    assert r.scruton == pytest.approx(50.0) and r.critical_speed == pytest.approx(8.33333, rel=1e-5)
    assert r.amplitude == pytest.approx(0.0180082, rel=1e-5)
    # base shear = m (2 pi n)^2 y h / 3 = 1250 x 22.2066 x 0.0180082 x 50 / 3 = 8331.5 N; moment x 3h/4
    assert r.base_shear == pytest.approx(8331.5, rel=1e-4)
    assert r.base_moment == pytest.approx(r.base_shear * 37.5)


def test_crosswind_approach_2_hand_calc(reg):
    # Same stack: Ka = 1, Cc = 0.01, s = 50 / (4 pi) = 3.978874
    # c1 = 0.08 (1 - 3.978874) = -0.2383099
    # c2 = (1.25 x 4 / 1250) x 0.16 x 1e-4 / 0.18^4 x 0.04 = 2.43865e-6
    # (sigma/b)^2 = c1 + sqrt(c1^2 + c2) = 5.11656e-6 -> sigma/b = 2.26198e-3
    # kp = sqrt2 (1 + 1.2 atan(0.75 s^4)) = sqrt2 (1 + 1.2 x 1.565477) = 4.070878
    r = en1991_crosswind(reg, 2, height=50, diameter=2, natural_frequency=0.75, mass_per_length=1250,
                         log_decrement=0.1)
    assert r.amplitude == pytest.approx(2 * 2.26198e-3 * 4.070878, rel=1e-3)


def test_crosswind_vanishes_above_the_design_wind(reg):
    common = dict(height=50, diameter=2, natural_frequency=0.75, mass_per_length=1250, log_decrement=0.1)
    for approach in (1, 2):
        assert en1991_crosswind(reg, approach, mean_speed_top=6.0, **common).amplitude == 0.0
    with pytest.raises(ValueError, match="1 or 2"):
        en1991_crosswind(reg, 3, **common)


# ------------------------------------------------------------- benchmark cases


def test_steps_reproduce_force_and_spread(results):
    for result in results.values():
        assert sum(result.shares.values()) == pytest.approx(1.0)
        high, low = result.multipliers[result.max_basis], result.multipliers[result.min_basis]
        product = math.prod(high[s] / low[s] for s in bm.STEPS)
        assert product == pytest.approx(result.ratio, rel=1e-9)


def test_ship_force_hand_calc(results, reg):
    # hh = 10: (0.5 x 40 / 10)^(2/7) = 1.219014; 0.5^(2/7) = 0.820335
    # Cyw = 0.92 (1.219014 x 600 + 0.820335 x 2300) / 2900 = 0.830595
    # F = 0.5 x 1.221 x 30.8667^2 x 0.830595 x 2900 = 1401.0 kN
    row = results["ship"].table.rows[0]
    assert bm.MooredShip().drag(reg) == pytest.approx(0.830595, rel=1e-5)
    assert row["F_kN"] == pytest.approx(1401.0, abs=0.2)
    # 1 h by the Durst curve: force factor 1 / 1.328^2 = 0.567027
    assert results["ship"].table.rows[3]["F_kN"] / row["F_kN"] == pytest.approx(0.567027, rel=1e-5)


def test_topsides_mid_layer_hand_calc(results):
    # 1 h static: C = 0.0573 sqrt(1 + 0.15 x 35) = 0.143250; factor over the three 200 m2 layers:
    # z = 22.5: 1 + C x 0.810930 = 1.116166; 27.5: 1.144912; 32.5: 1.168843; squares sum 3.922830
    # F = 0.5 x 1.2198 x 35^2 x 200 x 3.922830 = 586.17 kN
    assert results["topsides"].table.rows[0]["F_kN"] == pytest.approx(586.17, abs=0.05)


def test_stack_vortex_check_goes_through_the_runner(reg):
    en, dnv = bm.stack_vortex_table(reg=reg).rows
    n1 = bm.Stack().natural_frequency(reg)
    assert en["U_cr_m_s"] == pytest.approx(n1 * 2 / 0.18)
    assert dnv["U_cr_m_s"] == pytest.approx(n1 * 2 / 0.2)
    assert en["lock_in"] and dnv["lock_in"]
    # Re at onset (0.8 Ucr = 4 f D) with nu = 1.45e-5: 4 x 0.762083 x 2^2 / 1.45e-5 = 8.409e5.
    assert dnv["Re_onset"] == pytest.approx(4.0 * n1 * 2.0**2 / 1.45e-5)
    # A heavy, wide stack with Re_onset >= 5e5 passes the DNV Scruton limit; EN has no such limit.
    wide = bm.Stack(diameter=2.5, attached_mass=5000.0)
    en, dnv = bm.stack_vortex_table(wide, reg).rows
    n1 = wide.natural_frequency(reg)
    assert dnv["Re_onset"] == pytest.approx(4.0 * n1 * 2.5**2 / 1.45e-5) and dnv["Re_onset"] > 5e5
    assert dnv["Sc"] > 15.0 and not dnv["lock_in"] and en["lock_in"]
    # Review finding on PR #5029 (DNV-RP-C205 9.5.4.8): Ks >= 15 exempts only above Re 5e5.
    # The heavy 2 m stack has Sc 32.2 but Re_onset = 4 x 0.239062 x 4 / 1.45e-5 = 2.638e5,
    # so no exemption is taken and the investigation flag stays set.
    heavy = bm.Stack(attached_mass=6000.0)
    en, dnv = bm.stack_vortex_table(heavy, reg).rows
    assert dnv["Sc"] > 15.0 and dnv["Re_onset"] == pytest.approx(2.638e5, rel=1e-3)
    assert dnv["lock_in"] and en["lock_in"]


def _as_3_s(wind, reg):
    """The same wind given as its Durst 3 s gust."""
    curve = GustCurveModel.from_sourced("durst", reg["durst.asce7.curve"])
    return DesignWind(curve.convert(wind.speed, wind.period, "3 s"), "3 s", wind.height)


def test_en_and_asce_results_do_not_depend_on_the_stated_wind_period(reg):
    # Both bases convert with the Durst curve, so the 3 s form is the same storm. The DNV and
    # API rows use their own conversion models and do change with the stated period.
    stack, rack = bm.Stack(), bm.PipeRack()
    for run, case in ((bm.run_stack, stack), (bm.run_pipe_rack, rack)):
        gust = replace(case, wind=_as_3_s(case.wind, reg))
        for a, b in zip(run(case, reg).table.rows[:2], run(gust, reg).table.rows[:2]):
            assert b["F_kN"] == pytest.approx(a["F_kN"], rel=1e-9), a["basis"]


def test_crosswind_does_not_depend_on_the_stated_wind_period(reg):
    # 5 m/s as a 10 min mean is below onset; read as a raw speed its 3 s gust would exceed it.
    for speed, sheds in ((5.0, False), (28.0, True)):
        stack = bm.Stack(wind=DesignWind(speed, "10 min", 10.0))
        gust = replace(stack, wind=_as_3_s(stack.wind, reg))
        for a, b in zip(bm.stack_crosswind(stack, reg), bm.stack_crosswind(gust, reg)):
            assert (a.amplitude > 0.0) is sheds
            assert b.amplitude == pytest.approx(a.amplitude, rel=1e-9)


@pytest.mark.parametrize("height,period", [(50.0, 5.0), (60.0, 15.0)])
def test_stack_gust_period_follows_the_height(reg, height, period):
    # API RP 2A-WSD 2.3.2.b.3: 5 s total-load gust up to 50 m, 15 s above.
    rows = {r["basis"]: r for r in bm.run_stack(bm.Stack(height=height), reg).table.rows}
    assert rows["API RP 2A-WSD"]["period_s"] == rows["DNV-RP-C205"]["period_s"] == period


def test_shielding_rules(reg):
    none, table, only = (bm.run_pipe_rack(reg=reg, shielding=r).table.rows for r in bm.SHIELDING_RULES)
    for a, b, c in zip(none, table, only):
        assert c["F_kN"] < b["F_kN"] < a["F_kN"]
    with pytest.raises(ValueError, match="rule must be"):
        bm.run_pipe_rack(reg=reg, shielding="guess")


def test_register_values_all_carry_a_page_or_clause(reg):
    held = [k for k in reg.keys() if reg[k].available]
    assert len(held) > 40
    for key in held:
        assert any(ch.isdigit() for ch in reg[key].source.locator), key


def test_page_tables_match_the_code(reg):
    text = PAGE.read_text(encoding="utf-8")
    assert render(text, blocks(reg)) == text, "run python -m digitalmodel.wind.benchmark_report"
