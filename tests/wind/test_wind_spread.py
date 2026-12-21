"""Tests of the phase 3 spread runner (issue #4974).

Each check is a hand calculation written out below, or a consistency check
against the phase 2 results that the spread runner must reproduce.
"""

from __future__ import annotations

import math
import statistics
from pathlib import Path

import pytest

from digitalmodel.wind import benchmarks as bm
from digitalmodel.wind import coefficients as co
from digitalmodel.wind import spread as sp
from digitalmodel.wind.comparison import DesignWind, WindBasis
from digitalmodel.wind.gust import asce7_flexible_gust_factor, en1991_cscd
from digitalmodel.wind.profiles import PowerLawProfile
from digitalmodel.wind.sources import load_register
from digitalmodel.wind.spread_report import LOOKUP_PAGE, SPREAD_PAGE, lookup_blocks, render, spread_blocks

ROOT = Path(__file__).resolve().parents[2]


@pytest.fixture(scope="module")
def reg():
    return load_register()


@pytest.fixture(scope="module")
def results(reg):
    return sp.run_all(reg)


@pytest.fixture(scope="module")
def models(reg):
    return sp.averaging_models(reg)


# ----------------------------------------------------------------- the runner


def test_every_code_basis_meets_every_averaging_model(results, models):
    expected = {"stack": 4, "pipe_rack": 4, "ship": 3, "topsides": 6}
    for key, result in results.items():
        pairs = {(r.code, r.model) for r in result.runs}
        assert len(result.runs) == len(pairs) == expected[key] * len(models)


def test_phase2_pairings_reproduce_the_phase2_forces(reg, results):
    phase2 = bm.run_all(reg)
    for key in ("stack", "pipe_rack", "topsides"):
        forces = {row["basis"]: row["F_kN"] for row in phase2[key].table.rows}
        native = [r for r in results[key].runs if r.native]
        assert {r.code for r in native} == set(forces)
        for run in native:
            assert run.force_kN == pytest.approx(forces[run.code], rel=1e-9)


def test_ship_runs_match_the_phase2_ship_bases(reg, results):
    # Phase 2 rows "1 min, Durst" and "1 h, Froya" are the runs (1 min, Durst curve) and (1 h, Froya, DNV).
    phase2 = {row["basis"]: row["F_kN"] for row in bm.run_ship(reg=reg).table.rows}
    runs = {(r.code, r.model): r.force_kN for r in results["ship"].runs}
    assert runs[("1 min", "Durst curve")] == pytest.approx(phase2["1 min, Durst"], rel=1e-9)
    assert runs[("1 h", "Froya, DNV")] == pytest.approx(phase2["1 h, Froya"], rel=1e-9)
    assert runs[("30 s (MEG4, UFC)", "Froya, API")] == pytest.approx(phase2["30 s (MEG4, UFC)"], rel=1e-9)


def test_steps_multiply_to_the_force(results):
    for result in results.values():
        s = result.structure
        f0 = sum(0.5 * sp.RHO0 * s.design.speed**2 * e.projected_area for e in s.elements) / 1e3
        for run in result.runs:
            assert f0 * math.prod(run.multipliers.values()) == pytest.approx(run.force_kN, rel=1e-9)


def test_shares_sum_to_one_and_name_the_largest_jump(results):
    for result in results.values():
        assert sum(result.shares.values()) == pytest.approx(1.0, abs=1e-9)
        assert result.shares[result.largest_jump] == max(result.shares.values())


def test_min_median_max(results):
    stack = results["stack"]
    forces = sorted(r.force_kN for r in stack.runs)
    # 12 runs: the median is the mean of the 6th and 7th forces.
    assert stack.median() == pytest.approx(0.5 * (forces[5] + forces[6]))
    assert stack.median() == pytest.approx(statistics.median(forces))
    assert (stack.minimum(), stack.maximum()) == (forces[0], forces[-1])
    assert stack.ratio == pytest.approx(forces[-1] / forces[0])
    # Equal forces (within 1e-6) are a tie; the phase 2 pairing is reported.
    assert stack.lowest.force_kN == pytest.approx(forces[0], rel=1e-6) and stack.lowest.native
    assert stack.highest.force_kN == pytest.approx(forces[-1], rel=1e-6) and stack.highest.native


def test_in_setting_runs_use_the_onshore_model_onshore(results):
    assert {r.model for r in results["stack"].in_setting} == {"Durst curve"}
    assert {r.model for r in results["topsides"].in_setting} == {"Froya, DNV", "Froya, API"}
    assert len(results["ship"].in_setting) == len(results["ship"].runs)


def test_ship_spread_comes_only_from_averaging(results):
    ship = results["ship"]
    assert ship.largest_jump == sp.AVERAGING
    assert ship.shares[sp.AVERAGING] == pytest.approx(1.0)


# ----------------------------------------------------------------- the steps


def test_averaging_step_is_the_squared_conversion_ratio(reg, results, models):
    # ASCE 7-02 on the stack, design wind 28 m/s as a 10 min mean at 10 m, converted to 3 s.
    # Durst curve (ASCE 7-02 Fig. C6-2): U3/U3600 = 1.521, U600/U3600 = 1.065
    #   -> (1.521 / 1.065)^2 = 2.0397
    run = next(r for r in results["stack"].runs if r.code == "ASCE 7-02" and r.model == "Durst curve")
    assert run.multipliers[sp.AVERAGING] == pytest.approx((1.521 / 1.065) ** 2, rel=1e-9)
    dnv = next(m.model for m in models if m.key == "dnv")
    run = next(r for r in results["stack"].runs if r.code == "ASCE 7-02" and r.model == "Froya, DNV")
    assert run.multipliers[sp.AVERAGING] == pytest.approx((dnv.convert(28.0, "10 min", "3 s", 10.0) / 28.0) ** 2)


def test_swapping_the_model_changes_only_the_averaging_step(results):
    for result in results.values():
        for code in {r.code for r in result.runs}:
            runs = [r for r in result.runs if r.code == code]
            for step in sp.STEPS:
                if step == sp.AVERAGING:
                    continue
                values = [r.multipliers[step] for r in runs]
                assert max(values) == pytest.approx(min(values), rel=1e-9), (result.structure.key, code, step)


def test_froya_height_profile_keeps_the_froya_height_ratio(models):
    # U(t, z) / U(t, 10) at fixed U0 = 30 m/s, t = 60 s, z = 40 m:
    #   C = 0.0573 sqrt(1 + 0.148 x 30) = 0.0573 x 2.33238 = 0.133645
    #   I(z) = 0.06 (1 + 0.043 x 30) (z/10)^-0.22 = 0.1374 x 4^-0.22 = 0.1015855, I(10) = 0.1374
    #   ratio = (1 + C ln 4)(1 - 0.41 I(z) ln(60/3600)) / (1 - 0.41 I(10) ln(60/3600))
    dnv = next(m.model for m in models if m.key == "dnv")
    c = 0.0573 * math.sqrt(1 + 0.148 * 30)
    iz, i10 = 0.06 * (1 + 0.043 * 30) * 4 ** -0.22, 0.06 * (1 + 0.043 * 30)
    expected = (1 + c * math.log(4)) * (1 - 0.41 * iz * math.log(60 / 3600)) / (1 - 0.41 * i10 * math.log(60 / 3600))
    profile = sp.FroyaHeightProfile(dnv, 30.0, "1 min")
    assert profile.speed(20.0, 10.0, 40.0) / 20.0 == pytest.approx(expected, rel=1e-12)


def test_en_cscd_splits_into_cs_and_cd(reg):
    # EN 1991-1-4 (6.2) and (6.3): cs = (1 + 7 Iv sqrt(B2)) / (1 + 7 Iv),
    # cd = (1 + 2 kp Iv sqrt(B2 + R2)) / (1 + 7 Iv sqrt(B2)); cs x cd is (6.1).
    r = en1991_cscd(reg, co.EN1991Profile.from_register(reg), basic_speed=28.0, height=60.0, width=10.0,
                    natural_frequency=1000 * 10 / 60**2, log_decrement=0.02)
    iv = r.turbulence_intensity
    assert r.size_factor == pytest.approx((1 + 7 * iv * math.sqrt(r.background)) / (1 + 7 * iv))
    cd = (1 + 2 * r.peak_factor * iv * math.sqrt(r.background + r.resonance)) / (1 + 7 * iv * math.sqrt(r.background))
    assert r.dynamic_factor == pytest.approx(cd)
    assert r.size_factor * r.dynamic_factor == pytest.approx(r.value)


def test_asce_gf_splits_into_background_and_resonance():
    # Eq. 6-8 with R = 0 is 0.925 (1 + 1.7 Iz gQ Q) / (1 + 1.7 gv Iz), gQ = gv = 3.4.
    exposure = dict(alpha_bar=0.153846, b_bar=0.65, c=0.20, l_ft=500.0, eps_bar=0.2, z_min_ft=15.0)
    g = asce7_flexible_gust_factor(gust_speed=40.0, height=50.0, width=2.0, depth=2.0, natural_frequency=0.8,
                                   damping_ratio=0.01, exposure=exposure)
    iz, q = g.turbulence_intensity, math.sqrt(g.background)
    assert g.quasi_static == pytest.approx(0.925 * (1 + 1.7 * iz * 3.4 * q) / (1 + 1.7 * 3.4 * iz))
    assert g.quasi_static * g.dynamic_factor == pytest.approx(g.value)
    assert g.dynamic_factor > 1.0


def test_stack_dynamic_factor_is_the_resonant_part(reg, results):
    dyn = bm.stack_dynamics(bm.Stack(), reg)
    runs = {r.code: r for r in results["stack"].runs if r.model == "Durst curve"}
    assert runs["EN 1991-1-4"].multipliers[sp.DYNAMIC] == pytest.approx(dyn.cscd / dyn.cs)
    assert runs["ASCE 7-02"].multipliers[sp.DYNAMIC] == pytest.approx(dyn.gust_factor / dyn.gust_quasi_static)
    assert runs["DNV-RP-C205"].multipliers[sp.DYNAMIC] == 1.0


def test_unknown_factor_is_an_error(reg, models):
    basis = WindBasis("x", "3 s", models[0].model, 1.225, 1.0, PowerLawProfile("flat", 0.0), {"mystery": 1.1})
    plan = bm.BenchmarkBasis("x", lambda e: (basis, e.height))
    structure = sp.Structure("x", "x", sp.ONSHORE, DesignWind(30.0, "3 s", 10.0), [bm.Element("e", 10.0, 1.0)],
                             [sp.CodeBasis(plan, None)], {})
    with pytest.raises(ValueError, match="mystery"):
        sp.run_spread(structure, models)


def test_split_parts_must_multiply_to_the_factor(reg, models):
    basis = WindBasis("x", "3 s", models[0].model, 1.225, 1.0, PowerLawProfile("flat", 0.0), {"cscd": 1.2})
    plan = bm.BenchmarkBasis("x", lambda e: (basis, e.height))
    structure = sp.Structure("x", "x", sp.ONSHORE, DesignWind(30.0, "3 s", 10.0), [bm.Element("e", 10.0, 1.0)],
                             [sp.CodeBasis(plan, None)], {"cscd": {"cs": 0.9, "cd": 1.2}})
    with pytest.raises(ValueError, match="multiply"):
        sp.run_spread(structure, models)


# ----------------------------------------------------------------- 1 m2 lookup


def _lookup(reg):
    return {(r.code, r.stated): r for r in sp.lookup_table(reg)}


def test_lookup_en_category_ii_hand_calc(reg):
    # cr(10) = 0.19 ln(10/0.05) = 1.006680; Iv = 1/ln(200) = 0.188739
    # K = rho/rho0 x (1 + 7 Iv) cr^2 = 1.25/1.225 x 2.321173 x 1.013405 = 2.400280 (10 min stated)
    # 3 s stated: x (1.065/1.521)^2 (Durst) = 1.176849
    cr, iv = 0.19 * math.log(200.0), 1.0 / math.log(200.0)
    k10 = 1.25 / 1.225 * (1 + 7 * iv) * cr**2
    rows = _lookup(reg)
    assert rows[("EN 1991-1-4, category II", "10 min")].k_min == pytest.approx(k10, rel=1e-6)
    assert k10 == pytest.approx(2.40028, rel=1e-5)
    assert rows[("EN 1991-1-4, category II", "3 s")].k_max == pytest.approx(k10 * (1.065 / 1.521) ** 2, rel=1e-6)


def test_lookup_asce_hand_calc(reg):
    # Kz(10 m) = 2.01 (10 / 274.32)^(2/9.5) = 1.001141; K = 1.226/1.225 x Kz x 0.85 (3 s stated)
    kz = 2.01 * (10.0 / (900 * 0.3048)) ** (2 / 9.5)
    row = _lookup(reg)[("ASCE 7-02, exposure C", "3 s")]
    assert row.k_min == row.k_max == pytest.approx(1.226 / 1.225 * kz * 0.85, rel=1e-6)


def test_lookup_unit_where_the_code_period_is_the_stated_one(reg):
    rows = _lookup(reg)
    # API member: 3 s stated and used; only the density differs from rho0.
    assert rows[("API RP 2A-WSD, member", "3 s")].k_min == pytest.approx(1.2198 / 1.225, rel=1e-9)
    assert rows[("API RP 2A-WSD, global, with waves, static", "1 h")].k_max == pytest.approx(1.2198 / 1.225)


def test_lookup_offshore_uses_only_offshore_models(reg):
    for row in sp.lookup_table(reg):
        if row.setting == sp.OFFSHORE:
            assert "Durst curve" not in row.models
        if row.setting == sp.ONSHORE:
            assert row.models == ("Durst curve",)
        assert row.k_min <= row.k_max


# ----------------------------------------------------------------- pages


def test_pages_match_the_code(reg):
    for page, parts in ((SPREAD_PAGE, spread_blocks(reg)), (LOOKUP_PAGE, lookup_blocks(reg))):
        text = (ROOT / page).read_text(encoding="utf-8")
        assert render(text, parts) == text, "run python -m digitalmodel.wind.spread_report"
