"""Follow-up to #8838 (after-merge read): one test group per review point."""

import datetime
import math
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.wind import benchmarks as bm, mooring as m, mooring_figures as mf, pressure_chain as pc
from digitalmodel.wind import pressure_figures as pf, spread as sp, tubular_vortex as tv
from digitalmodel.wind.comparison import DesignWind, WindBasis, evaluate_basis
from digitalmodel.wind.sources import load_register

#: Inputs every numeric argument refuses (#8838 read, input domain).
BAD_NUMBERS = [True, np.bool_(True), math.nan, math.inf, None, np.timedelta64(5, "s"),
               datetime.timedelta(seconds=5), 3 + 0j, "16.5", np.ma.masked]


@pytest.fixture(scope="module")
def reg():
    return load_register()


# ---------------------------------------------------------------- 1. iterator elements


def _dnv_plan(reg, stack):
    return next(p for p in bm.stack_bases(stack, reg) if p.name.startswith("DNV"))


def test_iterator_elements(reg):
    # Default stack, DNV-RP-C205 basis: main gives 50,887.019 N for a list and an iterator.
    stack = bm.Stack()
    plan = _dnv_plan(reg, stack)
    listed = sp.decompose(plan.build, stack.wind, stack.elements())
    once = sp.decompose(plan.build, stack.wind, iter(stack.elements()))
    assert listed[0] == pytest.approx(50887.019, abs=0.001)
    assert once[0] == pytest.approx(listed[0], rel=1e-12)
    assert once[1] == pytest.approx(listed[1], rel=1e-12)


def test_numpy_integer_speed(reg):
    stack = bm.Stack(wind=DesignWind(np.int64(30), "1 h", 10))
    plan = _dnv_plan(reg, stack)
    as_float = replace(stack.wind, speed=30.0)
    assert sp.decompose(plan.build, stack.wind, stack.elements())[0] == pytest.approx(
        sp.decompose(plan.build, as_float, stack.elements())[0], rel=1e-12)


@pytest.mark.parametrize("bad", BAD_NUMBERS + [0, -1])
def test_decompose_speed_domain(reg, bad):
    stack = bm.Stack()
    with pytest.raises((TypeError, ValueError)):
        sp.decompose(_dnv_plan(reg, stack).build, replace(stack.wind, speed=bad), stack.elements())


@pytest.mark.parametrize("bad", BAD_NUMBERS + [-1])
def test_decompose_area_domain(reg, bad):
    stack = bm.Stack()
    elements = stack.elements()
    elements[0] = replace(elements[0], projected_area=bad)
    with pytest.raises((TypeError, ValueError)):
        sp.decompose(_dnv_plan(reg, stack).build, stack.wind, iter(elements))


@pytest.mark.parametrize("elements", [[], iter([])])
def test_decompose_no_elements(reg, elements):
    stack = bm.Stack()
    with pytest.raises(ValueError, match="projected area"):
        sp.decompose(_dnv_plan(reg, stack).build, stack.wind, elements)


# ---------------------------------------------------------------- 2. regime on the crossed speed


def test_crossed_dnv_reynolds(reg):
    # Durst-crossed DNV strip 1: 14.071718 m/s x 1 m / 1.45e-5 m2/s = 970,463 <= 1e6 (6.7.1.5).
    stack = bm.Stack(height=60, diameter=1, wind=DesignWind(16.5, 3, 10))
    with pytest.raises(ValueError, match="Re > 1e6"):
        sp.run_spread(sp.stack_structure(reg, stack), sp.averaging_models(reg))


def test_crossed_asce_pressure(reg):
    # Froya-crossed ASCE strip 1: q = 0.613 x 15.35756^2 = 144.58 Pa, D sqrt(q) = 4.810 <= 5.3;
    # the Durst speed 18.42179 m/s gives 5.769 and passes.
    stack = bm.Stack(height=12, diameter=0.4, wind=DesignWind(14, 600, 10))
    structure = sp.stack_structure(reg, stack)
    code = next(c for c in structure.bases if c.plan.name.startswith("ASCE"))
    models = {mo.key: mo.model for mo in sp.averaging_models(reg)}
    durst = sp.crossed_build(code.plan.build, structure.design, models["durst"], structure.splits)
    assert sp.decompose(durst, structure.design, structure.elements)[0] > 0
    froya = sp.crossed_build(code.plan.build, structure.design, models["dnv"], structure.splits)
    with pytest.raises(ValueError, match="5.3"):
        sp.decompose(froya, structure.design, structure.elements)


def test_regime_sees_final_speed(reg):
    seen = []
    durst = next(mo.model for mo in sp.averaging_models(reg) if mo.key == "durst")
    basis = WindBasis("x", "1 h", durst, 1.25, 1.0, regime=lambda u, q: seen.append((u, q)))
    structure = bm.Element("e", 10.0, 1.0)
    row = evaluate_basis(basis, DesignWind(20.0, "1 h", 10.0), structure)
    assert seen == [(row["U_z_m_s"], row["q_Pa"])]
    assert row["q_Pa"] == pytest.approx(0.5 * 1.25 * 20.0**2)


def test_default_stack_unchanged(reg):
    runs = sp.run_spread(sp.stack_structure(reg), sp.averaging_models(reg)).runs
    assert len(runs) == 12
    native = next(r for r in runs if r.code == "DNV-RP-C205" and r.native)
    assert native.force_kN == pytest.approx(50.887019, abs=1e-6)


# ---------------------------------------------------------------- 3. ballast-only and hull-only ships


def test_ballast_draft_in_shallow_water():
    # 7 m ballast draft in 10 m of water. UFC Eq. 4-2 with MEG4 q10 = 0.64 U^2:
    # 0.64 x 30.86664^2 x 0.92 x (3450 x 0.75^(2/7) + 600 x 2.5^(2/7)) = 2,219.977 kN.
    cell = pc.wind_force_matrix(pc.Ship(water_depth=10), True)[0]
    assert cell["F_kN"] == pytest.approx(2219.977, abs=0.001)
    with pytest.raises(ValueError, match="draft exceeds water depth"):
        pc.wind_force_matrix(pc.Ship(water_depth=10))


def test_hull_only_ship():
    # 0.64 x 30.86664^2 x 0.92 x 2300 x 0.5^(2/7) = 1,058.439 kN.
    cell = pc.wind_force_matrix(pc.Ship(superstructure_area=0, superstructure_height=0))[0]
    assert cell["F_kN"] == pytest.approx(1058.439, abs=0.001)
    with pytest.raises(ValueError, match="superstructure_height"):
        pc.wind_force_matrix(pc.Ship(superstructure_area=600, superstructure_height=0))


def test_numpy_integer_ship():
    assert pc.wind_force_matrix(pc.Ship(water_depth=np.int64(10)), np.bool_(True))[0]["F_kN"] == pytest.approx(
        2219.977, abs=0.001)


@pytest.mark.parametrize("field", ["water_depth", "ballast_draft", "superstructure_area", "superstructure_height"])
@pytest.mark.parametrize("bad", BAD_NUMBERS + [-1])
def test_ship_domain(field, bad):
    with pytest.raises((TypeError, ValueError)):
        pc.wind_force_matrix(pc.Ship(**{field: bad}), True)


@pytest.mark.parametrize("ballast", [1, "yes", None, math.nan])
def test_ballast_flag(ballast):
    with pytest.raises(TypeError, match="ballast"):
        pc.wind_force_matrix(pc.Ship(), ballast)


# ---------------------------------------------------------------- 4. both knot definitions


@pytest.mark.parametrize("knot", [bm.KNOT, m.KNOT])
def test_quoted_knots(knot):
    svg = mf.mixup_figure(m.mixup_trace(60 * knot), speed_kn=60)
    assert "60 kn read as a 30 s mean" in svg


def test_numpy_integer_knots():
    assert "60 kn" in mf.mixup_figure(m.mixup_trace(60 * m.KNOT), speed_kn=np.int64(60))


@pytest.mark.parametrize("bad", BAD_NUMBERS[:2] + BAD_NUMBERS[2:4] + BAD_NUMBERS[5:] + [0, 61, 60.001])
def test_quoted_knots_domain(bad):
    with pytest.raises((TypeError, ValueError)):
        mf.mixup_figure(m.mixup_trace(60 * m.KNOT), speed_kn=bad)


# ---------------------------------------------------------------- 5. current averaging caption


def test_current_caption():
    # DNV-RP-C205 (2010) 4.1.7.2, p45: 10 min and longer suffices for mean currents;
    # dynamic response periods need short averaging periods.
    svg = pf.chain_chart()
    assert "at least ten minutes" not in svg
    assert "mean current" in svg and "10 min or longer" in svg and "shorter means" in svg


# ---------------------------------------------------------------- 6. unconfirmed clauses marked assumed


def test_assumed_clauses(reg):
    assert "assumed pending verification" in reg["loads.asce7.chimney_cf"].source.note
    assert "assumed pending verification" in " ".join(tv.screen_vortex_bands.__doc__.split())
    page = (Path(__file__).resolve().parents[2] / "docs/domains/wind/loads-as-pressure.md").read_text(encoding="utf-8")
    assert "(alpha 0.01; attributed to API RP 2SK B.1, p59, assumed pending verification)" in page
    assert "(B.1, p59; attribution\nassumed pending verification)" in page
