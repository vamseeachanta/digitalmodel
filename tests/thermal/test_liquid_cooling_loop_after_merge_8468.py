"""After-merge review of #8468: the pump point of the liquid cooling loop (#8058).

1. A pump point is reported only where the parallel split at the pump flow
   has an equal-drop solution. A CDU rated loss used to be added to an
   unestablished branch drop and gave a false flow pass.
2. An exact pump crossing at the Re 2300 jump of a series pipe lies at one end
   of the final bisection bracket; both ends are checked, so it is found.

Comparators: Hagen-Poiseuille / Colebrook-White with Darcy-Weisbach and the
square law dp = dp_rated (Q / Q_rated)^2, worked in this file.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.thermal.liquid_cooling_loop import liquid_cooling_loop_screen, water_properties


def _colebrook(re: float, rel: float) -> float:
    if re < 2300.0:
        return 64.0 / re
    x = 8.0
    for _ in range(200):
        x = -2.0 * math.log10(rel / 3.7 + 2.51 * x / re)
    return 1.0 / x**2


def _segment_dp(q, length, d, rho, mu):
    v = q / (math.pi * d * d / 4.0)
    return _colebrook(rho * v * d / mu, 0.0) * length / d * rho * v * v / 2.0


def _seg(length, d):
    return {"length_m": length, "diameter_m": d, "roughness_m": 0.0}


CDU = [{"name": "CDU", "pressure_drop_kpa": 1.0, "rated_flow_lpm": 3.0, "source": "test"}]
TWO_BRANCH = dict(coolant="water", supply_temp_c=30.0, target_dt_c=10.0,
                  branch_segments=[[_seg(10.0, 0.025)], [_seg(20.0, 0.025)]], k_factors=[0.0, 0.0],
                  pump_curve=[(0.0, 1.1), (40.0, 1.1)], rated_losses=CDU)


def test_unestablished_split_at_the_pump_flow_gives_no_pump_point():
    # The bisected pump flow is 3.105214756 L/min. The CDU takes 1 x (3.105214756 / 3)^2
    # = 1.071373187 kPa, leaving 0.028626813 kPa; the 10 m branch then needs 0.041641152 kPa
    # (Colebrook, Re above 2300) and the 20 m branch 0.028626813 kPa (laminar): no equal drop.
    r = liquid_cooling_loop_screen(it_load_kw=2.0, **TWO_BRANCH)
    assert r["pump"] is None
    assert any(f.startswith("parallel split has no equal-drop solution at the pump flow 3.105 L/min")
               for f in r["flags"])
    assert any("pump operating point" in x and "parallel split" in x for x in r["not_established"])
    # The same split screened as a design flow is not established either.
    at_op = liquid_cooling_loop_screen(it_load_kw=2.0 * 3.105214756 / r["flow"]["total_lpm"],
                                       **{k: v for k, v in TWO_BRANCH.items() if k != "pump_curve"})
    assert at_op["hydraulics"]["split_established"] is False
    assert at_op["hydraulics"]["loop_pressure_drop_kpa"] is None
    q_lpm = 3.105214756
    assert 1.0 * (q_lpm / 3.0) ** 2 == pytest.approx(1.071373187, rel=1e-9)


def test_single_branch_with_the_cdu_keeps_its_pump_point():
    # One branch has no split to fail. The crossing is at 2.906 L/min (Re 3409 in 25 mm,
    # Colebrook), so 1.1 kPa = CDU square law + Darcy-Weisbach of the 20 m branch.
    kw = dict(TWO_BRANCH, branch_segments=[[_seg(20.0, 0.025)]], k_factors=[0.0])
    r = liquid_cooling_loop_screen(it_load_kw=2.0, **kw)
    pump = r["pump"]
    assert pump is not None
    assert pump["flow_lpm"] == pytest.approx(2.9055437, rel=1e-6)
    p = water_properties(35.0)
    q = pump["flow_lpm"] / 60000.0
    pipe = _segment_dp(q, 20.0, 0.025, p["density_kg_m3"], p["dynamic_viscosity_pa_s"]) / 1000.0
    assert pipe + (pump["flow_lpm"] / 3.0) ** 2 == pytest.approx(1.1, rel=1e-6)
    assert pump["meets_required_flow"] is True


EXACT = dict(coolant={"density_kg_m3": 1000.0, "cp_j_kgk": 4180.0, "dynamic_viscosity_pa_s": 0.001,
                      "source": "test"},
             supply_temp_c=30.0, target_dt_c=10.0, branch_segments=[[_seg(0.01, 0.01)]], k_factors=[0.0],
             series_segments=[_seg(100.0, 0.035)])
EXACT_KW = 2.6427862800160744
EXACT_KPA = 0.30230119467975824


def test_exact_crossing_at_the_series_re_2300_jump_is_found():
    r = liquid_cooling_loop_screen(it_load_kw=EXACT_KW, **EXACT,
                                   pump_curve=[(0.0, EXACT_KPA), (20.0, EXACT_KPA)])
    q_lpm = r["flow"]["total_lpm"]
    q = q_lpm / 60000.0
    # Design flow: 2642.786 W / (4180 x 10) kg/s at 1000 kg/m3 = 3.793473129 L/min, Re 2300 in 35 mm.
    assert q_lpm == pytest.approx(3.793473129209676, rel=1e-12)
    assert 4.0 * 1000.0 * q / (math.pi * 0.035 * 0.001) == pytest.approx(2300.0, rel=1e-12)
    branch = _segment_dp(q, 0.01, 0.01, 1000.0, 0.001) / 1000.0
    series = _segment_dp(q, 100.0, 0.035, 1000.0, 0.001) / 1000.0
    assert branch == pytest.approx(0.010605882075, rel=1e-9)
    assert series == pytest.approx(0.291695312605, rel=1e-9)
    assert branch + series == pytest.approx(EXACT_KPA, rel=1e-9)
    pump = r["pump"]
    assert pump is not None
    assert pump["flow_lpm"] == pytest.approx(q_lpm, rel=1e-12)
    assert pump["pressure_kpa"] == EXACT_KPA
    assert pump["residual_kpa"] <= 1e-6 * EXACT_KPA
    assert pump["meets_required_flow"] is True
    assert pump["flow_margin_pct"] == pytest.approx(0.0, abs=1e-9)
    assert not any("pump operating point" in x for x in r["not_established"])


@pytest.mark.parametrize("bad", [
    float("nan"), np.float64("nan"), float("inf"), True, np.bool_(True), np.ma.masked, None,
    datetime.timedelta(seconds=1), np.timedelta64(1, "s"), datetime.datetime(2026, 1, 1),
    np.datetime64("2026-01-01"), 1 + 0j, np.complex128(1), "1.1", "1.1 kPa",
])
@pytest.mark.parametrize("where", ["pump_flow", "pump_pressure", "rated_dp", "rated_flow", "load"])
def test_inputs_of_the_pump_point_refuse_non_real_values(where, bad):
    kw = dict(EXACT, it_load_kw=EXACT_KW, pump_curve=[(0.0, EXACT_KPA), (20.0, EXACT_KPA)],
              rated_losses=[{"name": "QD", "pressure_drop_kpa": 0.0, "rated_flow_lpm": 1.0, "source": "t"}])
    if where == "pump_flow":
        kw["pump_curve"] = [(bad, EXACT_KPA), (20.0, EXACT_KPA)]
    elif where == "pump_pressure":
        kw["pump_curve"] = [(0.0, bad), (20.0, EXACT_KPA)]
    elif where == "rated_dp":
        kw["rated_losses"] = [dict(kw["rated_losses"][0], pressure_drop_kpa=bad)]
    elif where == "rated_flow":
        kw["rated_losses"] = [dict(kw["rated_losses"][0], rated_flow_lpm=bad)]
    else:
        kw["it_load_kw"] = bad
    with pytest.raises((ValueError, TypeError)):
        liquid_cooling_loop_screen(**kw)


def test_missing_pump_pressure_column_is_refused():
    with pytest.raises(ValueError, match="pump_curve"):
        liquid_cooling_loop_screen(it_load_kw=EXACT_KW, **EXACT, pump_curve=[(0.0,), (20.0,)])


def test_numpy_integer_inputs_match_float_inputs():
    kw = dict(TWO_BRANCH, branch_segments=[[_seg(20.0, 0.025)]], k_factors=[0.0])
    ref = liquid_cooling_loop_screen(it_load_kw=2.0, **kw)
    kw["pump_curve"] = [(np.int64(0), np.float64(1.1)), (np.int32(40), np.float64(1.1))]
    kw["rated_losses"] = [dict(CDU[0], pressure_drop_kpa=np.int16(1), rated_flow_lpm=np.uint8(3))]
    r = liquid_cooling_loop_screen(it_load_kw=np.int64(2), supply_temp_c=np.int32(30),
                                   **{k: v for k, v in kw.items() if k != "supply_temp_c"})
    assert r["pump"]["flow_lpm"] == ref["pump"]["flow_lpm"]
