"""Flow-regime check for the laminar swab/surge law (#9683).

Expected values are computed here from SI first principles with exact unit
factors (NIST SP 811 (2008), App. B.8), not from the module's constants:
the Newtonian-equivalent viscosity of a Bingham slot flow,
``48 mu_a v / D^2 = 48 PV v / D^2 + 6 tau_y / D``, gives
``mu_a = PV + tau_y D / (8 v)`` and ``Re = rho v D / mu_a``.
The critical value 2100 is an assumption (Newtonian laminar limit), not a
drilling-standard criterion.
"""

import json
import math

import pytest

from digitalmodel.well.drilling.swab_surge import DEFAULT_CRITICAL_REYNOLDS, SwabSurge
from digitalmodel.well.workflow import run_swab_surge

FT, INCH, LBF = 0.3048, 0.0254, 4.4482216152605
KG_M3_PER_PPG = 0.45359237 / 3.785411784e-3
PA_PER_YP = LBF / (100 * FT**2)  # 1 lbf/100 ft^2 in Pa

# Issue #9683 example: 5-in closed pipe in 8.5-in hole, 10,000 ft, 12 ppg,
# PV 30 cP, YP 15 lbf/100 ft^2, Kc 0.45, pore 11 ppg, fracture 13.5 ppg.
ISSUE = dict(pipe_od=5.0, pipe_id=4.276, hole_diameter=8.5, mud_weight=12.0,
             tvd=10_000.0, plastic_viscosity=30.0, yield_point=15.0,
             clinging_constant=0.45)


def si_reynolds(mw, pv, yp, gap_in, v_e_ft_min):
    rho, d, v = mw * KG_M3_PER_PPG, gap_in * INCH, v_e_ft_min * FT / 60
    mu_a = pv * 1e-3 + yp * PA_PER_YP * d / (8 * v)
    return rho * v * d / mu_a


def si_critical_trip_speed(mw, pv, yp, gap_in, factor, re_c=2100.0):
    lo, hi = 1e-9, 1e6  # effective velocity bracket, ft/min
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if si_reynolds(mw, pv, yp, gap_in, mid) < re_c:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi) / factor


def test_issue_example_limits_lie_beyond_laminar_flow():
    calc = SwabSurge(**ISSUE)
    limit = calc.max_safe_trip_speed(11.0, 13.5)
    # Laminar-law limits quoted in the issue are unchanged.
    assert round(limit.swab_limited_ft_min, 1) == 763.1
    assert round(limit.surge_limited_ft_min, 1) == 1412.0
    factor = 0.45 + 25 / (8.5**2 - 25)
    expected = si_critical_trip_speed(12.0, 30.0, 15.0, 3.5, factor)
    assert limit.critical_trip_speed_ft_min == pytest.approx(expected, rel=1e-3)
    assert round(limit.critical_trip_speed_ft_min) == 285  # issue: "about 285"
    assert limit.swab_laminar_valid is False
    assert limit.surge_laminar_valid is False
    assert limit.swab_screened_ft_min == limit.critical_trip_speed_ft_min
    assert limit.surge_screened_ft_min == limit.critical_trip_speed_ft_min
    assert limit.governing_screened_ft_min == limit.critical_trip_speed_ft_min
    assert limit.governing_ft_min == limit.swab_limited_ft_min  # legacy field kept


def test_issue_formula_in_field_units_gives_the_same_critical_speed():
    # The issue's form: Re = 928 rho V (D) / (PV + 5 YP D / V), V in ft/s.
    calc = SwabSurge(**ISSUE)
    crit = calc.critical_trip_speed()
    v_s = calc.effective_velocity(crit) / 60
    re_issue = 928 * 12.0 * v_s * 3.5 / (30.0 + 5 * 15.0 * 3.5 / v_s)
    assert re_issue == pytest.approx(2100.0, rel=2e-3)


def test_reynolds_number_matches_si_and_equals_critical_at_critical_speed():
    calc = SwabSurge(**ISSUE)
    for speed in (50.0, 200.0, 900.0):
        v_e = calc.effective_velocity(speed)
        assert calc.annular_reynolds_number(speed) == pytest.approx(
            si_reynolds(12.0, 30.0, 15.0, 3.5, v_e), rel=1e-3)
    crit = calc.critical_trip_speed(3000.0)
    assert calc.annular_reynolds_number(crit) == pytest.approx(3000.0, rel=1e-12)


def test_newtonian_fluid_critical_speed_is_closed_form():
    section = {**ISSUE, "yield_point": 0.0}
    calc = SwabSurge(**section)
    rho, d = 12.0 * KG_M3_PER_PPG, 3.5 * INCH
    v_e = 2100.0 * 30.0e-3 / (rho * d) / FT * 60  # ft/min
    factor = 0.45 + 25 / (8.5**2 - 25)
    assert calc.critical_trip_speed() == pytest.approx(v_e / factor, rel=1e-6)


def test_drilling_report_case_swab_limit_is_laminar_and_surge_limit_is_not():
    # H10 of the drilling module report: 14 ppg, PV 20, YP 15, 5 in x 8.5 in,
    # 20,000 ft, pore 13.5, fracture 16 ppg.
    calc = SwabSurge(pipe_od=5.0, pipe_id=4.0, hole_diameter=8.5, mud_weight=14.0,
                     tvd=20_000.0, plastic_viscosity=20.0, yield_point=15.0)
    limit = calc.max_safe_trip_speed(13.5, 16.0)
    assert round(limit.swab_limited_ft_min, 3) == 171.157
    assert round(limit.surge_limited_ft_min, 3) == 3091.525
    assert limit.swab_laminar_valid is True
    assert limit.surge_laminar_valid is False
    assert limit.swab_screened_ft_min == limit.swab_limited_ft_min
    assert limit.surge_screened_ft_min == limit.critical_trip_speed_ft_min
    assert limit.governing_screened_ft_min == limit.swab_limited_ft_min


def test_flow_regime_reports_and_stays_json_safe():
    calc = SwabSurge(**ISSUE)
    crit = calc.critical_trip_speed()
    below, above = calc.flow_regime(0.9 * crit), calc.flow_regime(-1.1 * crit)
    assert below["regime"] == "laminar" and below["laminar_model_valid"] is True
    assert above["regime"] == "beyond_laminar" and above["laminar_model_valid"] is False
    assert above["trip_speed_ft_min"] == pytest.approx(1.1 * crit)
    assert below["critical_reynolds"] == DEFAULT_CRITICAL_REYNOLDS == 2100.0
    rest = calc.flow_regime(0.0)
    assert rest["annular_reynolds_number"] == 0.0
    assert rest["apparent_viscosity_cp"] is None  # yield stress, no shear
    json.dumps(rest, allow_nan=False)
    inviscid = SwabSurge(**{**ISSUE, "plastic_viscosity": 0.0, "yield_point": 0.0})
    moving = inviscid.flow_regime(60.0)
    assert moving["annular_reynolds_number"] is None
    assert moving["laminar_model_valid"] is False
    json.dumps(moving, allow_nan=False)


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf, True, "2100"])
def test_invalid_critical_reynolds_is_refused(bad):
    calc = SwabSurge(**ISSUE)
    with pytest.raises((TypeError, ValueError)):
        calc.critical_trip_speed(bad)
    with pytest.raises((TypeError, ValueError)):
        calc.max_safe_trip_speed(11.0, 13.5, critical_reynolds=bad)


def test_workflow_reports_regime_and_downgrades_a_pass(tmp_path):
    section = {k: v for k, v in ISSUE.items()}
    cfg = {"swab_surge": {
        "section": section,
        "trip": {"trip_speed_ft_min": 400.0},
        "window": {"pore_pressure_emw_ppg": 11.0, "fracture_emw_ppg": 13.5},
        "outputs": {"directory": str(tmp_path)},
    }}
    out = run_swab_surge(cfg)
    result = out["swab_surge"]["result"]
    assert result["flow_regime"]["laminar_model_valid"] is False
    assert result["kick_at_trip_speed"] is False  # laminar law says inside window
    assert out["screening_status"] == "warning"
    assert "critical trip speed" in out["screening_reason"]
    assert result["safe_trip_speed"]["governing_screened_ft_min"] == pytest.approx(
        result["flow_regime"]["critical_trip_speed_ft_min"])
    cfg["swab_surge"]["trip"]["trip_speed_ft_min"] = 100.0
    out = run_swab_surge(cfg)
    assert out["screening_status"] == "pass"
    assert out["swab_surge"]["result"]["flow_regime"]["regime"] == "laminar"
