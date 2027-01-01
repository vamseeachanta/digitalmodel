# ABOUTME: Tests for IMO IS Code 2008 Part A 2.3 weather criterion (issue #4926).
# ABOUTME: Table values, a hand-checked worked case, an independent integration and fail-closed inputs.
"""IS Code 2008 Part A 2.3 weather criterion tests.

Table values are the IS Code 2008 (Res. MSC.267(85)) Tables 2.3.4-1 to
2.3.4-4, intermediate values by linear interpolation as the Code directs.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture import imo_weather_criterion as wc


# -- tables -----------------------------------------------------------------------

@pytest.mark.parametrize("b_over_d,x1", [
    (2.0, 1.00), (2.4, 1.00), (2.5, 0.98), (2.75, 0.94), (3.0, 0.90),
    (3.3, 0.84), (3.4, 0.82), (3.45, 0.81), (3.5, 0.80), (4.2, 0.80),
])
def test_x1_table(b_over_d, x1):
    assert wc.factor_x1(b_over_d * 6.0, 6.0) == pytest.approx(x1, abs=1e-12)


@pytest.mark.parametrize("cb,x2", [
    (0.40, 0.75), (0.45, 0.75), (0.475, 0.785), (0.55, 0.89), (0.62, 0.958),
    (0.675, 0.985), (0.70, 1.00), (0.85, 1.00),
])
def test_x2_table(cb, x2):
    assert wc.factor_x2(cb) == pytest.approx(x2, abs=1e-12)


@pytest.mark.parametrize("ratio,k", [
    (0.0, 1.00), (0.5, 0.99), (1.0, 0.98), (1.25, 0.965), (2.25, 0.835),
    (3.0, 0.74), (3.75, 0.71), (4.0, 0.70), (6.0, 0.70),
])
def test_k_table_from_bilge_keel_area(ratio, k):
    # Ak * 100 / (Lwl * B) = ratio with Lwl = 100 m and B = 20 m.
    ak = ratio * 100.0 * 20.0 / 100.0
    assert wc.factor_k("round", ak, 100.0, 20.0) == pytest.approx(k, abs=1e-12)


def test_k_sharp_bilge_and_plain_round_bilge():
    assert wc.factor_k("sharp", None, 100.0, 20.0) == 0.7
    assert wc.factor_k("round", 0.0, 100.0, 20.0) == 1.0
    with pytest.raises(ValueError):
        wc.factor_k("round", None, 100.0, 20.0)
    with pytest.raises(ValueError):
        wc.factor_k("flat", 0.0, 100.0, 20.0)


@pytest.mark.parametrize("period,s", [
    (4.0, 0.100), (6.0, 0.100), (6.5, 0.099), (7.5, 0.0955), (10.0, 0.079),
    (13.0, 0.059), (15.0, 0.0485), (17.0, 0.041), (19.0, 0.0365),
    (20.0, 0.035), (25.0, 0.035),
])
def test_s_table(period, s):
    assert wc.factor_s(period) == pytest.approx(s, abs=1e-12)


def test_lever_roll_and_period_formulas():
    # lw1 = 504 * 1200 * 8 / (1000 * 9.81 * 8000) = 4 838 400 / 78 480 000.
    assert wc.wind_lever_lw1_m(504.0, 1200.0, 8.0, 8000.0) == pytest.approx(
        4838400.0 / 78480000.0, rel=1e-12)
    assert wc.roll_factor_r(7.5, 6.0) == pytest.approx(0.88)
    # C = 0.373 + 0.023 * 20/6 - 0.043 * 1 = 0.406667; T = 2 C B / sqrt(1.5).
    assert wc.roll_period_estimate_s(20.0, 6.0, 100.0, 1.5) == pytest.approx(
        13.281677716, rel=1e-9)
    assert wc.roll_angle_phi1_deg(1.0, 1.0, 1.0, 1.0, 0.04) == pytest.approx(21.8)


# -- hand-checked worked case ---------------------------------------------------------

GZ_ANGLES = [0, 10, 20, 30, 40, 50, 60]
GZ_VALUES = [0.0, 0.26, 0.55, 0.80, 0.90, 0.80, 0.50]


def worked_inputs(**overrides):
    """Synthetic ship, not a real vessel; every value is stated."""
    data = dict(
        heel_deg=GZ_ANGLES, gz_m=GZ_VALUES, displacement_t=8000.0,
        windage_area_m2=1200.0, windage_lever_m=8.0, lwl_m=100.0,
        beam_m=20.0, draft_m=6.0, block_coefficient=0.62, kg_m=7.5,
        gm_m=1.5, deck_edge_immersion_deg=25.0, downflooding_angle_deg=45.0,
        bilge="round", bilge_keel_area_m2=30.0,
    )
    data.update(overrides)
    return data


def test_hand_checked_worked_case():
    """Hand calculation of IS Code 2008 Part A 2.3 for the synthetic ship.

    lw1 = 504*1200*8/(1000*9.81*8000) = 0.061651 m; lw2 = 1.5 lw1 = 0.092477 m.
    B/d = 3.3333 -> X1 = 0.86 - (0.1333/0.2)*0.04 = 0.833333.
    CB = 0.62 -> X2 = 0.95 + 0.4*0.02 = 0.958.
    Ak*100/(L*B) = 30*100/2000 = 1.5 -> k = 0.95.
    OG = 7.5 - 6 = 1.5 m -> r = 0.73 + 0.6*1.5/6 = 0.88.
    C = 0.406667, T = 2*0.406667*20/sqrt(1.5) = 13.2817 s
    -> s = 0.065 - (1.2817/2)*0.012 = 0.057310.
    phi1 = 109*0.95*0.833333*0.958*sqrt(0.88*0.057310) = 18.5648 deg.
    GZ is 0.026 m/deg on 0-10 deg, so phi0 = 0.061651/0.026 = 2.3712 deg
    (limit min(16, 0.8*25) = 16 deg) and the lw2 intercept is
    0.092477/0.026 = 3.5568 deg. Roll start = 2.3712 - 18.5648 = -16.1936 deg.
    Windward GZ by symmetry: GZ(-16.1936) = -(0.26 + 0.029*6.1936) = -0.43961 m.
    a [m*deg] = 6.1936*((0.09248+0.43961)+(0.09248+0.26))/2
              + 0.09248*13.5568 - 0.013*(3.5568^2 - 100) = 2.73934 + 2.38923
    a = 5.12857 deg*m = 0.089510 m*rad.
    phi2 = min(50, 45, phi_c) = 45 deg (GZ stays above lw2 to 60 deg).
    b [m*deg] = 0.013*(100 - 3.5568^2) + 4.05 + 6.75 + 8.5 + 4.375
              - 0.09248*(45 - 3.5568) = 20.9780 m*deg = 0.366135 m*rad.
    b >= a and phi0 <= 16 deg: PASS.
    """
    result = wc.imo_weather_criterion(**worked_inputs())
    v = result["values"]
    assert result["status"] == "PASS" and result["pass"] is True
    assert v["lw1_m"] == pytest.approx(0.0616514, rel=1e-5)
    assert v["lw2_m"] == pytest.approx(0.0924771, rel=1e-5)
    assert v["x1"] == pytest.approx(0.833333, rel=1e-6)
    assert v["x2"] == pytest.approx(0.958)
    assert v["k"] == pytest.approx(0.95)
    assert v["r"] == pytest.approx(0.88)
    assert v["roll_period_s"] == pytest.approx(13.28168, rel=1e-6)
    assert v["s"] == pytest.approx(0.0573099, rel=1e-5)
    assert v["phi1_deg"] == pytest.approx(18.5648, abs=1e-4)
    assert v["phi0_deg"] == pytest.approx(2.37121, abs=1e-5)
    assert v["phi0_limit_deg"] == 16.0
    assert v["lw2_intercept_deg"] == pytest.approx(3.55681, abs=1e-5)
    assert v["roll_start_deg"] == pytest.approx(-16.1936, abs=1e-4)
    assert v["phi_c_deg"] is None and v["phi2_deg"] == 45.0
    assert v["area_a_m_rad"] == pytest.approx(0.0895104, rel=1e-5)
    assert v["area_b_m_rad"] == pytest.approx(0.366135, rel=1e-5)
    assert v["warnings"] == []
    assert [c["key"] for c in result["checks"]] == [
        "imo_weather_phi0", "imo_weather_area_b_ge_a"]


def _dense_area(f, lo, hi, n=200000):
    """Independent midpoint-rule integral in m*rad, used only as a cross-check."""
    h = (hi - lo) / n
    return sum(f(lo + (i + 0.5) * h) for i in range(n)) * math.radians(h)


def test_areas_match_independent_integration_with_phi_c():
    """A falling curve gives a second intercept phi_c below 50 deg and phi_f."""
    angles = [0, 5, 10, 15, 20, 25, 30, 35, 40]
    gz = [0.0, 0.10, 0.19, 0.24, 0.25, 0.22, 0.16, 0.08, -0.02]
    result = wc.imo_weather_criterion(**worked_inputs(
        heel_deg=angles, gz_m=gz, gm_m=1.15, windage_area_m2=1500.0,
        downflooding_angle_deg=60.0))
    v = result["values"]
    lw2 = v["lw2_m"]

    def curve(phi):
        sign = -1.0 if phi < 0 else 1.0
        return sign * _interp(angles, gz, abs(phi))

    # phi_c on the 30-35 segment: 0.16 - 0.016*(phi-30) = lw2.
    assert v["phi_c_deg"] == pytest.approx(30 + (0.16 - lw2) / 0.016, abs=1e-9)
    assert v["phi2_deg"] == pytest.approx(v["phi_c_deg"])
    a = _dense_area(lambda p: lw2 - curve(p), v["roll_start_deg"],
                    v["lw2_intercept_deg"])
    b = _dense_area(lambda p: curve(p) - lw2, v["lw2_intercept_deg"], v["phi2_deg"])
    assert v["area_a_m_rad"] == pytest.approx(a, rel=1e-6)
    assert v["area_b_m_rad"] == pytest.approx(b, rel=1e-6)
    assert result["status"] == ("PASS" if b >= a and v["phi0_deg"] <= 16 else "FAIL")


def _interp(xs, ys, x):
    for x0, x1, y0, y1 in zip(xs, xs[1:], ys, ys[1:]):
        if x0 <= x <= x1:
            return y0 + (x - x0) / (x1 - x0) * (y1 - y0)
    raise ValueError(x)


def test_explicit_windward_points_match_symmetric_extension():
    neg = [-a for a in GZ_ANGLES[:0:-1]]
    full_angles = neg + GZ_ANGLES
    full_gz = [-g for g in GZ_VALUES[:0:-1]] + GZ_VALUES
    mirrored = wc.imo_weather_criterion(**worked_inputs())
    explicit = wc.imo_weather_criterion(**worked_inputs(
        heel_deg=full_angles, gz_m=full_gz))
    assert explicit["values"]["area_a_m_rad"] == pytest.approx(
        mirrored["values"]["area_a_m_rad"], rel=1e-12)


def test_supplied_roll_period_and_sharp_bilge():
    result = wc.imo_weather_criterion(**worked_inputs(
        roll_period_s=8.0, bilge="sharp", bilge_keel_area_m2=None))
    v = result["values"]
    assert v["roll_period_source"] == "supplied"
    assert v["s"] == 0.093 and v["k"] == 0.7
    assert v["phi1_deg"] == pytest.approx(
        109 * 0.7 * v["x1"] * 0.958 * math.sqrt(0.88 * 0.093))


# -- FAIL cases -----------------------------------------------------------------------

def test_phi0_above_deck_edge_limit_fails():
    # Deck edge 2.5 deg -> limit 2.0 deg < phi0 = 2.371 deg.
    result = wc.imo_weather_criterion(**worked_inputs(deck_edge_immersion_deg=2.5))
    phi0 = next(c for c in result["checks"] if c["key"] == "imo_weather_phi0")
    assert result["values"]["phi0_limit_deg"] == pytest.approx(2.0)
    assert phi0["status"] == "FAIL"
    assert result["status"] == "FAIL" and result["pass"] is False


def test_area_b_less_than_a_fails():
    # Large windage and a low downflooding angle shrink b below a.
    result = wc.imo_weather_criterion(**worked_inputs(
        windage_area_m2=4000.0, downflooding_angle_deg=12.0))
    v = result["values"]
    assert v["area_b_m_rad"] < v["area_a_m_rad"]
    assert result["status"] == "FAIL"


def test_lw1_above_gz_everywhere_fails():
    result = wc.imo_weather_criterion(**worked_inputs(windage_area_m2=2.0e5))
    assert result["status"] == "FAIL"
    assert result["checks"][0]["value"] is None


def test_lw2_above_gz_max_fails_with_no_area_b():
    # lw1 below GZ max (0.9 m) but lw2 = 1.5 lw1 above it.
    area = 0.7 * 1000 * 9.81 * 8000 / (504 * 8)
    result = wc.imo_weather_criterion(**worked_inputs(
        windage_area_m2=area, deck_edge_immersion_deg=89.0))
    assert result["values"]["lw2_intercept_deg"] is None
    assert result["values"]["area_b_m_rad"] == 0.0
    assert result["status"] == "FAIL"


def test_data_basis_warnings_do_not_change_status():
    result = wc.imo_weather_criterion(**worked_inputs(beam_m=22.0, draft_m=6.0,
                                                      kg_m=10.0))
    assert any("B/d" in w for w in result["values"]["warnings"])
    assert any("KG/d" in w for w in result["values"]["warnings"])
    assert result["status"] in ("PASS", "FAIL")


# -- fail-closed (#3284) -----------------------------------------------------------------

REQUIRED = ("heel_deg", "gz_m", "displacement_t", "windage_area_m2",
            "windage_lever_m", "lwl_m", "beam_m", "draft_m", "block_coefficient",
            "kg_m", "gm_m", "deck_edge_immersion_deg", "downflooding_angle_deg",
            "bilge", "bilge_keel_area_m2")


@pytest.mark.parametrize("key", REQUIRED)
@pytest.mark.parametrize("bad", [None, float("nan"), float("inf"), True, "1"])
def test_missing_or_invalid_input_is_not_evaluated(key, bad):
    result = wc.imo_weather_criterion(**worked_inputs(**{key: bad}))
    assert result["status"] == "NOT_EVALUATED"
    assert result["pass"] is False
    assert result["checks"] == []


@pytest.mark.parametrize("key", ["displacement_t", "windage_area_m2",
                                 "windage_lever_m", "draft_m",
                                 "deck_edge_immersion_deg",
                                 "downflooding_angle_deg"])
@pytest.mark.parametrize("bad", [0.0, -1.0])
def test_non_positive_input_is_not_evaluated(key, bad):
    result = wc.imo_weather_criterion(**worked_inputs(**{key: bad}))
    assert result["status"] == "NOT_EVALUATED"
    assert key in result["reason"]


@pytest.mark.parametrize("cb", [0.0, -0.5, 1.2])
def test_block_coefficient_domain(cb):
    assert wc.imo_weather_criterion(
        **worked_inputs(block_coefficient=cb))["status"] == "NOT_EVALUATED"


def test_reduced_wind_pressure_needs_basis():
    no_basis = wc.imo_weather_criterion(**worked_inputs(wind_pressure_pa=300.0))
    assert no_basis["status"] == "NOT_EVALUATED"
    with_basis = wc.imo_weather_criterion(**worked_inputs(
        wind_pressure_pa=300.0, wind_pressure_basis="restricted service, flag letter"))
    assert with_basis["status"] in ("PASS", "FAIL")
    assert with_basis["values"]["lw1_m"] == pytest.approx(
        0.0616514 * 300.0 / 504.0, rel=1e-5)


def test_non_positive_gm_without_roll_period_is_not_evaluated():
    assert wc.imo_weather_criterion(**worked_inputs(gm_m=0.0))["status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("period", [0.0, -3.0, float("nan")])
def test_invalid_roll_period(period):
    assert wc.imo_weather_criterion(
        **worked_inputs(roll_period_s=period))["status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("angles,gz,fragment", [
    ([0, 10], [0, 0.26], "3 points"),
    ([0, 10, 10, 20], [0, 0.2, 0.2, 0.5], "increasing"),
    ([5, 10, 20, 60], [0.1, 0.26, 0.55, 0.5], "start"),
    ([0, 10, 20, 60], [0.05, 0.26, 0.55, 0.5], "windward"),
    ([-5, 0, 10, 20, 60], [-0.13, 0, 0.26, 0.55, 0.5], "windward roll"),
    ([0, 10, 20, 30], [0, 0.26, 0.55, 0.8], "extend the curve"),
])
def test_curve_coverage_is_not_evaluated(angles, gz, fragment):
    result = wc.imo_weather_criterion(**worked_inputs(heel_deg=angles, gz_m=gz))
    assert result["status"] == "NOT_EVALUATED"
    assert fragment in result["reason"]


# -- compliance.py aggregate ---------------------------------------------------------

def _vessel(**weather_overrides):
    weather = {
        "windage_area_m2": 1200.0, "windage_lever_m": 8.0, "kg_m": 7.5,
        "deck_edge_immersion_deg": 25.0, "downflooding_angle_deg": 45.0,
        "bilge": "round", "bilge_keel_area_m2": 30.0,
    }
    weather.update(weather_overrides)
    return {"angles_deg": GZ_ANGLES, "gz_m": GZ_VALUES, "gm_m": 1.5,
            "lwl_m": 100.0, "beam_m": 20.0, "draft_m": 6.0,
            "displacement_tonnes": 8000.0, "cb": 0.62, "imo_weather": weather}


def test_compliance_row_matches_direct_evaluation():
    from digitalmodel.naval_architecture.compliance import run_compliance_checks

    report = run_compliance_checks(_vessel())
    row = report["checks"][1]
    assert row["code"] == "IMO-IS-2008" and "Part A 2.3" in row["name"]
    direct = wc.imo_weather_criterion(**worked_inputs())
    assert row["status"] == direct["status"] == "PASS"
    assert row["values"]["area_a_m_rad"] == direct["values"]["area_a_m_rad"]


@pytest.mark.parametrize("weather", [None, {}, float("nan"), {"bogus": 1}])
def test_compliance_without_weather_inputs_is_not_evaluated(weather):
    from digitalmodel.naval_architecture.compliance import (
        check_imo_weather, run_compliance_checks)

    vessel = _vessel()
    vessel["imo_weather"] = weather
    report = run_compliance_checks(vessel)
    row = report["checks"][1]
    assert row["status"] == "NOT_EVALUATED" and row["pass"] is False
    assert report["overall_pass"] is False
    assert check_imo_weather(GZ_ANGLES, GZ_VALUES, 1.5, 100.0, 20.0, 6.0,
                             8000.0, 0.62, weather)["status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("gm", [0, -0.1])
def test_supplied_period_still_requires_positive_gm(gm):
    result = wc.imo_weather_criterion(**worked_inputs(roll_period_s=15, gm_m=gm))
    assert result["status"] == "NOT_EVALUATED"
    assert "gm_m" in result["reason"]


def test_weather_equilibrium_precedes_vanishing_stability():
    result = wc.imo_weather_criterion(**worked_inputs(
        heel_deg=list(range(0, 81, 10)), gz_m=[0, .17, .36, .52, .51, .31, 0, -.18, -.31],
        displacement_t=10000, windage_lever_m=10, lwl_m=120, block_coefficient=.68,
        kg_m=8, gm_m=1, deck_edge_immersion_deg=20, downflooding_angle_deg=50,
        bilge_keel_area_m2=48, roll_period_s=15))
    assert result["status"] == "PASS"
    # Linear intercept on [0, 10] and trapezoids split at each GZ knot.
    values = result["values"]
    assert values["phi0_deg"] == pytest.approx(3.6266, abs=.0001)
    assert values["area_a_m_rad"] == pytest.approx(.051418, abs=1e-6)
    assert values["area_b_m_rad"] == pytest.approx(.223013, abs=1e-6)


def test_windward_equilibrium_requires_a_bracket():
    angles = [-5, 0, 10, 20, 30, 40, 50, 60]
    gz = [.10, .23, .49, .78, .95, 1.03, .91, .61]
    # IS Code 2.3.1-2.3.2. On [-10, -5], GZ rises 0.13 m in 5 degrees.
    lever = 504 * 1200 * 8 / (1000 * 9.81 * 8000)
    phi0 = -10 + (lever + .03) * 5 / .13
    assert phi0 < angles[0] and lever < min(gz)
    full = wc.imo_weather_criterion(**worked_inputs(
        heel_deg=[-30, -20, -10] + angles, gz_m=[-.57, -.32, -.03] + gz))
    assert full["status"] == "PASS"
    assert full["values"]["phi0_deg"] == pytest.approx(phi0)
    short = wc.imo_weather_criterion(**worked_inputs(heel_deg=angles, gz_m=gz))
    assert short["status"] == "NOT_EVALUATED"
    assert short["values"]["phi0_deg"] is None and not short["checks"]
    assert "windward" in short["reason"]


def test_weather_rejects_hidden_or_missing_values_and_accepts_integer_angles():
    for bad in (np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
                np.ma.masked, np.bool_(True), True, 1j, np.nan, None, "bad"):
        for key in ("gm_m", "wind_pressure_pa", "bilge_keel_area_m2"):
            result = wc.imo_weather_criterion(**worked_inputs(**{key: bad}))
            assert result["status"] == "NOT_EVALUATED"
        result = wc.imo_weather_criterion(**worked_inputs(gz_m=[0, bad, *GZ_VALUES[2:]]))
        assert result["status"] == "NOT_EVALUATED"
    for missing in ([None] * len(GZ_ANGLES), np.ma.masked_all(len(GZ_ANGLES))):
        result = wc.imo_weather_criterion(**worked_inputs(gz_m=missing))
        assert result["status"] == "NOT_EVALUATED"
    result = wc.imo_weather_criterion(**worked_inputs(
        heel_deg=np.array(GZ_ANGLES, dtype=np.int32), displacement_t=np.int32(8000)))
    assert result["status"] == "PASS"


def test_masked_integer_heel_withholds_weather_decision():
    angles = [0, np.ma.array(10, mask=True), *GZ_ANGLES[2:]]
    result = wc.imo_weather_criterion(**worked_inputs(heel_deg=angles))
    assert result["status"] == "NOT_EVALUATED"
    assert "heel_deg" in result["reason"]
