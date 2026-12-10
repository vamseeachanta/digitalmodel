"""Mudmat bearing capacity against printed examples and exact plasticity solutions.

Sources:
- NAVFAC SP-2209-OCN, Handbook for Marine Geotechnical Engineering (2012), Section
  4.4, Problems 1 and 2 (printed numbers), and Equation 4-22.
- Exact solution for a strip on undrained soil under inclined load (Green, 1954):
  V/(A su) = 1 + pi - asin(h) + sqrt(1 - h**2), with h = H/(A su).
- Exact solution for a strip on weightless frictional soil with surcharge and an
  inclined load (Prandtl and Reissner stress field).

The module uses the Brinch Hansen (1970) factors, so these are independent checks.
"""

import json
import math
from pathlib import Path

import pytest

from digitalmodel.geotechnical.cfg_workflows import MudmatBearingCapacityWorkflow
from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity

FT = 0.3048  # m
LB = 4.4482216e-3  # kN
PSF = LB / FT**2  # kPa
PCF = LB / FT**3  # kN/m3


def _undrained(horizontal, **changes):
    inputs = dict(width_b_m=4.0, length_l_m=8.0, embedment_depth_m=0.0,
                  condition="undrained", submerged_unit_weight_kn_m3=6.0,
                  vertical_load_kn=100.0, undrained_shear_strength_kpa=10.0,
                  horizontal_load_kn=horizontal)
    return mudmat_bearing_capacity(**(inputs | changes))


def test_handbook_problem_1_clay_with_mooring_line_load():
    """13 ft square base, 1.3 ft deep, su 359 psf, Fn 67,500 lb, H 20,000 lb.

    Printed: e = 1.55 ft, B' = 9.9 ft, A' = 128.8 ft2, ic = 0.868, sc = 1.148,
    dc = 1.051, Qu = 259,260 lb. Qu includes side friction on the keys,
    52 ft * 1.3 ft * 173/3 psf = 3,898 lb, which this function does not have.
    The handbook uses another form for each factor, so 3% is allowed on the total.
    """
    result = mudmat_bearing_capacity(
        width_b_m=13 * FT, length_l_m=13 * FT, embedment_depth_m=1.3 * FT,
        condition="undrained", submerged_unit_weight_kn_m3=28 * PCF,
        vertical_load_kn=67_500 * LB, moment_knm=104_320 * LB * FT,
        undrained_shear_strength_kpa=359 * PSF, horizontal_load_kn=20_000 * LB)
    assert result.effective_width_m / FT == pytest.approx(9.9, rel=0.002)
    assert result.effective_area_m2 / FT**2 == pytest.approx(128.8, rel=0.001)
    assert result.inclination_factors["ic"] == pytest.approx(0.868, rel=0.015)
    assert result.shape_factors["sc"] == pytest.approx(1.148, rel=0.01)
    assert result.depth_factors["dc"] == pytest.approx(1.051, rel=0.01)
    assert result.vertical_capacity_kn / LB == pytest.approx(259_260 - 3_898, rel=0.03)


@pytest.mark.parametrize("mobilised,exact", [
    # h, then 1 + pi - asin(h) + sqrt(1 - h**2) by hand
    (0.25, 4.8572), (0.50, 4.4840), (0.75, 3.9550), (0.90, 3.4577), (1.0, 2.5708),
])
def test_undrained_inclination_against_exact_strip_solution(mobilised, exact):
    """The factor never exceeds the exact solution and is within 3% of it."""
    base_resistance = 10.0 * 4.0 * 8.0  # su * B * L in kN
    factor = _undrained(mobilised * base_resistance).inclination_factors["ic"]
    strip = 5.14159 * factor
    assert strip <= exact * 1.0001
    assert strip == pytest.approx(exact, rel=0.03)


def test_base_about_to_slide_keeps_half_the_vertical_capacity():
    """At H = A su the exact strip solution is 1 + pi/2, half of 2 + pi."""
    centred = _undrained(0.0).vertical_capacity_kn
    assert _undrained(320.0).vertical_capacity_kn == pytest.approx(centred / 2, rel=1e-12)


@pytest.mark.parametrize("phi_deg,load_ratio,exact_iq", [
    # Exact N = cos(d) * (cos(d) + sqrt(sin(phi)**2 - sin(d)**2)) / (1 - sin(phi))
    #           * exp((pi - d - asin(sin(d)/sin(phi))) * tan(phi)), tan(d) = H/V.
    (30.0, 0.2, 0.666),  # 12.25 / 18.40
    (35.0, 20_000 / 75_100, 0.546),  # 18.20 / 33.30, the load of handbook Problem 2
])
def test_drained_overburden_factor_against_exact_solution(phi_deg, load_ratio, exact_iq):
    """The factor is below the exact value and within 15% of it."""
    result = mudmat_bearing_capacity(
        4.0, 8.0, 1.0, "drained", 9.0, 1000.0, friction_angle_deg=phi_deg,
        horizontal_load_kn=load_ratio * 1000.0)
    assert 0.85 * exact_iq <= result.inclination_factors["iq"] <= exact_iq


def test_handbook_problem_2_sand_factors_are_an_upper_bound():
    """Printed iq = 0.617 and igamma = 0.452 for H = 20,000 lb and V = 75,100 lb.

    Brinch Hansen by hand: H/V = 0.26631; iq = 0.866844**5 = 0.4894;
    igamma = 0.813582**5 = 0.3565. Both are lower than the handbook's values.
    """
    result = mudmat_bearing_capacity(
        4.0, 4.0, 0.5, "drained", 9.4, 75_100 * LB, friction_angle_deg=35.0,
        horizontal_load_kn=20_000 * LB)
    factors = result.inclination_factors
    assert factors["iq"] == pytest.approx(0.4894, abs=2e-4)
    assert factors["igamma"] == pytest.approx(0.3565, abs=2e-4)
    assert factors["iq"] < 0.617 and factors["igamma"] < 0.452


def test_drained_total_hand_calculation_with_cohesion():
    """phi = 30 deg, c' = 5 kPa, 4 m x 8 m, D = 1 m, 9 kN/m3, V = 2000, H = 300 kN.

    Nq = 18.4011, Nc = 30.1396, Ngamma = 15.0698 (tan = 0.577350).
    A c' cot = 32 * 5 * 1.732051 = 277.128; ratio = 300/2277.128 = 0.131745.
    iq = 0.934127**5 = 0.711268; igamma = 0.907778**5 = 0.616456;
    ic = 0.711268 - 0.288732/17.4011 = 0.694675.
    sc = 1 + 0.5 * 18.4011/30.1396 = 1.305265; sq = 1.288675; sgamma = 0.8.
    dq = 1 + 2 * 0.577350 * 0.25 * 0.25 = 1.072169; dc = 1.072169 + 0.072169/17.4011 = 1.076316.
    c term 5 * 30.1396 * 1.305265 * 1.076316 * 0.694675 = 147.07
    q term 9 * 18.4011 * 1.288675 * 1.072169 * 0.711268 = 162.75
    g term 0.5 * 9 * 4 * 15.0698 * 0.8 * 0.616456 = 133.77
    """
    result = mudmat_bearing_capacity(
        4.0, 8.0, 1.0, "drained", 9.0, 2000.0, friction_angle_deg=30.0,
        effective_cohesion_kpa=5.0, horizontal_load_kn=300.0)
    assert result.q_ult_kpa == pytest.approx(147.07 + 162.75 + 133.77, rel=2e-4)


@pytest.mark.parametrize("phi_deg", [0.01, 1.0, 5.0, 10.0, 20.0, 30.0, 35.0])
def test_cohesion_depth_factor_matches_handbook_form(phi_deg):
    """Equation 4-22 writes the factor as 1 + 2*(1 - sin phi)**2 * k * Nq/Nc.

    k is D/B here and arctan(D/B) in the handbook. Nq and Nc are the textbook values.
    """
    phi = math.radians(phi_deg)
    nq = math.exp(math.pi * math.tan(phi)) * (1 + math.sin(phi)) / (1 - math.sin(phi))
    nc = (nq - 1) / math.tan(phi)
    result = mudmat_bearing_capacity(4.0, 4.0, 2.0, "drained", 8.0, 1000.0,
                                     friction_angle_deg=phi_deg)
    assert result.depth_factors["dc"] == pytest.approx(
        1 + 2 * (1 - math.sin(phi)) ** 2 * 0.5 * nq / nc, rel=1e-9)


def test_cohesion_depth_factor_is_continuous_at_zero_friction():
    """Undrained value at D/B = 1 is 1.40; the earlier code gave 3.00 at 0.01 deg."""
    undrained = _undrained(0.0, embedment_depth_m=4.0).depth_factors["dc"]
    nearly = mudmat_bearing_capacity(4.0, 8.0, 4.0, "drained", 8.0, 1000.0,
                                     friction_angle_deg=0.01).depth_factors["dc"]
    assert undrained == pytest.approx(1.4)
    assert nearly == pytest.approx(undrained, rel=0.02)


@pytest.mark.parametrize("condition", ["undrained", "drained"])
def test_capacity_falls_steadily_with_horizontal_load(condition):
    capacities = [
        mudmat_bearing_capacity(
            4.0, 8.0, 0.5, condition, 8.0, 500.0, undrained_shear_strength_kpa=10.0,
            friction_angle_deg=30.0, horizontal_load_kn=h).vertical_capacity_kn
        for h in range(0, 281, 40)]
    assert all(b < a for a, b in zip(capacities, capacities[1:]))


def test_no_bearing_capacity_once_the_base_slides():
    result = _undrained(321.0)  # su * A = 320 kN
    assert result.vertical_capacity_kn == 0.0
    assert "slides" in result.notes[-1]
    with pytest.raises(ValueError, match="horizontal_load_kn must be nonnegative"):
        _undrained(-1.0)


def test_workflow_uses_horizontal_load_in_bearing_and_names_sliding(tmp_path):
    def run(horizontal):
        cfg = {"_config_dir_path": tmp_path, "mudmat_bearing_capacity": {
            "foundation": {"width_B_m": 4.0, "length_L_m": 8.0},
            "soil": {"condition": "undrained", "submerged_unit_weight_kN_m3": 6.0,
                     "undrained_shear_strength_kpa": 10.0},
            "loads": {"vertical_kN": 500.0, "horizontal_kN": horizontal}}}
        out = MudmatBearingCapacityWorkflow().router(cfg)
        return out["mudmat_bearing_capacity"]["design"]

    # ic = 0.5 + 0.5*sqrt(1 - 0.36) = 0.9 at H = 0.36 * 320 = 115.2 kN
    assert run(115.2)["allowable_vertical_capacity_kn"] == pytest.approx(
        0.9 * run(0.0)["allowable_vertical_capacity_kn"])
    sliding = run(400.0)
    assert sliding["governing_check"] == "sliding"
    assert sliding["screening_status"] == "fail"


@pytest.mark.parametrize("condition", ["undrained", "drained"])
def test_sliding_summary_is_strict_json_with_unavailable_utilization(tmp_path, condition):
    cfg = {"_config_dir_path": tmp_path, "mudmat_bearing_capacity": {
        "foundation": {"width_B_m": 4.0, "length_L_m": 8.0},
        "soil": {"condition": condition, "submerged_unit_weight_kN_m3": 6.0,
                 "undrained_shear_strength_kpa": 10.0, "friction_angle_deg": 0.0},
        "loads": {"vertical_kN": 500.0, "horizontal_kN": 400.0}}}
    block = MudmatBearingCapacityWorkflow().router(cfg)["mudmat_bearing_capacity"]

    def reject_nonfinite(value):
        raise ValueError(f"Non-finite JSON constant: {value}")

    saved = json.loads(Path(block["summary_json"]).read_text(encoding="utf-8"),
                       parse_constant=reject_nonfinite)
    design = saved["design"]
    assert design == block["design"]
    assert design["bearing_utilization"] is None
    assert "slides" in design["bearing_utilization_reason"]
    assert design["governing_check"] == "sliding"
    assert design["screening_status"] == "fail"
    if condition == "drained":
        assert design["sliding_utilization"] is None
        assert "zero" in design["sliding_utilization_reason"]
    else:
        assert design["sliding_utilization"] == pytest.approx(2.5)
