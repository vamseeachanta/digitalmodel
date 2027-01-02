"""Mudmat horizontal-torsion sliding (#7319): Dunne (2016) interface solution."""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.mudmat_torsion import horizontal_torsion_sliding
from digitalmodel.geotechnical.mudmat_vhm import evaluate_case, expand_cases, vh_envelope

ARGS = {"width_b_m": 1.0, "length_l_m": 2.0, "su_kpa": 1.0,
        "horizontal_load_kn": 1.0, "torsion_knm": 1.0}
CLAY = {"name": "clay", "condition": "undrained", "submerged_unit_weight_kn_m3": 6.0,
        "undrained_shear_strength_kpa": 20.0}
SAND = {"name": "sand", "condition": "drained", "submerged_unit_weight_kn_m3": 9.0,
        "friction_angle_deg": 30.0}


def _run(**changes):
    return horizontal_torsion_sliding(**{**ARGS, **changes})


def test_pure_torsion_square_closed_form():
    # integral of r dA over a square of side B = B^3 (sqrt 2 + ln(1 + sqrt 2)) / 6
    result = _run(width_b_m=2.0, length_l_m=2.0, su_kpa=10.0, horizontal_load_kn=0.0)
    expected = 10.0 * 8.0 * (math.sqrt(2.0) + math.log(1.0 + math.sqrt(2.0))) / 6.0
    assert result["torsion_capacity_knm"] == pytest.approx(expected, rel=1e-12)
    assert result["torsion_capacity_knm"] == pytest.approx(30.6078, abs=5e-5)
    assert result["utilisation"] == pytest.approx(1.0 / expected, rel=1e-12)
    assert result["rotation_centre_m"] == 0.0


def test_pure_sliding_is_su_times_area():
    result = _run(torsion_knm=0.0, horizontal_load_kn=1.5)
    assert result["horizontal_capacity_kn"] == result["sliding_capacity_kn"] == 2.0
    assert result["utilisation"] == 0.75
    assert math.isinf(result["rotation_centre_m"])


def test_dunne_2016_corner_load_torsion_limits():
    # Dunne (2016) Section 3.1, L/B = 2: a horizontal load at the corner fails at
    # T = 0.48 B^2 L su along B (T/H = L/2) and 0.38 B^2 L su along L (T/H = B/2).
    along_b = _run(torsion_knm=1.0)  # H = 1 at y = L/2 = 1
    along_l = _run(width_b_m=2.0, length_l_m=1.0, torsion_knm=0.5)
    assert round(along_b["torsion_path_capacity_knm"] / 2.0, 2) == 0.48
    assert round(along_l["torsion_path_capacity_knm"] / 2.0, 2) == 0.38


def test_closed_form_matches_numerical_integration_on_the_path():
    result = _run(torsion_knm=0.7)
    a, b, y0, n = 0.5, 1.0, result["rotation_centre_m"], 600
    x = (np.arange(n) + 0.5) / n * 2 * a - a
    y = (np.arange(n) + 0.5) / n * 2 * b - b
    xx, yy = np.meshgrid(x, y)
    r = np.hypot(xx, yy - y0)
    cell = (2 * a / n) * (2 * b / n)
    h = float(np.sum(-(yy - y0) / r) * cell)
    t = float(np.sum((xx ** 2 + yy * (yy - y0)) / r) * cell)
    assert h == pytest.approx(result["horizontal_capacity_kn"], rel=1e-4)
    assert t == pytest.approx(result["torsion_path_capacity_knm"], rel=1e-4)
    assert t / h == pytest.approx(0.7, rel=1e-4)


def test_long_strip_torsion_tends_to_b_l_squared_over_four():
    result = _run(width_b_m=1.0, length_l_m=200.0, horizontal_load_kn=0.0)
    assert result["torsion_capacity_knm"] == pytest.approx(200.0 ** 2 / 4.0, rel=1e-4)


def test_envelope_is_monotone_and_utilisation_is_linear():
    capacities = [_run(torsion_knm=ratio)["horizontal_capacity_kn"]
                  for ratio in (1e-6, 0.01, 0.1, 1.0, 10.0, 1e4)]
    assert capacities == sorted(capacities, reverse=True)
    assert capacities[0] == pytest.approx(2.0, rel=1e-9)
    assert _run(torsion_knm=1e4)["torsion_path_capacity_knm"] == pytest.approx(
        _run(horizontal_load_kn=0.0)["torsion_capacity_knm"], rel=1e-6)
    once, twice = _run(), _run(horizontal_load_kn=2.0, torsion_knm=2.0)
    assert twice["utilisation"] == pytest.approx(2.0 * once["utilisation"], rel=1e-12)
    assert _run(torsion_knm=-1.0)["utilisation"] == pytest.approx(once["utilisation"], rel=1e-12)


def test_decimal_built_and_numpy_integer_inputs():
    decimal = _run(width_b_m=0.1 * 10, length_l_m=0.2 * 10, torsion_knm=0.1 + 0.2 + 0.7)
    assert decimal["utilisation"] == pytest.approx(_run()["utilisation"], rel=1e-9)
    ints = _run(width_b_m=np.int32(1), length_l_m=np.int64(2), su_kpa=np.int32(1),
                horizontal_load_kn=np.int32(1), torsion_knm=np.int32(1))
    assert ints["utilisation"] == pytest.approx(_run()["utilisation"], rel=1e-12)
    at_capacity = _run(torsion_knm=0.0, horizontal_load_kn=0.1 * 20)
    assert math.isclose(at_capacity["utilisation"], 1.0, rel_tol=1e-9)


BAD = [True, np.bool_(True), np.ma.masked, math.nan, math.inf, None, "1.0", "1x",
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), 1 + 0j,
       np.timedelta64(1, "s"), np.datetime64("2026-01-01"), np.full((3, 1), np.nan)]


@pytest.mark.parametrize("name", sorted(ARGS))
@pytest.mark.parametrize("value", BAD, ids=repr)
def test_every_input_refuses_bad_values(name, value):
    with pytest.raises((TypeError, ValueError), match=rf"\b{name} must"):
        _run(**{name: value})


@pytest.mark.parametrize("name,value", [("width_b_m", 0.0), ("length_l_m", -1.0),
                                        ("su_kpa", 0.0), ("horizontal_load_kn", -0.1)])
def test_domain_limits(name, value):
    with pytest.raises(ValueError, match=rf"\b{name} must"):
        _run(**{name: value})


def _case(soil, **load):
    loads = [{"name": "t", "vertical_kn": 800.0, "horizontal_kn": 100.0, "moment_knm": 0.0,
              **load}]
    return expand_cases(widths_m=[5.0], lengths_m=[5.0], embedments_m=[0.0],
                        soil_profiles=[soil], load_cases=loads)[0]


@pytest.mark.parametrize("torsion", [1e-6, -1e-6, math.ulp(0.0)])
def test_full_sliding_leaves_no_capacity_for_torsion(torsion):
    # Dunne §3.1: all 20 * 5 * 5 = 500 kN of interface shear acts along B.
    horizontal = np.int64(500)
    plain = evaluate_case(_case(CLAY, horizontal_kn=horizontal, torsion_knm=0))
    assert plain["status"] == "pass"
    assert plain["torsion_sliding_utilisation"] == 1.0
    combined = evaluate_case(_case(CLAY, horizontal_kn=horizontal, torsion_knm=torsion))
    assert combined["status"] == "fail"
    assert combined["governing"] == "sliding with torsion"
    assert combined["torsion_sliding_utilisation"] == math.nextafter(1.0, math.inf)


def test_torsion_loss_compared_with_remaining_horizontal_capacity():
    # At large y0 the loss is 6 T² / (B² H_max). The remaining 5.68e-14 kN
    # lies between the two losses, 4.8e-16 and 6.912e-14 kN.
    horizontal = math.nextafter(500.0, 0.0)
    smaller = evaluate_case(_case(CLAY, horizontal_kn=horizontal, torsion_knm=1e-6))
    larger = evaluate_case(_case(CLAY, horizontal_kn=horizontal, torsion_knm=1.2e-5))
    assert smaller["status"] == "pass"
    assert larger["status"] == "fail"


def test_full_sliding_limit_also_applies_to_a_narrow_strip():
    # Here the length is large enough to matter even when H_c rounds to H_max.
    result = _run(width_b_m=0.01, length_l_m=100, horizontal_load_kn=1, torsion_knm=2e-11)
    assert result["utilisation"] > 1.0


def test_case_matrix_torsion_check():
    plain = evaluate_case(_case(CLAY))
    zero = evaluate_case(_case(CLAY, torsion_knm=0.0))
    assert zero["torsion_sliding_utilisation"] == pytest.approx(plain["sliding_utilisation"],
                                                                rel=1e-12)
    twisted = evaluate_case(_case(CLAY, horizontal_kn=300.0, torsion_knm=900.0))
    direct = horizontal_torsion_sliding(width_b_m=5.0, length_l_m=5.0, su_kpa=20.0,
                                        horizontal_load_kn=300.0, torsion_knm=900.0)
    assert twisted["torsion_sliding_utilisation"] == pytest.approx(direct["utilisation"],
                                                                   rel=1e-12)
    assert twisted["sliding_utilisation"] == pytest.approx(0.6, rel=1e-12)
    assert twisted["torsion_sliding_utilisation"] > 1.0
    assert twisted["status"] == "fail" and twisted["governing"] == "sliding with torsion"


def test_case_matrix_torsion_refusals():
    with pytest.raises(ValueError, match="drained torsion"):
        evaluate_case(_case(SAND, torsion_knm=10.0))
    for value in (math.nan, True, "5"):
        with pytest.raises((TypeError, ValueError), match=r"\btorsion_knm must"):
            _case(CLAY, torsion_knm=value)


def test_factored_horizontal_load_at_fixed_torsion():
    case = _case(CLAY, horizontal_kn=300, torsion_knm=500)
    case["resistance_factors"] = {"bearing": 1.2, "sliding": 1.5, "source": "synthetic"}
    result = evaluate_case(case)
    # Interface integration on the ray T/H = 500/450 gives Hc = 410.329 kN.
    assert result["status"] == "pass" and result["status_factored"] == "fail"
    assert result["torsion_sliding_utilisation_factored"] == pytest.approx(450 / 410.329, rel=2e-6)


def test_offset_across_horizontal_load_requires_torsion_reference():
    # At e_L = 800/800 = 1 m the additive transfer changes T from 200 to 450 kNm.
    case = _case(CLAY, horizontal_kn=250, moment_other_axis_knm=800, torsion_knm=200)
    with pytest.raises(ValueError, match="reference"):
        evaluate_case(case)
    with pytest.raises(ValueError, match="reference"):
        vh_envelope(case["geometry"], CLAY, moment_other_axis_knm=800, torsion_knm=200)


def test_nearly_balanced_couple_uses_square_torsion_capacity():
    result = _run(width_b_m=5, length_l_m=5, su_kpa=20,
                  horizontal_load_kn=3 * 55.2 - 165.6, torsion_knm=828)
    capacity = 20 * 5**3 * (math.sqrt(2) + math.asinh(1)) / 6
    assert result["utilisation"] == pytest.approx(828 / capacity, rel=1e-12)
    assert result["torsion_path_capacity_knm"] == pytest.approx(capacity, rel=1e-12)


def test_nearly_translating_base_uses_second_moment():
    # Mean x² = B²/12. At large y0, T/H approaches mean x² / y0.
    result = _run(torsion_knm=1e-6)
    assert result["rotation_centre_m"] == pytest.approx(1 / (12 * 1e-6), rel=1e-8)


@pytest.mark.parametrize("torsion", [1e-6, 3 * 55.2 - 165.6])
def test_near_sliding_centre_reproduces_integrated_loads(torsion):
    # Integrate Dunne §3.1 shear at the returned centre on the 1 x 2 m base.
    result = _run(torsion_knm=torsion)
    nodes, weights = np.polynomial.legendre.leggauss(4)
    x, y = np.meshgrid(0.5 * nodes, nodes)
    area = 0.5 * np.outer(weights, weights)
    dy = result["rotation_centre_m"] - y
    radius = np.hypot(x, dy)
    # Uniform horizontal shear contributes zero moment. Subtract it before
    # integration, rationalising 1 - dy/r to retain very small torques.
    loss = (x / radius) ** 2 / (1 + dy / radius)
    horizontal = np.sum(area * dy / radius)
    torque = np.sum(area * (x**2 / radius + y * loss))
    assert horizontal == pytest.approx(result["horizontal_capacity_kn"], rel=1e-13)
    assert torque == pytest.approx(result["torsion_path_capacity_knm"], rel=1e-13, abs=0)
    assert torque / horizontal == pytest.approx(torsion, rel=1e-13, abs=0)


def test_zero_strength_has_no_torsional_resistance():
    case = _case({**CLAY, "undrained_shear_strength_kpa": 0}, torsion_knm=50)
    result = evaluate_case(case)
    assert result["status"] == "fail"
    assert result["torsion_sliding_utilisation"] == math.inf


@pytest.mark.parametrize("torsion", [3 * 55.2 - 165.6, np.float64(1e-6), 50.0, 828.0, 955.0])
def test_returned_capacities_lie_on_the_load_ray(torsion):
    # Second-reader round 2, point 1: T_c / H_c = T / H on the radial path.
    # 3 x 55.2 - 165.6 = 2.842e-14 kNm; H_c = 500 kN, so T_c = 2.842e-14 x 1.25.
    result = _run(width_b_m=5, length_l_m=5, su_kpa=20, horizontal_load_kn=400,
                  torsion_knm=torsion)
    t_c, h_c = result["torsion_path_capacity_knm"], result["horizontal_capacity_kn"]
    assert t_c * 400 == pytest.approx(torsion * h_c, rel=1e-12, abs=0)
    assert result["utilisation"] == pytest.approx(400 / h_c, rel=1e-12, abs=0)
    assert result["utilisation"] == pytest.approx(torsion / t_c, rel=1e-12, abs=0)


def test_cancelled_torque_capacity_follows_the_sliding_capacity():
    torsion = 3 * 55.2 - 165.6
    result = _run(width_b_m=5, length_l_m=5, su_kpa=20, horizontal_load_kn=400,
                  torsion_knm=torsion)
    # The next relative correction to y0 = <x²> H / |T| is O((L/y0)²).
    centre = 5**2 * 400 / (12 * torsion)
    assert result["rotation_centre_m"] == pytest.approx(centre, rel=1e-14)
    assert result["utilisation"] == pytest.approx(0.8, rel=1e-12, abs=0)
    assert result["torsion_path_capacity_knm"] == pytest.approx(torsion * 1.25, rel=1e-9, abs=0)
    assert result["torsion_path_capacity_knm"] == pytest.approx(3.5527136788e-14, rel=1e-9, abs=0)
