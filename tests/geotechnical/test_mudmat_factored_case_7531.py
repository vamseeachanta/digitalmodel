"""Follow-up to #7531: the factored case check uses the factored-envelope convention (#7319).

bearing_utilisation_factored = gamma_b V / V_ult(V, gamma_s H, M) and
sliding_utilisation_factored = gamma_s H / H_slide(V), so a case never passes a
load that lies outside the factored envelope of ``vh_envelope``. Inputs are
checked with ``digitalmodel.common.validate``.
"""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.mudmat_vhm import evaluate_case, expand_cases, vh_envelope

BASE = {"width_b_m": 6.0, "length_l_m": 10.0, "embedment_depth_m": 0.0}
SOIL = {"condition": "undrained", "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}
SAND = {"condition": "drained", "submerged_unit_weight_kn_m3": 9.0, "friction_angle_deg": 30.0}
FACTORS = {"bearing": 2.0, "sliding": 1.5, "source": "caller example, not a code value"}


def _case(load=None, base=None, soil=None, factors=FACTORS):
    case = {"case_id": "c", "geometry": dict(base or BASE), "soil": dict(soil or SOIL),
            "method": "m",
            "load_case": {"name": "l", "vertical_kn": 850.0, "horizontal_kn": 160.0,
                          "moment_knm": 0.0, **(load or {})}}
    if factors is not None:
        case["resistance_factors"] = factors
    return case


def test_load_outside_factored_envelope_fails():
    # Second reader's case. V_ult at gamma_s H = 240 kN: i_c = 0.5 - 0.5 sqrt(0.2)
    # = 0.27639, s_c = 0.0098457 x 0.44721 x 0.6 = 0.0026419, K_c = 0.72625,
    # q_u = 1.26456 x 27.95 x 0.72625 = 25.669 kPa, x 60 m2 = 1540.13 kN.
    # bearing_f = 2 x 850 / 1540.13 = 1.10381; sliding_f = 1.5 x 160 / 300 = 0.8.
    out = evaluate_case(_case())
    assert out["bearing_utilisation_factored"] == pytest.approx(1.10381, abs=5e-5)
    assert out["sliding_utilisation_factored"] == pytest.approx(0.8)
    assert out["status_factored"] == "fail"
    # The factored envelope agrees: at H_f = 160 kN, V_f = V_max(240)/2 = 770.06 kN < 850 kN.
    # n_points = 6 puts point 4 at H = 240 kN (h_max = 300 kN): H_f = 240/1.5 = 160 kN.
    point = vh_envelope(BASE, SOIL, n_points=6, resistance_factors=FACTORS)[4]
    assert point["horizontal_factored_kn"] == pytest.approx(160.0)
    assert point["vertical_factored_kn"] == pytest.approx(770.063, abs=1e-3)
    assert point["vertical_factored_kn"] < 850.0


@pytest.mark.parametrize("index", [0, 1, 2, 3])
def test_status_factored_matches_factored_envelope_without_moment(index):
    # M = 0, undrained: V_ult does not depend on V, so the two conventions coincide.
    point = vh_envelope(BASE, SOIL, n_points=5, resistance_factors=FACTORS)[index]
    h_f, v_f = point["horizontal_factored_kn"], point["vertical_factored_kn"]
    inside = evaluate_case(_case({"horizontal_kn": h_f, "vertical_kn": v_f * (1 - 1e-6)}))
    outside = evaluate_case(_case({"horizontal_kn": h_f, "vertical_kn": v_f * (1 + 1e-6)}))
    assert inside["status_factored"] == "pass"
    assert outside["status_factored"] == "fail"


@pytest.mark.parametrize("soil, moment", [(SOIL, 300.0), (SAND, 0.0), (SAND, 300.0)])
def test_no_pass_outside_factored_envelope_with_moment_or_drained(soil, moment):
    points = vh_envelope(BASE, soil, moment_knm=moment, n_points=5, resistance_factors=FACTORS)
    for point in points[:4]:
        h_f, v_f = point["horizontal_factored_kn"], point["vertical_factored_kn"]
        out = evaluate_case(_case({"horizontal_kn": h_f, "vertical_kn": v_f * (1 + 1e-6),
                                   "moment_knm": moment}, soil=soil))
        assert out["status_factored"] == "fail"


def test_numpy_numbers_are_accepted():
    plain = evaluate_case(_case())
    out = evaluate_case(_case(
        {"vertical_kn": np.int64(850), "horizontal_kn": np.float32(160.0),
         "moment_knm": np.int32(0)},
        factors={"bearing": np.int64(2), "sliding": np.float32(1.5), "source": "x"}))
    assert out["bearing_utilisation_factored"] == pytest.approx(
        plain["bearing_utilisation_factored"])


def test_factor_above_float_range_is_value_error():
    with pytest.raises(ValueError):
        evaluate_case(_case(factors={"bearing": 10 ** 400, "sliding": 1.5, "source": "x"}))


BAD = [None, math.nan, np.nan, math.inf, True, np.bool_(True), np.timedelta64(5, "s"),
       np.datetime64("2020-01-01"), datetime.timedelta(days=1),
       datetime.datetime(2020, 1, 1), 1 + 2j, "850", "abc", np.ma.masked]


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("where, key", [
    ("load", "vertical_kn"), ("load", "horizontal_kn"), ("load", "moment_knm"),
    ("load", "moment_other_axis_knm"), ("base", "width_b_m"), ("base", "length_l_m"),
    ("base", "embedment_depth_m"), ("soil", "su_mudline_kpa"),
    ("soil", "su_gradient_kpa_per_m"), ("soil", "roughness"),
    ("soil", "submerged_unit_weight_kn_m3"), ("factors", "bearing"), ("factors", "sliding"),
])
def test_bad_values_are_refused(where, key, bad):
    if where == "load":
        case = _case({key: bad})
    elif where == "base":
        case = _case(base={**BASE, key: bad})
    elif where == "soil":
        case = _case(soil={**SOIL, key: bad})
    else:
        case = _case(factors={**FACTORS, key: bad})
    with pytest.raises((TypeError, ValueError)):
        evaluate_case(case)


@pytest.mark.parametrize("key", ["undrained_shear_strength_kpa", "submerged_unit_weight_kn_m3"])
@pytest.mark.parametrize("bad", [True, 1 + 2j, np.timedelta64(5, "s"), None])
def test_bad_uniform_clay_values_are_refused(key, bad):
    clay = {"condition": "undrained", "submerged_unit_weight_kn_m3": 6.0,
            "undrained_shear_strength_kpa": 10.0, key: bad}
    with pytest.raises((TypeError, ValueError)):
        evaluate_case(_case(soil=clay))


@pytest.mark.parametrize("key, bad", [
    ("friction_angle_deg", True), ("friction_angle_deg", 90.0),
    ("effective_cohesion_kpa", True), ("effective_cohesion_kpa", -1.0),
    ("interface_friction_angle_deg", None), ("interface_friction_angle_deg", 1 + 0j),
])
def test_bad_drained_values_are_refused(key, bad):
    with pytest.raises((TypeError, ValueError)):
        evaluate_case(_case(soil={**SAND, key: bad}))


@pytest.mark.parametrize("condition", ["undrianed", "", None, 1])
def test_malformed_condition_is_refused(condition):
    with pytest.raises(ValueError, match="condition"):
        evaluate_case(_case(soil={**SOIL, "condition": condition}))


def test_width_greater_than_length_is_refused_for_linear_su():
    with pytest.raises(ValueError, match="B <= L"):
        evaluate_case(_case(base={**BASE, "width_b_m": 12.0}))


@pytest.mark.parametrize("missing", ["vertical_kn", "horizontal_kn", "moment_knm"])
def test_missing_load_key_is_key_error(missing):
    case = _case()
    del case["load_case"][missing]
    with pytest.raises(KeyError):
        evaluate_case(case)


@pytest.mark.parametrize("bad", [True, np.bool_(False), 1 + 0j, None, math.nan])
def test_envelope_refuses_bad_moment(bad):
    with pytest.raises((TypeError, ValueError)):
        vh_envelope(BASE, SOIL, n_points=2, moment_knm=bad)


def test_expand_cases_carries_resistance_factors():
    load = {"name": "l", "vertical_kn": 850.0, "horizontal_kn": 160.0, "moment_knm": 0.0}
    cases = expand_cases(widths_m=[6.0], lengths_m=[10.0], embedments_m=[0.0],
                         soil_profiles=[{"name": "s", **SOIL}], load_cases=[load],
                         resistance_factors=FACTORS)
    assert cases[0]["resistance_factors"] == FACTORS
    assert evaluate_case(cases[0])["status_factored"] == "fail"


@pytest.mark.parametrize("widths", [[True], [np.timedelta64(6, "s")], np.ma.masked_array(
    [6.0], mask=[True]), [math.nan], [], [[6.0]], [0.0], [1 + 0j]], ids=repr)
def test_expand_cases_refuses_bad_widths(widths):
    load = {"name": "l", "vertical_kn": 850.0, "horizontal_kn": 160.0, "moment_knm": 0.0}
    with pytest.raises((TypeError, ValueError)):
        expand_cases(widths_m=widths, lengths_m=[10.0], embedments_m=[0.0],
                     soil_profiles=[{"name": "s", **SOIL}], load_cases=[load])


TORSION_LOAD = {"vertical_kn": 500.0, "horizontal_kn": 60.0, "torsion_knm": 1000.0}


def test_torsion_failure_fails_status_factored():
    # Second reader's NOTE A (merge with #8105). T_max = su x integral of r dA over
    # 6 x 10 m = 5 x 187.13 = 935.6 kNm < T = 1000 kNm, so torsion alone fails.
    # bearing_f at gamma_s H = 90 kN: i_c = 0.5 - 0.5 sqrt(0.7) = 0.08167,
    # s_c = 0.0098457 x 0.83666 x 0.6 = 0.0049425, K_c = 0.92327,
    # V_ult = 1.26456 x 27.95 x 0.92327 x 60 = 1957.96 kN, 1000 / 1957.96 = 0.51073.
    out = evaluate_case(_case(TORSION_LOAD))
    assert out["torsion_sliding_utilisation"] == pytest.approx(1.09956, abs=5e-5)
    assert out["bearing_utilisation_factored"] == pytest.approx(0.51073, abs=5e-5)
    assert out["sliding_utilisation_factored"] == pytest.approx(0.3)
    assert out["status"] == "fail"
    assert out["status_factored"] == "fail"


def test_torsion_within_capacity_keeps_factored_pass():
    out = evaluate_case(_case({**TORSION_LOAD, "torsion_knm": 100.0}))
    assert out["torsion_sliding_utilisation"] < 1.0
    assert out["status_factored"] == "pass"


@pytest.mark.parametrize("bad", [math.nan, np.float64(math.inf), None, True, np.bool_(True),
                                 np.timedelta64(5, "s"), 1 + 0j, "100"], ids=repr)
def test_expand_cases_refuses_bad_torsion(bad):
    # Merge with #8105: _checked_load copies torsion_knm, so expand_cases keeps
    # main's own finite check on it.
    load = {"name": "l", "vertical_kn": 850.0, "horizontal_kn": 160.0, "moment_knm": 0.0,
            "torsion_knm": bad}
    with pytest.raises((TypeError, ValueError)):
        expand_cases(widths_m=[6.0], lengths_m=[10.0], embedments_m=[0.0],
                     soil_profiles=[{"name": "s", **SOIL}], load_cases=[load])


def test_expand_cases_accepts_numpy_integer_torsion():
    load = {"name": "l", "vertical_kn": 850.0, "horizontal_kn": 160.0, "moment_knm": 0.0,
            "torsion_knm": np.int32(100)}
    cases = expand_cases(widths_m=[6.0], lengths_m=[10.0], embedments_m=[0.0],
                         soil_profiles=[{"name": "s", **SOIL}], load_cases=[load])
    assert len(cases) == 1
