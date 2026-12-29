"""Issue #7896: mudmat numeric inputs go through digitalmodel.common.validate.

Synthetic inputs (issue #2105 geometry, issue #2330 soil); not site data.
"""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.mudmat import (
    bearing_capacity_factors,
    mudmat_bearing_capacity,
)

NUMERIC = (
    "width_b_m",
    "length_l_m",
    "embedment_depth_m",
    "submerged_unit_weight_kn_m3",
    "vertical_load_kn",
    "moment_knm",
    "moment_other_axis_knm",
    "undrained_shear_strength_kpa",
    "friction_angle_deg",
    "effective_cohesion_kpa",
    "interface_friction_angle_deg",
    "horizontal_load_kn",
)
REQUIRED = NUMERIC[:6] + ("moment_other_axis_knm", "effective_cohesion_kpa", "horizontal_load_kn")

BAD_TYPES = {
    "bool": True,
    "np_bool": np.bool_(True),
    "0d_bool_array": np.array(True),
    "1_element_array": np.array([3.0]),
    "masked": np.ma.masked,
    "masked_array": np.ma.array([3.0], mask=[True]),
    "timedelta": np.timedelta64(1, "s"),
    "datetime": np.datetime64("2026-01-01"),
    "complex": 3.0 + 0j,
    "text": "3.0",
    "list": [3.0],
}


def base(**overrides):
    inputs = dict(
        width_b_m=3.0,
        length_l_m=4.0,
        embedment_depth_m=0.0,
        condition="undrained",
        submerged_unit_weight_kn_m3=8.0,
        vertical_load_kn=800.0,
        moment_knm=0.0,
        undrained_shear_strength_kpa=25.0,
        friction_angle_deg=30.0,
    )
    return inputs | overrides


@pytest.mark.parametrize("label", sorted(BAD_TYPES))
@pytest.mark.parametrize("argument", NUMERIC)
@pytest.mark.parametrize("condition", ["undrained", "drained"])
def test_non_real_input_is_refused_and_named(argument, label, condition):
    with pytest.raises(ValueError, match=argument):
        mudmat_bearing_capacity(**base(condition=condition, **{argument: BAD_TYPES[label]}))


@pytest.mark.parametrize("argument", REQUIRED)
def test_none_for_required_input_is_refused(argument):
    with pytest.raises(ValueError, match=argument):
        mudmat_bearing_capacity(**base(**{argument: None}))


@pytest.mark.parametrize("label", sorted(BAD_TYPES))
def test_capacity_factor_angle_refuses_non_real(label):
    with pytest.raises(ValueError, match="phi_deg"):
        bearing_capacity_factors(BAD_TYPES[label])


@pytest.mark.parametrize("value", [None, 30, np.array("undrained")])
def test_non_text_condition_is_refused(value):
    with pytest.raises(ValueError, match="condition"):
        mudmat_bearing_capacity(**base(condition=value))


def test_malformed_condition_text_is_refused():
    with pytest.raises(ValueError, match="condition"):
        mudmat_bearing_capacity(**base(condition="wet"))


@pytest.mark.parametrize("value", ["X", "", None, 0, np.array("B")])
def test_malformed_axis_is_refused(value):
    with pytest.raises(ValueError, match="eccentricity_axis"):
        mudmat_bearing_capacity(**base(eccentricity_axis=value))


@pytest.mark.parametrize(
    "argument,value",
    [
        ("width_b_m", 0.0),
        ("length_l_m", -1.0),
        ("vertical_load_kn", 0.0),
        ("embedment_depth_m", -1e-12),
        ("submerged_unit_weight_kn_m3", -1e-12),
        ("horizontal_load_kn", -1e-12),
    ],
)
def test_out_of_domain_value_is_refused_and_named(argument, value):
    with pytest.raises(ValueError, match=argument):
        mudmat_bearing_capacity(**base(**{argument: value}))


@pytest.mark.parametrize(
    "kind", [np.int32, np.int64, np.float32, np.float64, lambda x: np.array(x)]
)
def test_numpy_real_scalars_give_the_float_result(kind):
    """NumPy ints, floats and 0-d numeric arrays give the plain-float answer.

    Hand check: e = 400/800 = 0.5 m, B' = 3 - 2*0.5 = 2 m, A' = 2*4 = 8 m2;
    undrained sliding = su*A' = 25*8 = 200 kN.
    """
    values = dict(width_b_m=3, length_l_m=4, vertical_load_kn=800, moment_knm=400,
                  undrained_shear_strength_kpa=25, submerged_unit_weight_kn_m3=8)
    result = mudmat_bearing_capacity(**base(**{k: kind(v) for k, v in values.items()}))
    assert type(result.effective_area_m2) is float
    assert result.effective_area_m2 == 8.0
    assert result.sliding_capacity_kn == 200.0
    plain = mudmat_bearing_capacity(**base(**{k: float(v) for k, v in values.items()}))
    assert result.q_ult_kpa == plain.q_ult_kpa


def test_values_on_the_domain_edges_are_accepted():
    """Zero embedment, unit weight and H sit on their limits and pass; B = L passes."""
    side = 3.0
    result = mudmat_bearing_capacity(**base(
        width_b_m=side, length_l_m=side, embedment_depth_m=0.0,
        submerged_unit_weight_kn_m3=0.0, horizontal_load_kn=0.0,
    ))
    assert math.isclose(result.effective_area_m2, 9.0, rel_tol=1e-9)
    assert bearing_capacity_factors(0.0) == (2.0 + math.pi, 1.0, 0.0)


def test_width_equal_to_length_within_rounding_is_square():
    """B = 3 * 0.1 is 0.30000000000000004 > L = 0.3; it counts as B = L.

    Hand check: A = 0.3 * 0.3 = 0.09 m2 (no moment, so no eccentricity).
    """
    width = 3 * 0.1
    assert width > 0.3
    result = mudmat_bearing_capacity(**base(width_b_m=width, length_l_m=0.3))
    assert math.isclose(result.effective_area_m2, 0.09, rel_tol=1e-9)
    with pytest.raises(ValueError, match="shorter plan dimension"):
        mudmat_bearing_capacity(**base(width_b_m=0.301, length_l_m=0.3))


@pytest.mark.parametrize("kind", [np.int32, np.int64, float])
@pytest.mark.parametrize(
    "argument,value,condition",
    [
        ("undrained_shear_strength_kpa", -1, "undrained"),
        ("effective_cohesion_kpa", -1, "drained"),
        ("interface_friction_angle_deg", -1, "drained"),
        ("interface_friction_angle_deg", 90, "drained"),
    ],
)
def test_validated_value_then_meets_the_5990_sign_check(argument, value, condition, kind):
    """common.validate converts the value; the #5990 check then refuses its sign.

    Merging #8379 into this change keeps both: a NumPy integer passes validate
    as a float, and a negative strength or an interface angle outside [0, 90)
    deg is still refused, naming the argument.
    """
    with pytest.raises(ValueError, match=argument):
        mudmat_bearing_capacity(**base(condition=condition, **{argument: kind(value)}))


@pytest.mark.parametrize("kind", [np.int32, np.int64, float])
def test_friction_angle_at_90_deg_is_refused_after_validate(kind):
    """phi = 90 deg passes validate.non_negative and is refused by the #5990 limit."""
    with pytest.raises(ValueError, match="below 90 deg"):
        bearing_capacity_factors(kind(90))
    with pytest.raises(ValueError, match="below 90 deg"):
        mudmat_bearing_capacity(**base(condition="drained", friction_angle_deg=kind(90)))
