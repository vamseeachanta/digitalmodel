"""Issue #7103 revision X: the rest of lateral_soil_response by hand (F46 to F48).

Covers SandCoefficientFit, sand_coefficients_one and linear_property_at_depth.
The cubic coefficients and layer values are synthetic; they are not a fit of a
published figure, a soil table or a site.
"""

import math

import pytest

from digitalmodel.geotechnical.lateral_soil_response import (
    SandCoefficientFit,
    SandPoint,
    linear_property_at_depth,
    sand_coefficients_one,
    sand_ultimate_resistance_n_per_m,
)

# C1 = 1; C2 = 2 + 0.1 phi; C3 = 10 + 0.01 phi^2 + 0.001 phi^3, on 20 to 40 deg.
FIT = SandCoefficientFit((1, 0, 0, 0), (2, 0.1, 0, 0), (10, 0, 0.01, 0.001), 20, 40)
LAYER = {"start_depth_m": 0, "end_depth_m": 10, "start_value_si": 1000,
         "end_value_si": 3000, "allow_extrapolation": False}


@pytest.mark.parametrize(("phi", "expected"), [
    (30, (1.0, 5.0, 46.0)),   # 10 + 9 + 27
    (20, (1.0, 4.0, 22.0)),   # domain edge: 10 + 4 + 8
    (40, (1.0, 6.0, 90.0)),   # domain edge: 10 + 16 + 64
])
def test_hand_cubic_coefficients(phi, expected):
    assert sand_coefficients_one(phi, FIT) == pytest.approx(expected, rel=1e-15)


@pytest.mark.parametrize(("depth", "expected"), [
    (0, 1000.0), (5, 2000.0), (10, 3000.0),
])
def test_hand_interpolation_inside_layer(depth, expected):
    assert linear_property_at_depth(depth, **LAYER) == expected


def test_hand_extrapolation_when_selected():
    # 3000 + 2 x 200 = 3400 Pa at 12 m; a decreasing layer reaches 0 Pa at 15 m.
    assert linear_property_at_depth(12, **dict(LAYER, allow_extrapolation=True)) == 3400.0
    falling = dict(LAYER, start_value_si=3000, end_value_si=1000, allow_extrapolation=True)
    assert linear_property_at_depth(15, **falling) == 0.0


def test_hand_chain_to_sand_ultimate_resistance():
    # gamma' 9000 to 11000 N/m3 over 0 to 10 m gives 9400 N/m3 at 2 m. With C(30 deg):
    # shallow (1 x 2 + 5 x 1) x 9400 x 2 = 131,600 N/m; deep 46 x 1 x 9400 x 2 = 864,800 N/m.
    gamma = linear_property_at_depth(2, start_depth_m=0, end_depth_m=10, start_value_si=9000,
                                     end_value_si=11000, allow_extrapolation=False)
    assert gamma == 9400.0
    c1, c2, c3 = sand_coefficients_one(30, FIT)
    point = SandPoint(2, 1, gamma, c1, c2, c3, 1.0e7)
    assert sand_ultimate_resistance_n_per_m(point) == pytest.approx(131600.0, rel=1e-15)


@pytest.mark.parametrize("name", ["start_value_si", "end_value_si"])
@pytest.mark.parametrize("bad", [pytest.param(10 ** 400, id="10**400"), None, [1000.0], "1000",
                                 True, float("nan"), -1.0])
def test_f46_endpoint_values_refused_with_value_error(name, bad):
    with pytest.raises(ValueError):
        linear_property_at_depth(5, **dict(LAYER, **{name: bad}))


@pytest.mark.parametrize("bad", [pytest.param(10 ** 400, id="10**400"), None, "5"])
def test_f46_depths_refused_with_value_error(bad):
    with pytest.raises(ValueError):
        linear_property_at_depth(bad, **LAYER)
    with pytest.raises(ValueError):
        linear_property_at_depth(5, **dict(LAYER, end_depth_m=bad))


@pytest.mark.parametrize("bad", [None, (1, 0, 0, 0), "fit", 30.0])
def test_f47_fit_of_wrong_class_refused_with_value_error(bad):
    with pytest.raises(ValueError, match="SandCoefficientFit"):
        sand_coefficients_one(30, bad)


def test_f48_negative_extrapolated_property_refused():
    # 3000 - 19 x 200 = -800 Pa at 19 m: no physical meaning for a property >= 0.
    falling = dict(LAYER, start_value_si=3000, end_value_si=1000, allow_extrapolation=True)
    with pytest.raises(ValueError, match="negative"):
        linear_property_at_depth(19, **falling)


@pytest.mark.parametrize("bad", [pytest.param(10 ** 400, id="10**400"), None, True, -1.0, 45.0,
                                 19.999])
def test_friction_angle_refused(bad):
    with pytest.raises(ValueError):
        sand_coefficients_one(bad, FIT)


@pytest.mark.parametrize("kwargs", [
    {"c1_coefficients_per_deg_power": [1, 0, 0, 0]},
    {"c1_coefficients_per_deg_power": None},
    {"c2_coefficients_per_deg_power": (1, 0, 0)},
    {"c3_coefficients_per_deg_power": (1, 0, 0, 10 ** 400)},
    {"minimum_angle_deg": 40, "maximum_angle_deg": 20},
    {"maximum_angle_deg": None},
])
def test_fit_construction_refusals(kwargs):
    base = {"c1_coefficients_per_deg_power": (1, 0, 0, 0),
            "c2_coefficients_per_deg_power": (2, 0.1, 0, 0),
            "c3_coefficients_per_deg_power": (10, 0, 0.01, 0.001),
            "minimum_angle_deg": 20, "maximum_angle_deg": 40}
    with pytest.raises(ValueError):
        SandCoefficientFit(**dict(base, **kwargs))


@pytest.mark.parametrize("depth, end, extrapolate", [(15, 0, False), (30, 500, True)])
def test_layer_zero_at_endpoint_and_extrapolated_crossing(depth, end, extrapolate):
    layer = dict(LAYER, end_depth_m=15, end_value_si=end, allow_extrapolation=extrapolate)
    assert linear_property_at_depth(depth, **layer) == 0
    layer["allow_extrapolation"] = True
    assert linear_property_at_depth(math.nextafter(depth, 0), **layer) > 0
    with pytest.raises(ValueError, match="negative"):
        linear_property_at_depth(math.nextafter(depth, math.inf), **layer)
