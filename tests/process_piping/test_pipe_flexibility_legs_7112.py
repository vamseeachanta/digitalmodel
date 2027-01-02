"""Input and arithmetic limits for the package flexibility screen (#7112)."""

import math

import numpy as np
import pytest

from digitalmodel.process_piping import (
    allowable_displacement_stress_range,
    mawp_from_wall,
    screen_flexibility,
    guided_cantilever_leg,
    pipe_flexibility_screen,
)

# The synthetic H18 run of the process_piping module report (revision R).
RUN = dict(outside_diameter_mm=168.3, wall_thickness_mm=7.11, design_pressure_barg=20.0,
           design_temp_c=150.0, install_temp_c=20.0, leg_lengths_m=[6.0, 3.0],
           anchor_spacing_m=30.0, corrosion_allowance_mm=1.5, mill_tolerance_fraction=0.125,
           allowable_stress_mpa=138.0, cold_allowable_stress_mpa=138.0,
           hot_allowable_stress_mpa=130.0, elastic_modulus_gpa=200.0,
           thermal_expansion_coefficient_per_c=1.2e-5, quality_factor=1.0,
           weld_strength_factor=1.0, y=0.4)
LEG = dict(leg_length_m=6.0, outside_diameter_m=0.1683, nominal_wall_m=7.11e-3,
           absorbed_growth_m=0.0468, elastic_modulus_pa=200e9,
           allowable_stress_range_pa=205e6)


def test_h18_short_run_requires_reachable_anchor_separation():
    # A 9 m leg on a 10 m run leaves just 1 m to return towards the first anchor.
    run = dict(RUN, anchor_spacing_m=np.int32(10), leg_lengths_m=[np.int32(9)],
               simplified_criterion_constant=213.2)
    for distance in (np.int32(7), math.nextafter(8.0, 0.0)):
        with pytest.raises(ValueError, match="straight_line_distance_m"):
            pipe_flexibility_screen(**run, straight_line_distance_m=distance)

    # Equality is reachable. At 8 m the end movement is 12.48 mm, so
    # 168.3 * 12.48 / (10 - 8)**2 = 525.096 mm²/m².
    result = pipe_flexibility_screen(**run, straight_line_distance_m=np.int32(8))
    assert result["simplified_criterion_value"] == pytest.approx(525.096, rel=1e-12)
    assert result["formal_analysis_required"] is True


def test_longest_leg_limits_supplied_distance_even_without_criterion():
    run = dict(RUN, anchor_spacing_m=10, leg_lengths_m=[0.25, 9, 0.25])
    with pytest.raises(ValueError, match="straight_line_distance_m"):
        pipe_flexibility_screen(**run, straight_line_distance_m=7)


@pytest.mark.parametrize("leg", [
    1e-200,  # F15: L^2 underflows to 0.0 and raised ZeroDivisionError.
    1e-120,  # L^3 underflows to 0.0 in the anchor force.
    1e-160,  # L^2 is subnormal: the stress loses precision.
])
def test_underflowing_leg_is_a_value_error(leg):
    with pytest.raises(ValueError, match="underflow"):
        guided_cantilever_leg(**{**LEG, "leg_length_m": leg})
    with pytest.raises(ValueError, match="underflow"):
        pipe_flexibility_screen(**{**RUN, "leg_lengths_m": [leg]})


@pytest.mark.parametrize("leg", [
    1e300,  # F16: L^2 raised OverflowError before the force calculation.
    1e200,  # L^2 overflows in the bending stress.
])
def test_overflowing_leg_is_a_value_error(leg):
    with pytest.raises(ValueError, match="overflow"):
        guided_cantilever_leg(**{**LEG, "leg_length_m": leg})
    with pytest.raises(ValueError, match="overflow"):
        pipe_flexibility_screen(**{**RUN, "leg_lengths_m": [leg]})


@pytest.mark.parametrize("legs", [
    "6",  # F17: iterated into one 6 m leg.
    "60",  # would be read as legs of 6 m and 0 m.
    b"6",
    ["6"],
    [True],  # F17: became a 1 m leg.
    [6.0, False],
])
def test_string_or_bool_legs_are_refused(legs):
    with pytest.raises(ValueError, match="leg_lengths_m"):
        pipe_flexibility_screen(**{**RUN, "leg_lengths_m": legs})


def test_masked_integer_leg_is_refused_before_array_conversion():
    with pytest.raises(ValueError, match="leg_lengths_m"):
        pipe_flexibility_screen(**dict(RUN, leg_lengths_m=[np.ma.array(9, mask=True)]))


def test_bool_leg_is_refused_by_the_leg_function():
    with pytest.raises(ValueError, match="leg_length_m"):
        guided_cantilever_leg(**{**LEG, "leg_length_m": True})


def test_ordinary_leg_is_unchanged():
    r = guided_cantilever_leg(**LEG)
    d, t, delta, e = 0.1683, 7.11e-3, 0.0468, 200e9
    inertia = math.pi * (d**4 - (d - 2 * t) ** 4) / 64
    assert r.bending_stress_range_pa == 3 * e * d * delta / 6.0**2
    assert r.anchor_force_n == 12 * e * inertia * delta / 6.0**3
    assert r.second_moment_of_area_m4 == inertia
    assert r.required_leg_length_m == math.sqrt(3 * e * d * delta / 205e6)


def test_tuple_and_numpy_legs_are_still_accepted():
    np = pytest.importorskip("numpy")
    base = pipe_flexibility_screen(**RUN)
    for legs in ((6.0, 3.0), [6, 3], np.array([6.0, 3.0]), [np.float64(6.0), np.int64(3)]):
        assert pipe_flexibility_screen(**{**RUN, "leg_lengths_m": legs}) == base


MAWP = dict(available_wall_m=0.00472125, outside_diameter_m=0.1683,
            allowable_stress_pa=138e6, quality_factor=1.0, weld_strength_factor=1.0, y=0.4)


@pytest.mark.parametrize("name", ["quality_factor", "weld_strength_factor", "y"])
@pytest.mark.parametrize("value", [True, None, "1", -1, 1.01, 10**400])
def test_inverse_uses_forward_factor_limits(name, value):
    with pytest.raises(ValueError, match=name):
        mawp_from_wall(**{**MAWP, name: value})


@pytest.mark.parametrize("name", ["quality_factor", "weld_strength_factor"])
def test_zero_strength_is_refused(name):
    with pytest.raises(ValueError, match=name):
        mawp_from_wall(**{**MAWP, name: 0})


def test_mawp_at_pressure_ratio_limit():
    # Invert the 304.1.2(b) pressure ratio with Y = 1 and E = W = 1.
    t = 0.385 * MAWP["outside_diameter_m"] / (2 * 1.385)
    assert mawp_from_wall(**{**MAWP, "available_wall_m": t, "y": 1}) == pytest.approx(53.13e6)


@pytest.mark.parametrize("name", [
    "design_pressure_barg", "cold_allowable_stress_mpa", "hot_allowable_stress_mpa",
    "elastic_modulus_gpa", "corrosion_allowance_mm", "mechanical_allowance_mm",
    "sustained_longitudinal_stress_mpa", "design_temp_c", "install_temp_c",
])
def test_bool_is_refused_before_unit_conversion_or_subtraction(name):
    with pytest.raises(ValueError):
        pipe_flexibility_screen(**{**RUN, name: True})


@pytest.mark.parametrize("name,value", [
    ("wall_thickness_mm", None), ("outside_diameter_mm", 10**400),
    ("allowable_stress_mpa", ""), ("leg_lengths_m", None), ("leg_lengths_m", 6),
    ("design_temp_c", "150"), ("install_temp_c", None),
    ("straight_line_distance_m", math.nan),
])
def test_unusable_run_input_is_a_value_error(name, value):
    with pytest.raises(ValueError):
        pipe_flexibility_screen(**{**RUN, name: value})


def test_missing_case_is_refused():
    with pytest.raises(ValueError, match="case"):
        screen_flexibility(None)


@pytest.mark.parametrize("name,value", [
    ("outside_diameter_m", 1e308), ("elastic_modulus_pa", 1e308),
    ("leg_length_m", 10**200), ("outside_diameter_m", 10**200),
    ("absorbed_growth_m", 1e308), ("nominal_wall_m", 1e-100),
    ("allowable_stress_range_pa", 1e-310),
])
def test_leg_refuses_unrepresentable_results(name, value):
    with pytest.raises(ValueError):
        guided_cantilever_leg(**{**LEG, name: value})


def test_overflow_cannot_raise_allowable_stress_to_infinity():
    with pytest.raises(ValueError):
        allowable_displacement_stress_range(
            cold_allowable_stress_pa=1e308, hot_allowable_stress_pa=1e308,
            sustained_longitudinal_stress_pa=0, stress_range_factor=1,
        )


def test_zero_growth_keeps_zero_stress_force_and_criterion():
    result = pipe_flexibility_screen(**{**RUN, "design_temp_c": 20.0},
                                     straight_line_distance_m=24, simplified_criterion_constant=1)
    assert result["simplified_criterion_value"] == result["governing_utilisation"] == 0
    assert all(leg["anchor_force_kn"] == 0 for leg in result["legs"])


def test_criterion_refuses_overflowing_span_even_without_growth():
    with pytest.raises(ValueError, match="span"):
        pipe_flexibility_screen(**{**RUN, "anchor_spacing_m": 1e308, "design_temp_c": 20.0},
                                straight_line_distance_m=24, simplified_criterion_constant=1)


def test_mawp_refuses_underflow_instead_of_returning_zero():
    with pytest.raises(ValueError, match="underflow"):
        mawp_from_wall(**{**MAWP, "weld_strength_factor": 1e-320})
