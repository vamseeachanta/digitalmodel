"""pipe_flexibility refuses unusable leg lengths with ValueError (#7112, F15 to F17)."""

import math

import pytest

from digitalmodel.process_piping.pipe_flexibility import (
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
    1e300,  # F16: L^3 raised OverflowError in the anchor force.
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
