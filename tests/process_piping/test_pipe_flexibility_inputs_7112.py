"""#7112 findings F15 to F17: pipe_flexibility refuses leg inputs with ValueError.

F15: a subnormal leg underflowed L^2 to zero and raised ZeroDivisionError.
F16: a 1e300 m leg overflowed L^3 and raised OverflowError.
F17: a string leg list was iterated character by character and a bool leg was
read as 1 m. The synthetic inputs are those of the module report's H18 run;
they are not values read from B31.3 tables.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.process_piping.pipe_flexibility import (
    guided_cantilever_leg,
    pipe_flexibility_screen,
)

H18 = {"outside_diameter_mm": 168.3, "wall_thickness_mm": 7.11,
       "design_pressure_barg": 20.0, "design_temp_c": 150.0,
       "install_temp_c": 20.0, "leg_lengths_m": [6.0, 3.0],
       "anchor_spacing_m": 30.0, "corrosion_allowance_mm": 1.5,
       "mill_tolerance_fraction": 0.125, "allowable_stress_mpa": 138.0,
       "cold_allowable_stress_mpa": 138.0, "hot_allowable_stress_mpa": 130.0,
       "elastic_modulus_gpa": 200.0,
       "thermal_expansion_coefficient_per_c": 1.2e-5, "quality_factor": 1.0,
       "weld_strength_factor": 1.0, "y": 0.4, "stress_range_factor": 1.0,
       "simplified_criterion_constant": 213.2, "straight_line_distance_m": 24.0}
LEG = {"outside_diameter_m": 0.1683, "nominal_wall_m": 0.00711, "absorbed_growth_m": 0.0468,
       "elastic_modulus_pa": 200e9, "allowable_stress_range_pa": 205e6}


@pytest.mark.parametrize("leg", [1e-200, 5e-324, 1e-110])
def test_f15_subnormal_or_underflowing_leg_is_refused(leg):
    with pytest.raises(ValueError, match="leg_length_m"):
        guided_cantilever_leg(leg_length_m=leg, **LEG)
    with pytest.raises(ValueError, match="leg_length_m"):
        pipe_flexibility_screen(**{**H18, "leg_lengths_m": [leg]})


@pytest.mark.parametrize("leg", [1e300, 1e150])
def test_f16_overflowing_leg_is_refused(leg):
    with pytest.raises(ValueError, match="leg_length_m"):
        guided_cantilever_leg(leg_length_m=leg, **LEG)


def test_f16_overflowing_results_are_refused():
    with pytest.raises(ValueError, match="not finite"):
        guided_cantilever_leg(leg_length_m=1.0, **{**LEG, "elastic_modulus_pa": 1e300,
                                                    "absorbed_growth_m": 1e10})


@pytest.mark.parametrize("legs", ["6", "60", b"6"])
def test_f17_string_leg_list_is_refused(legs):
    with pytest.raises(ValueError, match="leg_lengths_m"):
        pipe_flexibility_screen(**{**H18, "leg_lengths_m": legs})


@pytest.mark.parametrize("legs", [[True], [6.0, False], ["6"], [None]])
def test_f17_non_number_leg_is_refused(legs):
    with pytest.raises(ValueError, match="leg_lengths_m"):
        pipe_flexibility_screen(**{**H18, "leg_lengths_m": legs})


def test_h18_legs_are_unchanged():
    r = pipe_flexibility_screen(**H18)
    six, three = r["legs"]
    # sigma = 3 E D delta / L^2 with delta = 30 m x 1.2e-5 /C x 130 C.
    delta = 30.0 * 1.2e-5 * 130.0
    assert six["bending_stress_range_mpa"] == pytest.approx(
        3 * 200e9 * 0.1683 * delta / 36.0 / 1e6, rel=1e-12)
    assert three["bending_stress_range_mpa"] == pytest.approx(
        3 * 200e9 * 0.1683 * delta / 9.0 / 1e6, rel=1e-12)
    assert math.isfinite(three["anchor_force_kn"])
