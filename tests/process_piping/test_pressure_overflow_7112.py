"""pressure refuses float overflow and underflow with ValueError (#7112, F14)."""

import math

import pytest

from digitalmodel.process_piping.pressure import (
    PressureDesign,
    hydrotest_pressure,
    pressure_thickness,
)

DESIGN = dict(pressure_pa=10e6, outside_diameter_m=0.2731, allowable_stress_pa=138e6,
              quality_factor=1.0, weld_strength_factor=1.0, y=0.4,
              corrosion_allowance_m=0.003, mechanical_allowance_m=0.0,
              mill_tolerance_fraction=0.125)
HYDRO = dict(design_pressure_pa=10e6, design_allowable_pa=138e6, test_allowable_pa=138e6,
             design_temperature_k=400.0, test_temperature_k=293.0,
             outside_diameter_m=0.2731, minimum_test_wall_m=0.008, test_yield_pa=241e6,
             other_longitudinal_stress_pa=0.0, component_test_limit_pa=30e6)


@pytest.mark.parametrize("change", [
    # S*E underflows to 0.0: P/(S*E) raised ZeroDivisionError.
    {"pressure_pa": 1e-320, "allowable_stress_pa": 5e-324, "quality_factor": 0.5},
    {"pressure_pa": 1e-300, "allowable_stress_pa": 1e-300, "quality_factor": 1e-30},
])
def test_pressure_thickness_underflow_is_a_value_error(change):
    with pytest.raises(ValueError, match="underflow"):
        pressure_thickness(PressureDesign(**{**DESIGN, **change}))


@pytest.mark.parametrize("change", [
    # ro*ro overflows: the yield limit was NaN and the full 1.5P target was
    # returned as not reduced for yield, so the yield screen was skipped.
    {"outside_diameter_m": 1e308, "minimum_test_wall_m": 1.0},
    {"outside_diameter_m": 1e200, "minimum_test_wall_m": 1e199},
])
def test_hydrotest_geometry_overflow_is_refused(change):
    with pytest.raises(ValueError, match="overflow"):
        hydrotest_pressure(**{**HYDRO, **change})


@pytest.mark.parametrize("change", [
    # ri*ri underflows to 0.0: raised ZeroDivisionError.
    {"outside_diameter_m": 1e-300, "minimum_test_wall_m": 1e-301},
    # ro*ro is subnormal: the yield limit lost precision (52.85 MPa against 52.90 MPa).
    {"outside_diameter_m": 1e-160, "minimum_test_wall_m": 1e-161},
])
def test_hydrotest_geometry_underflow_is_refused(change):
    with pytest.raises(ValueError, match="underflow"):
        hydrotest_pressure(**{**HYDRO, **change})


def test_hydrotest_required_pressure_overflow_is_refused():
    # St/S = 138e6 / 1e-320 overflows: required pressure inf was returned.
    with pytest.raises(ValueError, match="overflow"):
        hydrotest_pressure(**{**HYDRO, "design_allowable_pa": 1e-320})


def test_ordinary_case_is_unchanged():
    r = hydrotest_pressure(**HYDRO)
    assert r.required_pressure_pa == 15e6
    ro, ri = 0.2731 / 2, 0.2731 / 2 - 0.008
    hoop = 241e6 * (ro * ro - ri * ri) / (ro * ro + ri * ri)
    assert r.yield_pressure_limit_pa == hoop
    assert math.isclose(r.target_pressure_pa, hoop, rel_tol=0.0)
    assert r.reduced_for_yield is True
