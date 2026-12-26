"""NumPy real scalars are accepted like Python numbers (#5992).

Expected values are the Python-float results of the same inputs; only the
scalar type differs.
"""

from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.process_piping import (
    B31WallCase,
    GasPipeline,
    LiquidPipeline,
    PowerPiping,
    ProcessPiping,
    compare_b31_wall_thickness,
)
from digitalmodel.process_piping.flange_rating import load_rating_table, rated_pressure
from digitalmodel.process_piping.npsh import npsh_available
from digitalmodel.process_piping.pressure import (
    PressureDesign,
    hydrotest_pressure,
    pressure_thickness,
)

INT_TYPES = [np.int64, np.int32, np.uint32]


@pytest.fixture
def design():
    # NPS 8 seamless, S = 137.9 MPa, E = W = 1, Y = 0.4.
    return PressureDesign(
        pressure_pa=5000000.0,
        outside_diameter_m=0.219075,
        allowable_stress_pa=137.9e6,
        quality_factor=1,
        weld_strength_factor=1,
        y=0.4,
        corrosion_allowance_m=0,
        mechanical_allowance_m=0,
        mill_tolerance_fraction=0,
    )


@pytest.mark.parametrize("kind", INT_TYPES)
def test_b31_3_pressure_thickness_numpy_int(design, kind):
    # t = P D / (2 (S E W + P Y)) = 5e6 x 0.219075 / (2 x 139.9e6) = 3.91485 mm
    expected = pressure_thickness(design).pressure_thickness_m
    result = pressure_thickness(
        replace(design, pressure_pa=kind(5000000), quality_factor=kind(1))
    )
    assert result.pressure_thickness_m == pytest.approx(expected, rel=1e-15)


@pytest.mark.parametrize("kind", [np.int64, np.int32, np.float32])
def test_b31_comparison_numpy_scalar(kind):
    case = B31WallCase(
        pressure_pa=10e6,
        outside_diameter_m=0.3239,
        corrosion_allowance_m=0.003,
        mill_tolerance_fraction=0.125,
        smys_pa=241e6,
        smts_pa=414e6,
        b31_1=PowerPiping(118e6, 1, 1, 0.4),
        b31_3=ProcessPiping(138e6, 1, 1, 0.4),
        b31_4=LiquidPipeline(0.72, 1),
        b31_8=GasPipeline(0.5, 1, 0.967),
    )
    expected = compare_b31_wall_thickness(case)
    result = compare_b31_wall_thickness(replace(case, pressure_pa=kind(10000000)))
    for got, want in zip(result.results, expected.results):
        assert got.nominal_thickness_m == pytest.approx(want.nominal_thickness_m, rel=1e-6)


@pytest.mark.parametrize("kind", INT_TYPES)
def test_npsh_numpy_int(kind):
    # (101325 - 2339) / (998.2 x 9.80665) - 3.0 - 1.2 = 5.91197 m
    npsha = npsh_available(
        surface_pressure_pa_abs=kind(101325),
        vapour_pressure_pa_abs=kind(2339),
        density_kg_m3=998.2,
        surface_height_m=np.int32(-3),
        suction_loss_m=1.2,
    )
    assert npsha == pytest.approx(5.91197, abs=1e-5)


def test_hydro_numpy_int_longitudinal_stress():
    values = dict(
        design_pressure_pa=4e6,
        design_allowable_pa=138e6,
        test_allowable_pa=150e6,
        design_temperature_k=423.15,
        test_temperature_k=293.15,
        outside_diameter_m=0.168275,
        minimum_test_wall_m=0.006223,
        test_yield_pa=240e6,
        component_test_limit_pa=10e6,
    )
    expected = hydrotest_pressure(**values, other_longitudinal_stress_pa=0)
    result = hydrotest_pressure(**values, other_longitudinal_stress_pa=np.int32(0))
    assert result.target_pressure_pa == expected.target_pressure_pa


def test_flange_rating_numpy_int_temperature():
    table = load_rating_table(
        Path(__file__).parent / "data" / "b16_5_group_1_1_test_values.yaml"
    )
    result = rated_pressure(table, 150, np.int64(250))
    assert result.rated_pressure_psig == pytest.approx(245.0)


@pytest.mark.parametrize(
    "value, match",
    [
        (np.float64("nan"), "finite"),
        (np.float32("inf"), "finite"),
        (np.int64(0), "positive"),
        (np.int32(-5), "positive"),
        (np.bool_(True), "finite"),
        (np.array([5000000]), "finite"),
        ("5000000", "finite"),
        (None, "finite"),
    ],
)
def test_bad_numpy_inputs_still_refused(design, value, match):
    with pytest.raises(ValueError, match=match):
        pressure_thickness(replace(design, pressure_pa=value))


@pytest.mark.parametrize("value", [np.float64("nan"), np.bool_(False), np.int32(-1)])
def test_bad_numpy_inputs_refused_by_npsh(value):
    with pytest.raises(ValueError):
        npsh_available(
            surface_pressure_pa_abs=101325.0,
            vapour_pressure_pa_abs=2339.0,
            density_kg_m3=998.2,
            surface_height_m=0.0,
            suction_loss_m=value,
        )
