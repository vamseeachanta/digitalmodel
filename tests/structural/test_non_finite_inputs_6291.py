"""Non-finite and zero-thickness inputs are refused, not passed through (#6291).

A NaN compares False against every limit, so a NaN utilisation or capacity
reports neither a pass nor a fail. Each helper below used to return NaN (or
raise ZeroDivisionError at zero thickness) instead of raising ValueError.
"""

import math

import numpy as np
import pytest

from digitalmodel.fatigue.hotspot_stress import extrapolate_hotspot_linear
from digitalmodel.structural.stress.vm_stress import (
    MaterialProperties,
    PipeGeometry,
    PipeStressAnalyzer,
)
from digitalmodel.structural.structural_analysis import (
    STEEL_S355,
    ColumnBucklingAnalyzer,
    PlateBucklingAnalyzer,
)

BAD = [math.nan, math.inf, -math.inf]


@pytest.fixture
def pipe():
    material = MaterialProperties(
        yield_strength=5.52e8,
        ultimate_strength=6.20e8,
        elastic_modulus=2.1e11,
        poisson_ratio=0.3,
    )
    return PipeStressAnalyzer(PipeGeometry(0.24765, 0.034925), material)


# --- hot-spot linear extrapolation -----------------------------------------

@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("position", [0, 1, 2])
def test_hotspot_linear_refuses_non_finite(position, bad):
    args = [25.0, 200.0, 180.0]
    args[position] = bad
    with pytest.raises(ValueError, match="must be"):
        extrapolate_hotspot_linear(*args)


@pytest.mark.parametrize("thickness", [0.0, -25.0])
def test_hotspot_linear_refuses_non_positive_thickness(thickness):
    with pytest.raises(ValueError, match="plate_thickness"):
        extrapolate_hotspot_linear(thickness, 200.0, 180.0)


def test_hotspot_linear_numpy_int_matches_float():
    as_int = extrapolate_hotspot_linear(np.int32(25), np.int32(200), np.int64(180))
    as_float = extrapolate_hotspot_linear(25.0, 200.0, 180.0)
    assert as_int.hotspot_stress == pytest.approx(1.67 * 200.0 - 0.67 * 180.0)
    assert as_int.hotspot_stress == as_float.hotspot_stress
    assert as_int.gradient == as_float.gradient


# --- pipe pressure stresses ------------------------------------------------

@pytest.mark.parametrize("bad", BAD)
def test_pressure_stresses_refuse_non_finite_internal(pipe, bad):
    with pytest.raises(ValueError, match="internal_pressure"):
        pipe.calculate_pressure_stresses(bad)


@pytest.mark.parametrize("bad", BAD)
def test_pressure_stresses_refuse_non_finite_external(pipe, bad):
    with pytest.raises(ValueError, match="external_pressure"):
        pipe.calculate_pressure_stresses(1.0e7, bad)


def test_pressure_stresses_still_refuse_negative(pipe):
    with pytest.raises(ValueError):
        pipe.calculate_pressure_stresses(-1.0)


def test_pressure_stresses_numpy_int_matches_float(pipe):
    as_int = pipe.calculate_pressure_stresses(np.int32(10_000_000))
    as_float = pipe.calculate_pressure_stresses(1.0e7)
    for key, value in as_float.items():
        assert as_int[key] == pytest.approx(value)
        assert math.isfinite(as_int[key])


# --- Johnson-Ostenfeld and EC3 chi ------------------------------------------

@pytest.mark.parametrize("bad", BAD)
def test_johnson_ostenfeld_refuses_non_finite(bad):
    with pytest.raises(ValueError, match="sigma_e"):
        PlateBucklingAnalyzer(STEEL_S355).johnson_ostenfeld(bad)


def test_johnson_ostenfeld_numpy_int_matches_float():
    analyzer = PlateBucklingAnalyzer(STEEL_S355)
    fy = STEEL_S355.yield_strength
    sigma_e = 0.8 * fy  # inelastic branch
    expected = fy * (1 - fy / (4 * sigma_e))
    assert analyzer.johnson_ostenfeld(sigma_e) == pytest.approx(expected)
    assert analyzer.johnson_ostenfeld(np.int64(int(sigma_e))) == pytest.approx(
        fy * (1 - fy / (4 * int(sigma_e)))
    )


@pytest.mark.parametrize("bad", BAD)
def test_reduction_factor_refuses_non_finite(bad):
    with pytest.raises(ValueError, match="lambda_bar"):
        ColumnBucklingAnalyzer(STEEL_S355).reduction_factor(bad, "b")


def test_reduction_factor_numpy_int_matches_float():
    analyzer = ColumnBucklingAnalyzer(STEEL_S355)
    assert analyzer.reduction_factor(np.int32(1), "b") == pytest.approx(
        analyzer.reduction_factor(1.0, "b")
    )
    # EC3 curve b at lambda_bar = 1.0: phi = 0.5 (1 + 0.34 * 0.8 + 1) = 1.136
    phi = 0.5 * (1 + 0.34 * 0.8 + 1.0)
    assert analyzer.reduction_factor(1.0, "b") == pytest.approx(
        1 / (phi + math.sqrt(phi**2 - 1.0))
    )
