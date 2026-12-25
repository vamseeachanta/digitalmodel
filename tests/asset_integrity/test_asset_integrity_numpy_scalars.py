"""NumPy scalar inputs to asset-integrity helpers (issue #6033).

Each NumPy result is compared with the same call made with Python scalars.
"""

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.cylinder_pressure_limits import (
    CylinderPressureInputs,
    hoop_pressure_limits,
)
from digitalmodel.asset_integrity.metal_loss_flaw_geometry import (
    FlawFootprint,
    project_flaw_extents,
)
from digitalmodel.asset_integrity.pressure_vessel_metal_loss import (
    ShellInputs,
    evaluate_shell_loss,
)
from digitalmodel.asset_integrity.thickness_profile_statistics import (
    ThicknessReadings,
    sample_thickness_statistics,
)

INT_TYPES = (np.int64, np.int32, np.uint16)


def _cylinder(cast):
    return CylinderPressureInputs(
        inner_radius_m=cast(1), wall_thickness_m=0.025, pressure_pa=cast(2_000_000),
        allowable_stress_pa=cast(138_000_000), joint_efficiency_ratio=cast(1),
        supplemental_thickness_m=0.0, longitudinal_pressure_coefficient_ratio=0.4,
    )


@pytest.mark.parametrize("cast", (np.int64, np.int32))
def test_cylinder_hoop_limit_accepts_numpy_integers(cast):
    result = hoop_pressure_limits(_cylinder(cast))
    assert result.rational_pressure_limit_pa == pytest.approx(138e6 * 0.025 / 1.015, rel=1e-12)
    assert result == hoop_pressure_limits(_cylinder(int))


@pytest.mark.parametrize("cast", INT_TYPES)
def test_shell_loss_accepts_numpy_integers(cast):
    result = evaluate_shell_loss(ShellInputs(cast(2), cast(500), cast(12)), cast(2))
    assert result.hoop_stress_mpa == pytest.approx(100.0, rel=1e-12)
    assert result.longitudinal_stress_mpa == pytest.approx(50.0, rel=1e-12)
    assert result.remaining_thickness_mm == pytest.approx(10.0, rel=1e-12)


@pytest.mark.parametrize("cast", INT_TYPES)
def test_flaw_extents_accept_numpy_integers(cast):
    extents = project_flaw_extents(FlawFootprint(cast(1), 0.04, cast(0)))
    reference = project_flaw_extents(FlawFootprint(1, 0.04, 0.0))
    assert extents.longitudinal_m == pytest.approx(reference.longitudinal_m, rel=1e-12)
    assert extents.circumferential_m == pytest.approx(reference.circumferential_m, rel=1e-12)


def test_thickness_readings_accept_numpy_scalars():
    readings = np.array([10, 12, 11], dtype=np.int32)
    result = sample_thickness_statistics(ThicknessReadings(tuple(readings)))
    reference = sample_thickness_statistics(ThicknessReadings((10.0, 12.0, 11.0)))
    assert result.mean_m == pytest.approx(reference.mean_m, rel=1e-12)
    assert result.minimum_m == pytest.approx(reference.minimum_m, rel=1e-12)
    assert result.coefficient_of_variation_ratio == pytest.approx(
        reference.coefficient_of_variation_ratio, rel=1e-12)


@pytest.mark.parametrize("bad", (np.float64("nan"), np.float32("inf"), np.bool_(True), True, "1"))
def test_invalid_scalars_still_rejected(bad):
    with pytest.raises(ValueError):
        FlawFootprint(bad, 0.04, 0.0)
    with pytest.raises(ValueError):
        evaluate_shell_loss(ShellInputs(bad, 500, 12), 2)
    with pytest.raises(ValueError):
        CylinderPressureInputs(bad, 0.025, 2e6, 138e6, 1.0, 0.0, 0.4)
    with pytest.raises(ValueError):
        ThicknessReadings((bad, 0.01))


def test_numpy_float32_inputs_match_python_floats():
    result = project_flaw_extents(FlawFootprint(np.float32(0.5), np.float32(0.25), 0.0))
    assert math.isclose(result.longitudinal_m, 0.5) and math.isclose(result.circumferential_m, 0.25)


def test_unsigned_loss_beyond_wall_is_rejected_not_wrapped():
    # uint16(12) - uint16(13) wraps to 65535 unless inputs are converted to float.
    with pytest.raises(ValueError, match="consumes the whole wall"):
        evaluate_shell_loss(ShellInputs(np.uint16(2), np.uint16(500), np.uint16(12)), np.uint16(13))


def test_int32_products_do_not_overflow():
    big = np.int32(2_000_000_000)
    result = evaluate_shell_loss(ShellInputs(big, big, np.int32(10)), np.int32(0))
    assert result.hoop_stress_mpa == pytest.approx(4e17, rel=1e-12)
    assert type(result.hoop_stress_mpa) is float
