# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Sign and range checks on mudmat soil strength inputs (issue #5990).

Inputs are the synthetic reproduction cases in issue #5990. A negative
undrained shear strength or effective cohesion has no physical meaning; an
interface friction angle outside [0, 90) deg and a friction angle >= 90 deg
make tan() negative or unbounded.
"""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity


def _undrained(**overrides):
    kwargs = dict(
        width_b_m=5.0,
        length_l_m=10.0,
        embedment_depth_m=0.0,
        condition="undrained",
        submerged_unit_weight_kn_m3=6.0,
        vertical_load_kn=500.0,
        undrained_shear_strength_kpa=10.0,
    )
    kwargs.update(overrides)
    return mudmat_bearing_capacity(**kwargs)


def _drained(**overrides):
    kwargs = dict(
        width_b_m=4.0,
        length_l_m=4.0,
        embedment_depth_m=0.0,
        condition="drained",
        submerged_unit_weight_kn_m3=9.0,
        vertical_load_kn=500.0,
        friction_angle_deg=30.0,
        effective_cohesion_kpa=0.0,
    )
    kwargs.update(overrides)
    return mudmat_bearing_capacity(**kwargs)


@pytest.mark.parametrize("su", [-10.0, -1e-9, np.int32(-10), np.float64(-10.0)])
def test_negative_undrained_shear_strength_is_refused(su):
    with pytest.raises(ValueError, match="undrained_shear_strength_kpa"):
        _undrained(undrained_shear_strength_kpa=su)


@pytest.mark.parametrize("c", [-50.0, np.int32(-50)])
def test_negative_effective_cohesion_is_refused(c):
    with pytest.raises(ValueError, match="effective_cohesion_kpa"):
        _drained(effective_cohesion_kpa=c)


@pytest.mark.parametrize("delta", [-20.0, 90.0, 120.0, np.int32(-20)])
def test_interface_friction_angle_outside_range_is_refused(delta):
    with pytest.raises(ValueError, match="interface_friction_angle_deg"):
        _drained(interface_friction_angle_deg=delta)


@pytest.mark.parametrize("phi", [89.9, 90.0, 120.0])
def test_friction_angle_at_or_above_90_deg_is_refused(phi):
    with pytest.raises(ValueError, match="friction_angle_deg"):
        _drained(friction_angle_deg=phi)


def test_nan_strength_still_refused():
    with pytest.raises(ValueError):
        _undrained(undrained_shear_strength_kpa=float("nan"))


def test_valid_boundary_values_still_accepted():
    # su = 0 and delta = 0 are physical limits; they give zero sliding resistance.
    assert _undrained(undrained_shear_strength_kpa=0.0).sliding_capacity_kn == 0.0
    r = _drained(interface_friction_angle_deg=0.0)
    assert r.sliding_capacity_kn == 0.0
    assert math.isfinite(r.vertical_capacity_kn) and r.vertical_capacity_kn > 0.0
    assert _undrained(undrained_shear_strength_kpa=np.int32(10)).vertical_capacity_kn > 0.0
    assert _drained(friction_angle_deg=np.int32(30)).vertical_capacity_kn > 0.0
