# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Synthetic moment-equilibrium and displacement-scaling checks for girting
# ABOUTME: Independent hand calculations for the bounded slice of issue #1195
"""Check girting similarity against independent synthetic hand calculations.

Calculation basis (no external data): choose a transverse force F = 100 t-force,
a vertical lever l = 4 m and displacement W = 400 t. Moment equilibrium gives
W * HA = F * l * cos(phi), with the common gravity conversion cancelling, so
HA = cos(phi) metres. Elementary trigonometry gives cos(0) = 1,
cos(45 degrees) = sqrt(2)/2 and cos(60 degrees) = 1/2.

Specify synthetic GZ samples independently as (0 degrees, 0 m),
(45 degrees, sqrt(2)/2 m) and (60 degrees, 3/4 m). Thus the first intersection
is at 45 degrees, with a 15-degree margin to the chosen 60-degree deck edge.
The GZ/cos(phi) ratios at the nonzero samples are 1 and 3/2 m; the latter
sets the deck-edge limit F_crit = W * (3/4) / (l * 1/2) = 150 t-force.
Choosing the deck edge at 45 degrees instead gives F_crit = 100 t-force,
HA = sqrt(2)/2 m and zero angular margin at the boundary.

Scale factors 1/4, 1 and 4 are synthetic choices covering smaller, unchanged
and larger loads. Scaling F and W together preserves F/W, every heeling arm
and the equilibrium angle. Scaling W alone multiplies the critical force
because the limiting GZ, lever and cosine remain fixed. The default approx
precision accounts for floating-point trigonometry and the bisection search.
"""

import math

import numpy as np
import pytest

from digitalmodel.tug.stability_girting import (
    assess_girting,
    critical_towline_force,
    heeling_arm_curve,
)


# All physical inputs and expected values follow the hand calculation above.
HEEL_ANGLES_DEG = [0.0, 45.0, 60.0]
GZ_SYNTHETIC = [(0.0, 0.0), (45.0, math.sqrt(2.0) / 2.0), (60.0, 0.75)]
FORCE_T = 100.0
LEVER_M = 4.0
DISPLACEMENT_T = 400.0
SCALE_FACTORS = (0.25, 1.0, 4.0)


@pytest.mark.parametrize("scale", SCALE_FACTORS)
def test_heeling_arm_preserves_force_displacement_ratio(scale):
    """The same force/displacement ratio preserves arms and stable heel."""
    curve = heeling_arm_curve(
        FORCE_T * scale, LEVER_M, DISPLACEMENT_T * scale, HEEL_ANGLES_DEG
    )
    assert [angle for angle, _ in curve] == HEEL_ANGLES_DEG
    assert [arm for _, arm in curve] == pytest.approx(
        [1.0, math.sqrt(2.0) / 2.0, 0.5]
    )

    result = assess_girting(
        GZ_SYNTHETIC, FORCE_T * scale, LEVER_M, DISPLACEMENT_T * scale, 60.0
    )
    assert result.equilibrium_heel_deg == pytest.approx(45.0)
    assert result.margin_deg == pytest.approx(15.0)
    assert result.girting_safe is True


@pytest.mark.parametrize("scale", SCALE_FACTORS)
def test_critical_towline_force_scales_with_displacement(scale):
    """Fixed righting arms require critical force proportional to displacement."""
    reference = critical_towline_force(GZ_SYNTHETIC, LEVER_M, DISPLACEMENT_T, 60.0)
    scaled = critical_towline_force(
        GZ_SYNTHETIC, LEVER_M, DISPLACEMENT_T * scale, 60.0
    )
    assert reference == pytest.approx(150.0)
    assert scaled == pytest.approx(150.0 * scale)
    assert scaled == pytest.approx(reference * scale)


@pytest.mark.parametrize("scale", SCALE_FACTORS)
def test_deck_edge_equilibrium_has_zero_margin(scale):
    """At the hand-calculated boundary, equilibrium has no positive margin."""
    curve = heeling_arm_curve(
        FORCE_T * scale, LEVER_M, DISPLACEMENT_T * scale, [45.0]
    )
    assert [arm for _, arm in curve] == pytest.approx([math.sqrt(2.0) / 2.0])

    result = assess_girting(
        GZ_SYNTHETIC, FORCE_T * scale, LEVER_M, DISPLACEMENT_T * scale, 45.0
    )
    assert result.equilibrium_heel_deg == pytest.approx(45.0)
    assert result.critical_towline_t == pytest.approx(100.0 * scale)
    assert result.margin_deg == pytest.approx(0.0)
    assert result.girting_safe is False


def test_interior_contact_without_restoring_arm_is_unstable():
    # GZ touches zero at 10 degrees but stays negative on either side.
    # The first rising zero lies halfway from -0.01 to +0.01 m.
    curve = [(0, 0), (5, -0.02), (10, 0), (15, -0.01), (20, 0.01)]
    result = assess_girting(curve, 0, 4, 400, 20)
    assert result.equilibrium_heel_deg == pytest.approx(17.5)
    assert result.margin_deg == pytest.approx(2.5)
    assert not assess_girting(curve, 0, 4, 400, 15).girting_safe


@pytest.mark.parametrize("missing, edge", [(math.nan, 25), (None, 12)])
@pytest.mark.parametrize("calculate", [assess_girting, critical_towline_force])
def test_missing_arm_after_contact_is_refused(calculate, missing, edge):
    # The 15-degree sample matters even when it lies past the deck edge.
    curve = [(0, 0), (5, -0.02), (10, 0), (15, missing), (20, -0.01), (25, 0.01)]
    load = (0,) if calculate is assess_girting else ()
    with pytest.raises(ValueError, match="gz_curve"):
        calculate(curve, *load, 4, 400, edge)


def test_complete_curve_after_contact_with_numpy_inputs():
    # With no load the rising zero is 20 + 5 * 0.01 / (0.01 + 0.01) degrees.
    curve = np.array([(0, 0), (5, -0.02), (10, 0), (15, -0.02), (20, -0.01), (25, 0.01)])
    result = assess_girting(curve, np.int32(0), np.int32(4), np.int32(400), np.int32(25))
    assert result.equilibrium_heel_deg == pytest.approx(22.5)
    assert result.margin_deg == pytest.approx(2.5)
    assert result.girting_safe is True
    # Only the last sample has positive GZ. F = W * GZ / (lever * cos(heel)).
    limit = 400 * 0.01 / (4 * math.cos(math.radians(25)))
    assert result.critical_towline_t == pytest.approx(limit)
    assert critical_towline_force(curve, 4, 400, 25) == pytest.approx(limit)


@pytest.mark.parametrize("calculate", [assess_girting, critical_towline_force])
def test_girting_requires_complete_ordered_pairs(calculate):
    load = (10,) if calculate is assess_girting else ()
    for curve in (
        [(0,), (10,)],
        [(0, None), (10, None)],
        np.ma.array([(0, 0), (10, 1)], mask=[(False, True), (False, True)]),
        [(0, 0), (10, 1), (10, 2)],
        [(0, 0), (10, 1), (5, 2)],
    ):
        with pytest.raises(ValueError, match="gz_curve"):
            calculate(curve, *load, 4, 400, 25)


@pytest.mark.parametrize("calculate", [assess_girting, critical_towline_force])
def test_girting_refuses_invalid_coordinates_and_scalars(calculate):
    inputs = dict(tow_point_lever_m=4, displacement_t=400, deck_edge_angle_deg=25)
    if calculate is assess_girting:
        inputs["towline_force_t"] = 0
    for bad in (
        True, np.bool_(True), np.ma.masked, math.nan, math.inf, -math.inf, None,
        np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1 + 0j, "1", "bad",
    ):
        for pair in [(bad, 1), (10, bad)]:
            with pytest.raises(ValueError, match="gz_curve"):
                calculate([(0, 0), pair], **inputs)
        for name in inputs:
            with pytest.raises(ValueError, match=name):
                calculate([], **{**inputs, name: bad})


def test_upright_contact_after_negative_heel_needs_a_rising_crossing():
    # HA = (10 / 400) * 4 * cos(heel) = 0.1 cos(heel) m. Net arms at -5, 0 and
    # +5 deg are +0.010381, 0 and +0.020381 m: no negative-to-positive crossing.
    curve = [(-5, 0.11), (0, 0.10), (5, 0.12), (10, 0.16), (20, 0.25)]
    result = assess_girting(curve, 10, 4, 400, 20)
    assert result.equilibrium_heel_deg is None
    assert result.margin_deg is None
    assert result.girting_safe is False


def test_upright_equilibrium_with_a_real_crossing_or_no_load():
    # Net arm at -5 deg is 0.05 - 0.1 cos(5 deg) = -0.049619 m and 0 at 0 deg,
    # so the rising crossing is at the upright sample.
    rising = [(-5, 0.05), (0, 0.10), (5, 0.12), (10, 0.16), (20, 0.25)]
    result = assess_girting(rising, 10, 4, 400, 20)
    assert result.equilibrium_heel_deg == pytest.approx(0.0)
    assert result.margin_deg == pytest.approx(20.0)
    # With no load the search starts at 0 deg, where GZ is 0 and then rises.
    upright = [(-5, -0.05), (0, 0.0), (5, 0.05), (20, 0.25)]
    result = assess_girting(upright, 0, 4, 400, 20)
    assert result.equilibrium_heel_deg == pytest.approx(0.0)
    assert result.margin_deg == pytest.approx(20.0)
