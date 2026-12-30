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


@pytest.mark.parametrize("curve, force, edge, gz, safe", [
    ([(0, 0), (10, .30), (30, .34)], 34.5, 20, .32, False),
    ([(0, 0), (10, .15), (20, .30)], 24, 18, .27, True),
])
def test_deck_edge_between_gz_samples(curve, force, edge, gz, safe):
    result = assess_girting(curve, force, 4, 400, edge)
    assert result.girting_safe is safe
    assert result.critical_towline_t == pytest.approx(100 * gz / math.cos(math.radians(edge)))
    if safe:
        heel = result.equilibrium_heel_deg
        assert .015 * heel == pytest.approx(.24 * math.cos(math.radians(heel)))


def test_interior_contact_needs_a_rising_crossing():
    curve = [(0, 0), (5, -.02), (10, 0), (15, -.01), (20, .01)]
    result = assess_girting(curve, 0, 4, 400, 20)
    # GZ only touches zero at 10. The sign changes halfway from 15 to 20.
    assert result.equilibrium_heel_deg == pytest.approx(17.5)
    assert result.margin_deg == pytest.approx(2.5)
    small = assess_girting(curve, .00001, 4, 400, 20)
    assert small.equilibrium_heel_deg == pytest.approx(17.5, abs=.000025)


def test_critical_load_at_interior_peak_has_no_restoring_margin():
    # The positive arm equals GZ at the peak but exceeds it on either side.
    curve = [(0, 0), (10, .1 * math.cos(math.radians(10))), (20, 0)]
    result = assess_girting(curve, 10, 4, 400, 20)
    assert result.equilibrium_heel_deg is None
    assert not result.girting_safe


@pytest.mark.parametrize("curve, edge, heel", [
    ([(0, 0), (5, 0), (10, .02), (20, .10), (30, .15)], 25, 5),
    ([(0, 0), (10, 0), (20, .05)], 20, 10),
    ([(0, 0), (5, -.02), (10, 0), (15, 0), (20, .01)], 20, 15),
])
def test_zero_load_equilibrium_at_end_of_neutral_interval(curve, edge, heel):
    # At zero force the arm vanishes. GZ first rises above zero just
    # beyond the last neutral knot, also the limit for a small positive load.
    result = assess_girting(curve, 0, 4, 400, edge)
    assert result.equilibrium_heel_deg == heel
    assert result.margin_deg == edge - heel
    assert result.girting_safe
    small = assess_girting(curve, 1e-6, 4, 400, edge)
    # The arm is at most 1e-8 m and the least rising slope is .01 / 5 m/deg.
    assert heel < small.equilibrium_heel_deg <= heel + 1e-8 / (.01 / 5)
    assert small.girting_safe


def test_zero_load_without_a_rise_has_no_equilibrium():
    curve = np.array([[0, 0], [5, 0], [10, 0]], dtype=np.int32)
    result = assess_girting(curve, np.int32(0), np.int32(4), np.int32(400), np.int32(10))
    assert result.equilibrium_heel_deg is None
    assert result.margin_deg is None
    assert not result.girting_safe


def test_girting_requires_both_finite_curve_columns():
    curve = np.array([[0, 0], [10, 1], [20, 2]], dtype=np.int32)
    assert assess_girting(curve, np.int32(0), 4, 400, 20).equilibrium_heel_deg == 0
    masked = np.ma.array(curve, mask=[[False, True]] * len(curve))
    for invalid in (None, curve[:, :1], masked,
                    [(0, 0), (10, np.nan), (20, np.nan)]):
        with pytest.raises(ValueError, match="gz_curve"):
            assess_girting(invalid, 0, 4, 400, 20)


def test_unstable_upright_under_zero_load():
    curve = [(0, 0), (5, -.02), (10, -.01), (15, .02), (20, .06)]
    result = assess_girting(curve, 0, 4, 400, 20)
    assert result.equilibrium_heel_deg == pytest.approx(10 + 5 / 3)


@pytest.mark.parametrize("curve", [
    [], [(0, 0), (10, .15), (10, .35), (20, .4)], [(0, 0), (20, math.nan)],
])
def test_unusable_righting_curve(curve):
    with pytest.raises(ValueError):
        assess_girting(curve, 25, 4, 400, 20)


def test_boolean_lever_has_no_capacity():
    with pytest.raises(ValueError, match="tow_point_lever_m"):
        assess_girting([(0, 0), (10, .15), (20, .30)], 24, True, 400, 10)


def test_signed_heel_curve_uses_towline_side_deck_edge():
    # Review round 2, point 2: a port/starboard curve mirrored about the
    # origin. Equilibrium 10 + 5/3 deg, margin 20 - 11.667 = 8.333 deg.
    one_side = [(0, 0), (5, -.02), (10, -.01), (15, .02), (20, .06)]
    curve = [(-a, -b) for a, b in one_side[:0:-1]] + one_side
    result = assess_girting(curve, 0, 4, 400, 20)
    assert result.equilibrium_heel_deg == pytest.approx(10 + 5 / 3)
    assert result.margin_deg == pytest.approx(20 - (10 + 5 / 3))
    # 400 / 4 * 0.06 / cos(20 deg) = 6.385 tf
    assert result.critical_towline_t == pytest.approx(100 * .06 / math.cos(math.radians(20)))


def test_signed_curve_interpolates_upright():
    # Knots at -10 and +10 deg: upright GZ interpolates to 0.
    result = assess_girting([(-10, -.15), (10, .15), (20, .30)], 24, 4, 400, 18)
    plain = assess_girting([(0, 0), (10, .15), (20, .30)], 24, 4, 400, 18)
    assert result.equilibrium_heel_deg == pytest.approx(plain.equilibrium_heel_deg)
    assert result.critical_towline_t == pytest.approx(plain.critical_towline_t)


@pytest.mark.parametrize("curve", [
    [(5, .3), (10, .2), (15, .1), (20, 0)],   # point 3: no upright coverage
    [(-20, -.3), (-5, -.1)],                  # towline side missing
    [(0, .05), (10, .15), (20, .30)],         # positive upright GZ
])
def test_curve_without_towline_side_upright_is_refused(curve):
    with pytest.raises(ValueError, match="gz_curve"):
        critical_towline_force(curve, 4, 400, 20)
    with pytest.raises(ValueError, match="gz_curve"):
        assess_girting(curve, 10, 4, 400, 20)
