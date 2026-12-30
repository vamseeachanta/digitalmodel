# ABOUTME: Tug girting/capsize analysis — towline heeling arm vs GZ, equilibrium & self-righting
# ABOUTME: Reuses naval_architecture GZ-curve helpers; girting is the signature tug failure mode
"""Tug stability & girting analysis (issue #1195).

Girting (girding) is the signature catastrophic failure mode for tugs: a
transverse towline load applied at the towing point heels the tug, and if the
heeling arm exceeds the righting arm before the deck edge immerses, the tug
capsizes — often too rapidly for the crew to escape (e.g. MAIB *Biter*, 2023).

The towline acts like a wind load: a heeling arm curve competes with the GZ
(righting arm) curve, so this module reuses the GZ-curve helpers already in
`naval_architecture.floating_platform_stability`.

References:
    - West P&I / Britannia P&I loss-prevention bulletins on tug girting
    - MAIB report: girting and capsize of tug *Biter* (2023)
    - SNAME PNA Ch.3; IMO IS Code (intact stability)
"""

import math
from dataclasses import dataclass

from digitalmodel.naval_architecture.floating_platform_stability import (
    compute_area_under_gz,
    compute_gz_curve,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite_values, non_negative, positive
from digitalmodel.tug._inputs import _checked


@dataclass
class GirtingResult:
    """Girting assessment for a given towline load."""

    towline_force_t: float  # transverse towline load, tonnes-force
    tow_point_lever_m: float  # vertical lever, tow point to lateral-resistance centre
    equilibrium_heel_deg: (
        float | None
    )  # rising crossing, or None if none found in the sampled range
    deck_edge_angle_deg: float
    margin_deg: float | None  # deck edge minus heel, None without a crossing
    critical_towline_t: float  # max towline load before capsize/down-flooding
    girting_safe: bool


def heeling_arm_curve(
    towline_force_t: float,
    tow_point_lever_m: float,
    displacement_t: float,
    heel_angles_deg: list[float] | None = None,
) -> list[tuple[float, float]]:
    """Towline heeling arm vs heel angle.

    HA(phi) = (F_t / W) * lever * cos(phi)

    The heeling moment from a transverse force reduces with cos(phi) as the
    tug heels; dividing by displacement gives an arm in metres, directly
    comparable to GZ.

    Args:
        towline_force_t: transverse towline load, tonnes-force.
        tow_point_lever_m: vertical distance from the towing point to the
            centre of lateral resistance (the heeling lever).
        displacement_t: tug displacement, tonnes.
        heel_angles_deg: heel angles to evaluate (default 0..90 step 5).

    Returns:
        List of (heel_deg, heeling_arm_m) pairs.
    """
    towline_force_t = _checked(non_negative, "towline_force_t", towline_force_t)
    tow_point_lever_m = _checked(non_negative, "tow_point_lever_m", tow_point_lever_m)
    displacement_t = _checked(positive, "displacement_t", displacement_t)
    if heel_angles_deg is None:
        heel_angles_deg = list(range(0, 91, 5))

    base = (towline_force_t / displacement_t) * tow_point_lever_m
    return [(h, base * math.cos(math.radians(h))) for h in heel_angles_deg]


def _interp(curve: list[tuple[float, float]], angle: float) -> float:
    """Linear interpolation of a (heel, value) curve at `angle`."""
    if angle <= curve[0][0]:
        return curve[0][1]
    if angle >= curve[-1][0]:
        return curve[-1][1]
    for i in range(1, len(curve)):
        h0, v0 = curve[i - 1]
        h1, v1 = curve[i]
        if h0 <= angle <= h1:
            t = (angle - h0) / (h1 - h0) if h1 != h0 else 0.0
            return v0 + t * (v1 - v0)
    return curve[-1][1]


def _girting_inputs(curve, lever, displacement, edge):
    """Ordered finite heel/GZ pairs spanning upright and positive finite geometry."""
    lever = _checked(positive, "tow_point_lever_m", lever)
    displacement = _checked(positive, "displacement_t", displacement)
    edge = _checked(positive, "deck_edge_angle_deg", edge)
    pairs = finite_values("gz_curve", curve)
    if pairs.ndim != 2 or pairs.shape[1] != 2:
        raise ValueError("gz_curve must contain (heel, GZ) pairs")
    points = [(float(angle), float(gz)) for angle, gz in pairs]
    if len(points) < 2 or any(b[0] <= a[0] for a, b in zip(points, points[1:])):
        raise ValueError("gz_curve needs at least two strictly increasing heel angles")
    # The towline heels the tug to positive angles only; the deck edge on that
    # side bounds the screen. Negative (opposite-side) heels are dropped, so a
    # curve signed for port and starboard is read on the towline side only.
    if points[0][0] > 0 or points[-1][0] <= 0:
        raise ValueError(
            "gz_curve must cover upright: first heel <= 0 deg and last heel > 0 deg, "
            f"got {points[0][0]!r} to {points[-1][0]!r}"
        )
    if points[0][0] < 0:
        points = [(0.0, _interp(points, 0.0))] + [p for p in points if p[0] > 0]
    # A positive upright GZ lists the tug away from the towline, outside the
    # towline-side domain, and leaves no rising crossing for small loads.
    if points[0][1] > 0:
        raise ValueError(f"gz_curve upright GZ must be <= 0 m, got {points[0][1]!r}")
    if points[0][0] < edge < points[-1][0]:
        points = [(h, gz) for h, gz in points if h < edge] + [(edge, _interp(points, edge))]
    return points, lever, displacement, edge


def _equilibrium_heel(curve, arm):
    """First rising crossing for a finite, nonnegative upright arm in metres.

    _girting_inputs supplies finite (heel_deg, GZ_m) pairs in increasing
    order from upright, clipped at the deck edge or the end of the data.
    """
    arm = _checked(non_negative, "arm", arm)
    # Check the interpolated endpoints as well as the original samples.
    curve = finite_values("gz_curve", curve).tolist()
    for (h0, g0), (h1, g1) in zip(curve, curve[1:]):
        gap0 = g0 - arm * math.cos(math.radians(h0))
        gap1 = g1 - arm * math.cos(math.radians(h1))
        # Judge each knot on its outgoing segment, including upright and
        # the end of a neutral interval. A falling gap may cross again later.
        if gap0 == 0:
            slope = (g1 - g0) / (h1 - h0) + math.radians(arm) * math.sin(math.radians(h0))
            # At zero slope only a loaded arm gives positive curvature below 90°.
            if slope > 0 or (slope == 0 and arm > 0 and h0 < 90):
                return h0
            if slope == 0:
                continue
        if gap0 > 0 or gap1 < 0:
            continue
        if gap1 == 0:
            # Only the last point has no outgoing segment to check.
            if h1 == curve[-1][0]:
                return h1
        else:
            lo, hi = h0, h1
            for _ in range(55):
                mid = (lo + hi) / 2
                gz = g0 + (g1 - g0) * (mid - h0) / (h1 - h0)
                if gz >= arm * math.cos(math.radians(mid)):
                    hi = mid
                else:
                    lo = mid
            return hi
    return None


def _critical_force(curve, lever, displacement, edge):
    # On each linear GZ segment below 90 degrees, GZ - A cos(heel)
    # is convex for A >= 0. Its maximum occurs at an endpoint.
    ratio = max((gz / math.cos(math.radians(h)) for h, gz in curve
                 if 0 < h <= edge and h < 90 and gz > 0), default=0.0)
    return displacement / lever * ratio


def critical_towline_force(
    gz_curve: list[tuple[float, float]],
    tow_point_lever_m: float,
    displacement_t: float,
    deck_edge_angle_deg: float,
) -> float:
    """Limiting transverse towline force for equilibrium up to the deck edge.

    The limiting load itself can give only an unstable contact at an interior
    peak or zero margin at the deck edge. The limit is the smaller of
    the down-flooding limit (equilibrium reaches the deck edge) and the
    loss-of-equilibrium / tangency limit (heeling arm overtakes the GZ peak);
    evaluated at the curve knots and the interpolated deck edge.

    Args:
        gz_curve: righting-arm curve as (heel_deg, gz_m) pairs: finite reals,
            heels strictly increasing, first heel <= 0 and last heel > 0,
            upright GZ <= 0. Negative heels (the side away from the towline)
            are ignored.
        tow_point_lever_m: heeling lever, m (finite, > 0).
        displacement_t: displacement, tonnes.
        deck_edge_angle_deg: heel at which the deck edge immerses / down-flooding.

    Returns:
        Critical towline force, tonnes-force (0.0 if no stable equilibrium
        exists under any load up to the deck edge).
    """
    return _critical_force(*_girting_inputs(
        gz_curve, tow_point_lever_m, displacement_t, deck_edge_angle_deg
    ))


def assess_girting(
    gz_curve: list[tuple[float, float]],
    towline_force_t: float,
    tow_point_lever_m: float,
    displacement_t: float,
    deck_edge_angle_deg: float,
) -> GirtingResult:
    """Assess girting risk for a tug under a transverse towline load.

    Find the first rising crossing of GZ and the heeling arm up to the deck
    edge. At zero load, a flat zero-GZ interval ends in equilibrium only if
    GZ rises immediately afterwards. Without a rising crossing, heel and
    margin are None and the screen fails.

    Args:
        gz_curve: righting-arm curve (heel_deg, gz_m), same domain as in
            :func:`critical_towline_force`; only towline-side (positive) heels
            are searched, so the margin is to the deck edge on that side.
        towline_force_t: transverse towline load, tonnes-force (finite, >= 0).
        tow_point_lever_m: heeling lever, m (finite, > 0).
        displacement_t: displacement, tonnes (finite, > 0).
        deck_edge_angle_deg: deck-edge immersion angle, degrees (finite, > 0).

    Returns:
        GirtingResult with equilibrium heel, margin, critical load, and pass/fail.
    """
    towline_force_t = _checked(non_negative, "towline_force_t", towline_force_t)
    curve, tow_point_lever_m, displacement_t, deck_edge_angle_deg = _girting_inputs(
        gz_curve, tow_point_lever_m, displacement_t, deck_edge_angle_deg
    )
    arm = towline_force_t / displacement_t * tow_point_lever_m
    equilibrium = _equilibrium_heel(curve, arm)
    crit = _critical_force(curve, tow_point_lever_m, displacement_t, deck_edge_angle_deg)

    if equilibrium is None:
        return GirtingResult(
            towline_force_t=towline_force_t,
            tow_point_lever_m=tow_point_lever_m,
            equilibrium_heel_deg=None,
            deck_edge_angle_deg=deck_edge_angle_deg,
            margin_deg=None,
            critical_towline_t=crit,
            girting_safe=False,
        )

    margin = deck_edge_angle_deg - equilibrium
    return GirtingResult(
        towline_force_t=towline_force_t,
        tow_point_lever_m=tow_point_lever_m,
        equilibrium_heel_deg=equilibrium,
        deck_edge_angle_deg=deck_edge_angle_deg,
        margin_deg=margin,
        critical_towline_t=crit,
        # At the limit the curve may only touch the arm or reach the deck edge.
        girting_safe=margin > 0 and towline_force_t < crit,
    )


def angle_of_vanishing_stability(gz_curve: list[tuple[float, float]]) -> float:
    """Angle at which GZ returns to zero (range of positive stability), degrees.

    Returns the largest heel in the curve if GZ stays positive throughout.
    Positive stability ends at the first point after the first heel where GZ
    is at or below zero; if GZ is not positive just before it, the range ends
    at the previous heel. Every heel and GZ must be finite and the heels
    strictly increasing: a NaN or a skipped crossing would otherwise extend the
    range to the last heel.
    """
    for i, (heel, gz) in enumerate(gz_curve):
        if not (math.isfinite(heel) and math.isfinite(gz)):
            raise ValueError(f"gz_curve[{i}] must be finite (heel, GZ), got {(heel, gz)}")
        if i and heel <= gz_curve[i - 1][0]:
            raise ValueError("gz_curve heels must be strictly increasing")
    for i in range(1, len(gz_curve)):
        h0, gz0 = gz_curve[i - 1]
        h1, gz1 = gz_curve[i]
        if gz1 <= 0:
            if gz0 <= 0:
                return h0
            t = gz0 / (gz0 - gz1)
            return h0 + t * (h1 - h0)
    return gz_curve[-1][0]


def is_self_righting(
    gz_curve: list[tuple[float, float]],
    threshold_deg: float = 90.0,
) -> bool:
    """Self-righting if positive stability extends to at least `threshold_deg`.

    ``threshold_deg`` must be in (0, 180] degrees; a negative threshold would
    pass any curve.
    """
    if not 0 < threshold_deg <= 180:
        raise ValueError(f"threshold_deg must be in (0, 180] degrees, got {threshold_deg}")
    return within_limit(threshold_deg, angle_of_vanishing_stability(gz_curve))


__all__ = [
    "GirtingResult",
    "heeling_arm_curve",
    "critical_towline_force",
    "assess_girting",
    "angle_of_vanishing_stability",
    "is_self_righting",
    "compute_gz_curve",
    "compute_area_under_gz",
]
