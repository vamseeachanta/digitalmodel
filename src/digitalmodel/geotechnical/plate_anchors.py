"""Static resistance of a plate anchor in clay, DNV-RP-E302 (December 2002) Sec. 3.2 (#7320).

Rs = eta * Nc * sc * su(z) * A_plate, from Eq. (3.2) with the single-layer
strength profile of Eq. (3.6): su(z) = su,0 + k * z. Units: m, kPa, kN.

- Nc, Sec. 3.2.2: Eq. (3.4), (Nc)shallow = 5.14 * (1 + 0.987 * arctan(z / WF)),
  for z <= 4.5 WF; (Nc)deep = 12 below that.
- sc = 1 + 0.2 * WF / LF, Sec. 3.2.1, with WF the smaller plate dimension.
- eta = 0.75 by default, Sec. 3.2.3; a site value may be given.

Two-layer clay, Sec. 3.2.4: ``plate_anchor_static_resistance_layered`` uses the
mean strength su,mean of Eqs. (3.7) and (3.8) on the profile of Eq. (3.5). Zone I
(above the plate) and Zone III (below) each hold six slices with weights
a1..a6 = 0.216, 0.210, 0.197, 0.175, 0.141, 0.061 at depths
z_plate -/+ (WF / b)(2i - 1), b = 8 (zones of 1.5 WF) for z_plate > z1 and b = 24
(zones of 0.5 WF) for z_plate < z1; su,mean = (su,I + su,III) / 2. With a linear
profile across both zones the sums return su(z_plate), as Sec. 3.2.4 states for
plates more than 1.5 WF into the stiff layer.

This is the static resistance Rs, not RC: the cyclic loading factor Ucy
(Sec. 3.2.5) and the design resistance of Sec. 3.3 are in ``plate_anchor_cyclic``.
Not covered: the keying distance. Sec. 5.1 refers keying
to Appendix I, whose Sec. I2 Eq. (I-2) gives a tentative keying distance
dz_k = (0.60 +/- 0.20) WF for push-in plate anchors with a keying flap (it may
double without a flap and is less for drag-in anchors), added to the calculated
depth by Eq. (I-1). That is not implemented here: z is taken as the final,
as-keyed plate depth.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, in_range, non_negative, positive

SOURCE = "DNV-RP-E302 (December 2002)"
NC_STRIP = 5.14
NC_DEEP = 12.0
DEEP_DEPTH_RATIO = 4.5
ETA_DEFAULT = 0.75
# Sec. 3.2.4, Eq. (3.8): slice weights a1 (next to the plate) to a6, and the slice
# divisor b for a plate below (8) or above (24) the layer boundary z1.
SLICE_WEIGHTS = (0.216, 0.210, 0.197, 0.175, 0.141, 0.061)
B_PLATE_BELOW_BOUNDARY = 8.0
B_PLATE_ABOVE_BOUNDARY = 24.0
LAYERED_LOCATOR = ("Sec. 3.2.1 Eq. (3.2), Sec. 3.2.2 Eq. (3.4), Sec. 3.2.3, "
                   "Sec. 3.2.4 Eq. (3.5), Eq. (3.7) and Eq. (3.8)")


@dataclass(frozen=True)
class PlateAnchorResult:
    """Characteristic static resistance (no Ucy, no partial factor) and its terms."""

    static_resistance_kn: float
    bearing_capacity_factor: float
    shape_factor: float
    eta: float
    su_at_plate_kpa: float
    plate_area_m2: float
    depth_ratio: float
    zone: str
    locator: str = "Sec. 3.2.1 Eq. (3.2), Sec. 3.2.2 Eq. (3.4), Sec. 3.2.3, Sec. 3.2.4 Eq. (3.6)"
    source: str = SOURCE
    notes: list[str] = field(default_factory=lambda: [
        "static resistance: cyclic loading factor Ucy (Sec. 3.2.5) not applied",
        "no partial safety factor applied (Sec. 3.3)",
        "single clay layer with linear strength; layered su,mean (Eqs. 3.7-3.8) not applied",
        "keying distance not implemented: Appendix I2 Eq. (I-2) gives a tentative "
        "dz_k = (0.60 +/- 0.20) WF for push-in anchors with a keying flap; z is the as-keyed depth",
    ])


def _depth_ratio(depth: float, width: float) -> tuple[float, bool]:
    """z / WF and whether it is within the shallow zone, z <= 4.5 WF (to 1e-9)."""
    ratio = depth / width
    return ratio, within_limit(ratio, DEEP_DEPTH_RATIO)


def plate_anchor_bearing_factor(plate_depth_m: float, plate_width_m: float) -> float:
    """Nc for a plate at depth z > 0 m with width WF > 0 m, Sec. 3.2.2."""
    depth = positive("plate_depth_m", plate_depth_m)
    width = positive("plate_width_m", plate_width_m)
    ratio, shallow = _depth_ratio(depth, width)
    if not shallow:
        return NC_DEEP
    return NC_STRIP * (1.0 + 0.987 * math.atan(min(ratio, DEEP_DEPTH_RATIO)))


def _plate_area(width: float, length: float, supplied: float | None) -> float:
    rectangle = width * length
    if supplied is None:
        return rectangle
    area = positive("plate_area_m2", supplied)
    if not within_limit(area, rectangle):
        raise ValueError("plate_area_m2 must be finite, positive and at most plate_width_m times plate_length_m")
    return area


def plate_anchor_static_resistance(
    *,
    plate_width_m: float,
    plate_length_m: float,
    plate_depth_m: float,
    su_seabed_kpa: float,
    su_gradient_kpa_per_m: float,
    plate_area_m2: float | None = None,
    eta: float = ETA_DEFAULT,
) -> PlateAnchorResult:
    """Static resistance of a plate anchor in one clay layer, Eqs. (3.2) and (3.6).

    Domain: width WF > 0 and length LF > 0 with WF <= LF (to 1e-9); depth z > 0;
    su,0 >= 0 and k >= 0 with su,0 + k z > 0; 0 < area <= WF * LF (default WF * LF);
    0 < eta <= 1. Each is a real finite scalar; booleans, NaN, None, text,
    complex, time values and arrays are refused.
    """
    width = positive("plate_width_m", plate_width_m)
    length = positive("plate_length_m", plate_length_m)
    depth = positive("plate_depth_m", plate_depth_m)
    su0 = non_negative("su_seabed_kpa", su_seabed_kpa)
    k = non_negative("su_gradient_kpa_per_m", su_gradient_kpa_per_m)
    area = _plate_area(width, length, plate_area_m2)
    eta_value = in_range("eta", eta, 0.0, 1.0, low_inclusive=False)
    if not within_limit(width, length):
        raise ValueError(f"plate_width_m {width} must not exceed plate_length_m {length}: "
                         "WF is the smaller plate dimension")
    su = su0 + k * depth
    if su <= 0.0:
        raise ValueError("undrained shear strength at the plate depth must be positive")
    ratio, shallow = _depth_ratio(depth, width)
    nc = plate_anchor_bearing_factor(depth, width)
    sc = 1.0 + 0.2 * min(width / length, 1.0)
    resistance = eta_value * nc * sc * su * area
    if not math.isfinite(resistance):
        raise ValueError("static resistance is not finite for these inputs (float overflow)")
    return PlateAnchorResult(
        static_resistance_kn=resistance, bearing_capacity_factor=nc, shape_factor=sc,
        eta=eta_value, su_at_plate_kpa=su, plate_area_m2=area, depth_ratio=ratio,
        zone="shallow" if shallow else "deep",
    )


@dataclass(frozen=True)
class LayeredSuMean:
    """Mean undrained shear strength su,mean at a plate in two-layer clay, Sec. 3.2.4."""

    su_mean_kpa: float
    su_zone_i_kpa: float
    su_zone_iii_kpa: float
    su_at_plate_kpa: float
    b: float
    zone_extent_m: float
    locator: str = "Sec. 3.2.4 Eq. (3.5), Eq. (3.7) and Eq. (3.8)"
    source: str = SOURCE


def _two_layer_profile(su_seabed_kpa, su_gradient_upper_kpa_per_m, layer_boundary_depth_m,
                       su_step_kpa, su_gradient_lower_kpa_per_m):
    su0 = non_negative("su_seabed_kpa", su_seabed_kpa)
    k1 = non_negative("su_gradient_upper_kpa_per_m", su_gradient_upper_kpa_per_m)
    z1 = positive("layer_boundary_depth_m", layer_boundary_depth_m)
    step = finite("su_step_kpa", su_step_kpa)
    k2 = non_negative("su_gradient_lower_kpa_per_m", su_gradient_lower_kpa_per_m)
    # Both gradients are non-negative. The lower minimum can lie between slices.
    if su0 + k1 * z1 + step < 0.0:
        raise ValueError("su_step_kpa gives negative strength at the layer boundary")
    return su0, k1, z1, step, k2


def _su_eq_3_5(depth, su0, k1, z1, step, k2):
    # Eq. (3.5); a depth on the boundary itself belongs to the lower layer.
    if depth < z1:
        return su0 + k1 * depth
    return su0 + k1 * z1 + step + k2 * (depth - z1)


def two_layer_su(
    depth_m: float, *, su_seabed_kpa: float, su_gradient_upper_kpa_per_m: float,
    layer_boundary_depth_m: float, su_step_kpa: float, su_gradient_lower_kpa_per_m: float,
) -> float:
    """su at depth z >= 0 m of the two-layer profile of Eq. (3.5), kPa.

    su = su,0 + k1 z above z1; su,0 + k1 z1 + dsu + k2 (z - z1) from z1 down.
    Domain: su,0, k1, k2 >= 0; z1 > 0; finite dsu with su,0 + k1 z1 + dsu >= 0.
    """
    depth = non_negative("depth_m", depth_m)
    return _su_eq_3_5(depth, *_two_layer_profile(
        su_seabed_kpa, su_gradient_upper_kpa_per_m, layer_boundary_depth_m,
        su_step_kpa, su_gradient_lower_kpa_per_m))


def layered_su_mean(
    *, plate_depth_m: float, plate_width_m: float, su_seabed_kpa: float,
    su_gradient_upper_kpa_per_m: float, layer_boundary_depth_m: float, su_step_kpa: float,
    su_gradient_lower_kpa_per_m: float,
) -> LayeredSuMean:
    """su,mean = (su,I + su,III) / 2 at a plate in two-layer clay, Eqs. (3.7) and (3.8).

    Domain: z_plate > 0 and WF > 0 m, plus the profile domain of ``two_layer_su``.
    Raises ValueError, naming the gap as not established, for a plate on the layer
    boundary (to 1e-9 m; Sec. 3.2.4 gives b only for z_plate above or below z1) or for
    a Zone I that reaches above the seabed.
    """
    depth = positive("plate_depth_m", plate_depth_m)
    width = positive("plate_width_m", plate_width_m)
    profile = _two_layer_profile(su_seabed_kpa, su_gradient_upper_kpa_per_m,
                                 layer_boundary_depth_m, su_step_kpa,
                                 su_gradient_lower_kpa_per_m)
    z1 = profile[2]
    if abs(depth - z1) <= 1e-9:
        raise ValueError("plate on the layer boundary: b of Eq. (3.8) is not established "
                         "(Sec. 3.2.4 gives b = 8 for z_plate > z1 and b = 24 for z_plate < z1)")
    b = B_PLATE_BELOW_BOUNDARY if depth > z1 else B_PLATE_ABOVE_BOUNDARY
    extent = 2.0 * len(SLICE_WEIGHTS) * width / b
    if depth - extent < -1e-9:
        raise ValueError(f"Zone I reaches {extent - depth:.3f} m above the seabed: su,mean "
                         "is not established for a plate this shallow in layered clay")

    def slice_strength(z):
        # Allow rounding in the offset and its addition or subtraction at plate depth.
        if abs(z - z1) <= 4 * math.ulp(depth):
            z = z1
        return _su_eq_3_5(z, *profile)

    zone_i = zone_iii = 0.0
    for i, weight in enumerate(SLICE_WEIGHTS, start=1):
        offset = width / b * (2 * i - 1)
        above = slice_strength(max(depth - offset, 0.0))
        below = slice_strength(depth + offset)
        zone_i += weight * above
        zone_iii += weight * below
    mean = 0.5 * (zone_i + zone_iii)
    if not (math.isfinite(mean) and mean > 0.0):
        raise ValueError("su,mean must be finite and positive for these inputs")
    return LayeredSuMean(
        su_mean_kpa=mean, su_zone_i_kpa=zone_i, su_zone_iii_kpa=zone_iii,
        su_at_plate_kpa=_su_eq_3_5(depth, *profile), b=b, zone_extent_m=extent,
    )


def plate_anchor_static_resistance_layered(
    *,
    plate_width_m: float,
    plate_length_m: float,
    plate_depth_m: float,
    su_seabed_kpa: float,
    su_gradient_upper_kpa_per_m: float,
    layer_boundary_depth_m: float,
    su_step_kpa: float,
    su_gradient_lower_kpa_per_m: float,
    plate_area_m2: float | None = None,
    eta: float = ETA_DEFAULT,
) -> PlateAnchorResult:
    """Static resistance in two-layer clay, Eq. (3.2) with su,mean of Eqs. (3.7)-(3.8).

    Domain as ``plate_anchor_static_resistance`` for the plate and ``layered_su_mean``
    for the profile. ``su_at_plate_kpa`` of the result holds su,mean.
    """
    width = positive("plate_width_m", plate_width_m)
    length = positive("plate_length_m", plate_length_m)
    area = _plate_area(width, length, plate_area_m2)
    eta_value = in_range("eta", eta, 0.0, 1.0, low_inclusive=False)
    if not within_limit(width, length):
        raise ValueError(f"plate_width_m {width} must not exceed plate_length_m {length}: "
                         "WF is the smaller plate dimension")
    su = layered_su_mean(
        plate_depth_m=plate_depth_m, plate_width_m=width, su_seabed_kpa=su_seabed_kpa,
        su_gradient_upper_kpa_per_m=su_gradient_upper_kpa_per_m,
        layer_boundary_depth_m=layer_boundary_depth_m, su_step_kpa=su_step_kpa,
        su_gradient_lower_kpa_per_m=su_gradient_lower_kpa_per_m,
    )
    depth = float(plate_depth_m)
    ratio, shallow = _depth_ratio(depth, width)
    nc = plate_anchor_bearing_factor(depth, width)
    sc = 1.0 + 0.2 * min(width / length, 1.0)
    resistance = eta_value * nc * sc * su.su_mean_kpa * area
    if not math.isfinite(resistance):
        raise ValueError("static resistance is not finite for these inputs (float overflow)")
    return PlateAnchorResult(
        static_resistance_kn=resistance, bearing_capacity_factor=nc, shape_factor=sc,
        eta=eta_value, su_at_plate_kpa=su.su_mean_kpa, plate_area_m2=area, depth_ratio=ratio,
        zone="shallow" if shallow else "deep", locator=LAYERED_LOCATOR,
        notes=[
            "static resistance: cyclic loading factor Ucy (Sec. 3.2.5) not applied",
            "no partial safety factor applied (Sec. 3.3)",
            f"two-layer clay: su_at_plate_kpa is su,mean = {su.su_mean_kpa:.3f} kPa "
            f"(su,I {su.su_zone_i_kpa:.3f}, su,III {su.su_zone_iii_kpa:.3f}, b = {su.b:g}); "
            f"su(z_plate) = {su.su_at_plate_kpa:.3f} kPa",
            "keying distance not implemented: z is the as-keyed depth",
        ],
    )
