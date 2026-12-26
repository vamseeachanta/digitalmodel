"""Static resistance of a plate anchor in clay, DNV-RP-E302 (December 2002) Sec. 3.2 (#7320).

Rs = eta * Nc * sc * su(z) * A_plate, from Eq. (3.2) with the single-layer
strength profile of Eq. (3.6): su(z) = su,0 + k * z. Units: m, kPa, kN.

- Nc, Sec. 3.2.2: Eq. (3.4), (Nc)shallow = 5.14 * (1 + 0.987 * arctan(z / WF)),
  for z <= 4.5 WF; (Nc)deep = 12 below that.
- sc = 1 + 0.2 * WF / LF, Sec. 3.2.1, with WF the smaller plate dimension.
- eta = 0.75 by default, Sec. 3.2.3; a site value may be given.

Not covered: the cyclic loading factor Ucy (Sec. 3.2.5), so this is the static
resistance, not RC; the layered-clay su,mean of Eqs. (3.5), (3.7) and (3.8); the
design resistance of Sec. 3.3; and the keying distance. Sec. 5.1 refers keying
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
from digitalmodel.common.validate import in_range, non_negative, positive

SOURCE = "DNV-RP-E302 (December 2002)"
NC_STRIP = 5.14
NC_DEEP = 12.0
DEEP_DEPTH_RATIO = 4.5
ETA_DEFAULT = 0.75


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
    su,0 >= 0 and k >= 0 with su,0 + k z > 0; area > 0 (default WF * LF);
    0 < eta <= 1. Each is a real finite scalar; booleans, NaN, None, text,
    complex, time values and arrays are refused.
    """
    width = positive("plate_width_m", plate_width_m)
    length = positive("plate_length_m", plate_length_m)
    depth = positive("plate_depth_m", plate_depth_m)
    su0 = non_negative("su_seabed_kpa", su_seabed_kpa)
    k = non_negative("su_gradient_kpa_per_m", su_gradient_kpa_per_m)
    area = width * length if plate_area_m2 is None else positive("plate_area_m2", plate_area_m2)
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
