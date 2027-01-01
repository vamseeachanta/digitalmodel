# ABOUTME: Damage stability and IMO intact stability criteria checks
# ABOUTME: Lost buoyancy method, GZ curve analysis, IS Code 2008
"""
Damage stability calculations and IMO intact stability criteria.

Covers:
- IMO IS Code 2008 (MSC.267(85)) intact stability checks
- Lost buoyancy method for flooding
- GZ curve area integration and interpolation

References:
- IMO Resolution MSC.267(85) — International Code on Intact Stability
- USNA EN400 Chapter 4 — Ship Stability
"""

import math
from bisect import bisect_left
from collections.abc import Sequence
from numbers import Real
from typing import NamedTuple

from digitalmodel.naval_architecture._checks import finite, non_negative, positive
from digitalmodel.naval_architecture.reference_constants import (
    IMO_AREA_30_MIN,
    IMO_AREA_30_40_MIN,
    IMO_AREA_40_MIN,
    IMO_GM_MIN,
    IMO_GZ_30_MIN,
    IMO_MAX_GZ_ANGLE_MIN,
    RHO_SEAWATER_T_M3,
)
from digitalmodel.common.limits import within_limit


def _check_gz_curve(angles_deg: Sequence[float], gz_values: Sequence[float]) -> None:
    """Refuse a GZ curve with a non-finite point or heel angles out of order.

    Heel angles and GZ levers are signed, so negative values are accepted; the
    angles must be finite and strictly increasing (#5364).
    """
    if len(angles_deg) != len(gz_values) or len(angles_deg) == 0:
        raise ValueError("angles_deg and gz_values need equal, nonzero lengths")
    for i, (angle, gz) in enumerate(zip(angles_deg, gz_values)):
        if isinstance(angle, bool) or not isinstance(angle, Real) or not math.isfinite(angle):
            raise ValueError(f"angles_deg[{i}] must be finite, got {angle}")
        if isinstance(gz, bool) or not isinstance(gz, Real) or not math.isfinite(gz):
            raise ValueError(f"gz_values[{i}] must be finite, got {gz}")
    for i in range(1, len(angles_deg)):
        if angles_deg[i] <= angles_deg[i - 1]:
            raise ValueError(
                f"angles_deg must be strictly increasing: angles_deg[{i}] = "
                f"{angles_deg[i]} follows {angles_deg[i - 1]}"
            )


def interpolate_gz(
    angles_deg: Sequence[float],
    gz_values: Sequence[float],
    target_deg: float,
) -> float:
    """Linearly interpolate GZ at a target angle from tabulated data.

    Raises ValueError for an angle outside the table; GZ is not extrapolated.
    """
    _check_gz_curve(angles_deg, gz_values)
    if not angles_deg[0] <= target_deg <= angles_deg[-1]:
        raise ValueError(
            f"target_deg={target_deg} is outside the GZ curve "
            f"({angles_deg[0]} to {angles_deg[-1]} deg)"
        )

    right = bisect_left(angles_deg, target_deg)
    if angles_deg[right] == target_deg:
        return gz_values[right]
    left = right - 1
    frac = (target_deg - angles_deg[left]) / (angles_deg[right] - angles_deg[left])
    return gz_values[left] + frac * (gz_values[right] - gz_values[left])


def gz_area_under_curve(
    angles_deg: list[float],
    gz_values: list[float],
    limit_deg: float,
) -> float:
    """Integrate GZ curve from 0 to limit_deg using trapezoidal rule.

    Returns area in m·rad (angles converted to radians for integration).
    """
    _check_gz_curve(angles_deg, gz_values)
    finite(limit_deg=limit_deg)
    if isinstance(limit_deg, bool) or not angles_deg[0] <= 0 <= limit_deg <= angles_deg[-1]:
        raise ValueError("GZ curve must cover 0 through limit_deg")
    area = 0.0
    for i in range(len(angles_deg) - 1):
        a0 = angles_deg[i]
        a1 = angles_deg[i + 1]

        if a1 <= 0:
            continue
        if a0 >= limit_deg:
            break

        if a1 > limit_deg:
            gz1 = interpolate_gz(angles_deg, gz_values, limit_deg)
            a1 = limit_deg
        else:
            gz1 = gz_values[i + 1]

        gz0 = gz_values[i]
        if a0 < 0:
            gz0 = interpolate_gz(angles_deg, gz_values, 0)
            a0 = 0
        da_rad = math.radians(a1 - a0)
        area += 0.5 * (gz0 + gz1) * da_rad

    return area


def angle_of_max_gz(
    angles_deg: list[float],
    gz_values: list[float],
) -> float:
    """Return the angle (degrees) at which GZ is maximum."""
    _check_gz_curve(angles_deg, gz_values)
    max_idx = gz_values.index(max(gz_values))
    return angles_deg[max_idx]


class ImoCurveProperties(NamedTuple):
    """IS Code Part A §2.2 measurements. None denotes insufficient coverage."""

    limit_deg: float
    area_30: float | None
    area_limit: float | None
    area_30_limit: float | None
    gz_angle_deg: float
    gz_m: float | None
    angle_max_deg: float


def imo_curve_properties(
    angles_deg: Sequence[float],
    gz_values: Sequence[float],
    required_gz_m: float,
    downflooding_angle_deg: float | None,
) -> ImoCurveProperties:
    """Measure a piecewise-linear GZ curve for both intact screens.

    Cap the §2.2.1 areas at 40° or earlier downflooding. For §§2.2.2-3
    consider the full available curve up to downflooding, including the
    interpolated endpoint. Never extrapolate a truncated table.
    """
    if len(angles_deg) != len(gz_values) or len(angles_deg) < 2:
        raise ValueError("angles_deg and gz_values need equal lengths of at least 2")
    _check_gz_curve(angles_deg, gz_values)
    if angles_deg[0] != 0:
        raise ValueError("angles_deg must start at 0 and increase")
    positive(required_gz_m=required_gz_m)

    angles, arms = list(angles_deg), list(gz_values)
    limit = 40.0
    if downflooding_angle_deg is not None:
        if (isinstance(downflooding_angle_deg, bool) or not isinstance(downflooding_angle_deg, Real)
                or not 0 < downflooding_angle_deg <= 180):
            raise ValueError("downflooding_angle_deg must be in (0, 180]")
        limit = min(limit, downflooding_angle_deg)
        if downflooding_angle_deg < angles[-1]:
            end = bisect_left(angles, downflooding_angle_deg)
            last_arm = interpolate_gz(angles, arms, downflooding_angle_deg)
            angles = angles[:end] + [downflooding_angle_deg]
            arms = arms[:end] + [last_arm]

    area_30 = area_limit = area_30_limit = None
    gz_angle, gz_arm = 30.0, None
    if angles[-1] >= 30.0:
        area_30 = gz_area_under_curve(angles, arms, 30.0)
        gz_arm = interpolate_gz(angles, arms, 30.0)
        # Retain the familiar 30° result if it qualifies. Otherwise report
        # the largest available lever from 30° onwards (§2.2.2).
        if gz_arm < required_gz_m:
            for heel, arm in zip(angles, arms):
                if heel > 30.0 and arm > gz_arm:
                    gz_angle, gz_arm = heel, arm
    if angles[-1] >= limit:
        area_limit = gz_area_under_curve(angles, arms, limit)
        area_30_limit = area_limit - area_30 if area_30 is not None else 0.0

    return ImoCurveProperties(
        limit_deg=limit,
        area_30=area_30,
        area_limit=area_limit,
        area_30_limit=area_30_limit,
        gz_angle_deg=gz_angle,
        gz_m=gz_arm,
        angle_max_deg=angle_of_max_gz(angles, arms),
    )


def _minimum(
    name: str,
    value: float | None,
    required: float,
    unit: str,
    digits: int | None = None,
) -> dict:
    """Compare before rounding and keep unavailable measurements distinct."""
    passed = value is not None and bool(within_limit(required, value))
    status = "pass" if passed else "fail"
    if value is not None and digits is not None:
        value = round(value, digits)
    return {
        "name": name,
        "value": value,
        "required": required,
        "unit": unit,
        "pass": passed,
        "status": "not_evaluated" if value is None else status,
    }


DOWNFLOODING_MISSING = (
    "Missing input: downflooding_angle_deg, or downflooding_not_limiting with the "
    "reason. IS Code 2008 Part A 2.2.1 ends the GZ areas at the downflooding "
    "angle when it is below 40 degrees"
)


def check_imo_intact_stability(
    angles_deg: list[float],
    gz_values: list[float],
    gm_m: float,
    *,
    downflooding_angle_deg: float | None = None,
    downflooding_not_limiting: str | None = None,
) -> dict:
    """Screen the six IMO IS Code 2008 Part A §2.2 criteria.

    Supply corrected GZ and GM in metres. §2.2.1 ends the areas at the
    downflooding angle when that is below 40°, so give
    ``downflooding_angle_deg``, or the reason no opening limits the curve in
    ``downflooding_not_limiting``. Without either, a GZ criterion that the
    curve meets is "not_evaluated" (#2597); one that it fails stays "fail".

    Returns dict with ``overall_pass``, ``status`` ("pass", "fail" or
    "not_evaluated"), ``reason`` (None unless the downflooding input is
    missing) and per-criterion results. A criterion whose angle lies beyond
    the end of the curve has ``value`` None, ``pass`` False and ``status``
    "not_evaluated".

    Raises ValueError for a blank reason, for a reason given with an angle, or
    unless the curve is finite, starts at 0 degrees and has
    increasing angles, one GZ value for each.
    """
    if isinstance(gm_m, bool) or not isinstance(gm_m, Real):
        raise ValueError("gm_m must be a measurement")
    finite(gm_m=gm_m)
    if downflooding_not_limiting is not None:
        if not isinstance(downflooding_not_limiting, str) or not downflooding_not_limiting.strip():
            raise ValueError("downflooding_not_limiting must state the reason")
        if downflooding_angle_deg is not None:
            raise ValueError(
                "give downflooding_angle_deg or downflooding_not_limiting, not both"
            )

    curve = imo_curve_properties(
        angles_deg, gz_values, IMO_GZ_30_MIN, downflooding_angle_deg
    )
    end = f"{curve.limit_deg:g}°"
    if curve.limit_deg < 40.0:
        end += " (downflooding)"
    interval = (
        f"Area 30° to {end}"
        if curve.limit_deg > 30
        else "Area above 30° before downflooding"
    )
    criteria = [
        _minimum("Area under GZ to 30°", curve.area_30, IMO_AREA_30_MIN, "m·rad", 4),
        _minimum(
            f"Area under GZ to {end}", curve.area_limit, IMO_AREA_40_MIN, "m·rad", 4
        ),
        _minimum(interval, curve.area_30_limit, IMO_AREA_30_40_MIN, "m·rad", 4),
        _minimum(f"GZ at {curve.gz_angle_deg:g}°", curve.gz_m, IMO_GZ_30_MIN, "m", 3),
        _minimum("Angle of max GZ", curve.angle_max_deg, IMO_MAX_GZ_ANGLE_MIN, "deg"),
        _minimum("Initial GM", gm_m, IMO_GM_MIN, "m"),
    ]

    reason = None
    if downflooding_angle_deg is None and downflooding_not_limiting is None:
        reason = DOWNFLOODING_MISSING
        # Every row except GM is read from the curve up to downflooding.
        for row in criteria[:-1]:
            if row["pass"]:
                row.update({"pass": False, "status": "not_evaluated"})

    statuses = {c["status"] for c in criteria}
    status = next(
        (s for s in ("fail", "not_evaluated") if s in statuses), "pass"
    )
    return {
        "overall_pass": status == "pass",
        "status": status,
        "reason": reason,
        "criteria": criteria,
    }


def lost_buoyancy_sinkage(
    compartment_volume_m3: float,
    permeability: float,
    waterplane_area_m2: float,
) -> float:
    """Parallel sinkage from flooding using lost buoyancy method.

    sinkage = mu * v / Awp

    Args:
        compartment_volume_m3: volume of flooded compartment
        permeability: fraction of volume flooded (0.0-1.0)
        waterplane_area_m2: intact waterplane area
    """
    if not 0.0 <= permeability <= 1.0:
        raise ValueError(
            f"permeability must be 0.0-1.0, got {permeability}"
        )
    non_negative(compartment_volume_m3=compartment_volume_m3)
    positive(waterplane_area_m2=waterplane_area_m2)
    return permeability * compartment_volume_m3 / waterplane_area_m2


def flooded_gm(
    intact_gm_m: float,
    lost_waterplane_inertia_m4: float,
    displacement_tonnes: float,
    water_density_t_m3: float = RHO_SEAWATER_T_M3,
) -> float:
    """GM after flooding — accounts for lost waterplane inertia.

    GM_damaged = GM_intact - I_lost / V, with V = displacement / density,
    because BM = I / V. The rise of KB from sinkage is not included.
    """
    finite(intact_gm_m=intact_gm_m)
    non_negative(lost_waterplane_inertia_m4=lost_waterplane_inertia_m4)
    positive(
        displacement_tonnes=displacement_tonnes, water_density_t_m3=water_density_t_m3
    )
    volume_m3 = displacement_tonnes / water_density_t_m3
    return intact_gm_m - lost_waterplane_inertia_m4 / volume_m3
