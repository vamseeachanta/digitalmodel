# ABOUTME: Pile axial load-transfer curves, t-z (shaft) and Q-z (tip), API RP 2GEO Sec. 8.4 (#7316).
# ABOUTME: Builds the curves for one solver-neutral case spec from pile_axial_cases.
"""Axial load-transfer curves for driven piles, API RP 2GEO (2011) Sec. 8.4.

The shaft springs use a peak displacement of 0.01 D for both soils
(API RP 2GEO, 2011, Sec. 8.4, as illustrated by OPILE t-z curves).

- Clay t-z: t/tmax 0.30, 0.50, 0.75, 0.90 and 1.00 at z/D 0.0016, 0.0031,
  0.0057, 0.0080 and 0.0100; after the peak, t falls to the residual
  t_res/tmax at z/D 0.0200 and stays there. The standard gives the residual
  as a range, 0.70 to 0.90; the caller chooses, there is no default.
- Sand t-z follows the same rising branch as clay and holds full friction
  beyond the peak.
- Q-z: Q/Qp 0.25, 0.50, 0.75, 0.90 and 1.00 at z/D 0.002, 0.013, 0.042, 0.073
  and 0.100; Q stays at Qp beyond.

The peak shaft resistance plus Qp gives the static capacity from
:func:`digitalmodel.geotechnical.pile_axial_cases.evaluate_case`.
The terminal clay springs contribute residual shaft resistance instead.

Not covered here (see #7316): curves from CPT-based methods, cyclic
degradation, tension (the standard's t-z applies to tension and compression;
tension capacity itself is not computed by this package yet). The springs are
integrated along the pile by :mod:`digitalmodel.geotechnical.pile_load_displacement`.
"""

from __future__ import annotations

import bisect
import math
from pathlib import Path
from typing import Any

from digitalmodel.common import validate
from digitalmodel.geotechnical.pile_axial_cases import DEFAULT_CATALOGUE, _layers, evaluate_case
from digitalmodel.geotechnical.piles import (
    _layer_sand_parameters,
    skin_friction_clay,
    skin_friction_sand,
)

SOURCE = "API RP 2GEO (2011) Sec. 8.4, peak shaft displacement 0.01 D"

# (z/D, t/tmax) up to the peak; API RP 2GEO (2011) Sec. 8.4.
TZ_CLAY_ORDINATES = ((0.0, 0.0), (0.0016, 0.30), (0.0031, 0.50),
                     (0.0057, 0.75), (0.0080, 0.90), (0.0100, 1.00))
# z/D at which the clay residual t_res is reached and held.
TZ_CLAY_RESIDUAL_Z_OVER_D = 0.0200
# Range of t_res/tmax that the standard gives.
TZ_CLAY_RESIDUAL_RANGE = (0.70, 0.90)
# (z/D, Q/Qp); API RP 2GEO (2011) Sec. 8.4.
QZ_ORDINATES = ((0.0, 0.0), (0.002, 0.25), (0.013, 0.50),
                (0.042, 0.75), (0.073, 0.90), (0.100, 1.00))


def _positive(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive")
    return float(value)


def tz_curve(
    soil_type: str,
    diameter_m: float,
    t_max_kpa: float,
    residual_ratio: float | None = None,
) -> list[tuple[float, float]]:
    """Shaft t-z curve as (displacement m, unit friction kPa) points.

    Args:
        soil_type: "clay" or "sand".
        diameter_m: Pile outer diameter D (m).
        t_max_kpa: Peak unit shaft friction (kPa), from Sec. 8.1.
        residual_ratio: t_res/tmax for clay, 0.70 to 0.90; not used for sand.

    Beyond the last point the value stays constant (see :func:`mobilised`).
    """
    diameter = _positive("diameter_m", diameter_m)
    t_max = _positive("t_max_kpa", t_max_kpa)
    rising = [(z * diameter, t * t_max) for z, t in TZ_CLAY_ORDINATES]
    if soil_type == "sand":
        return rising
    if soil_type != "clay":
        raise ValueError(f"soil_type must be 'clay' or 'sand', got {soil_type!r}")
    if residual_ratio is None:
        raise ValueError("clay needs residual_ratio (t_res/tmax, 0.70 to 0.90); "
                         "API RP 2GEO Sec. 8.4 gives a range, not a value")
    ratio = _positive("residual_ratio", residual_ratio)
    low, high = TZ_CLAY_RESIDUAL_RANGE
    if not low <= ratio <= high:
        raise ValueError(f"residual_ratio must be 0.70 to 0.90, got {ratio:g}")
    return [*rising, (TZ_CLAY_RESIDUAL_Z_OVER_D * diameter, ratio * t_max)]


def qz_curve(diameter_m: float, q_max: float) -> list[tuple[float, float]]:
    """Tip Q-z curve as (displacement m, tip resistance) points, in the units of q_max."""
    diameter = _positive("diameter_m", diameter_m)
    q_max = _positive("q_max", q_max)
    return [(z * diameter, q * q_max) for z, q in QZ_ORDINATES]


def _checked_curve(curve):
    """Check once before repeated interpolation in a pile trace."""
    try:
        points = [(validate.non_negative("curve displacement", z),
                   validate.non_negative("curve resistance", v)) for z, v in curve]
    except (TypeError, ValueError) as exc:
        raise ValueError("curve must contain finite nonnegative numeric pairs") from exc
    if (len(points) < 2 or points[0] != (0, 0)
            or any(a[0] >= b[0] for a, b in zip(points, points[1:]))):
        raise ValueError("curve needs a zero origin and strictly increasing displacements")
    return points


def mobilised(curve: list[tuple[float, float]], displacement_m: float) -> float:
    """Interpolate nonnegative knots starting at (0, 0) with increasing displacement.

    Resistance is constant beyond the final point.
    """
    if isinstance(displacement_m, bool) or not isinstance(displacement_m, (int, float)) \
            or not math.isfinite(displacement_m) or displacement_m < 0:
        raise ValueError("displacement_m must be finite and not negative")
    return _interpolate(_checked_curve(curve), displacement_m)


def _interpolate(curve, displacement_m):
    zs = [point[0] for point in curve]
    if displacement_m >= zs[-1]:
        return curve[-1][1]
    index = bisect.bisect_right(zs, displacement_m)
    (z0, v0), (z1, v1) = curve[index - 1], curve[index]
    return v0 + (v1 - v0) * (displacement_m - z0) / (z1 - z0)


def case_load_transfer(
    case: dict[str, Any],
    residual_ratio: float | None = None,
    catalogue_directory: str | Path = DEFAULT_CATALOGUE,
) -> dict[str, Any]:
    """t-z curve of every slice and the tip Q-z curve (kN) of one case spec.

    The slices are those of :func:`evaluate_case`, so the peak shaft friction
    and the tip resistance add up to its static capacity. For clay,
    ``residual_ratio`` is required (0.70 to 0.90).
    """
    diameter = case["geometry"]["outer_diameter_m"]
    layers = _layers(case, catalogue_directory)
    slices = []
    top = 0.0
    for layer in layers:
        if layer["type"] == "clay":
            t_max = skin_friction_clay(layer["su_kpa"], layer["sigma_v_kpa"]).unit_friction_kpa
        else:
            t_max = skin_friction_sand(layer["sigma_v_kpa"],
                                       _layer_sand_parameters(layer)).unit_friction_kpa
        slices.append({
            "depth_mid_m": top + layer["thickness_m"] / 2,
            "thickness_m": layer["thickness_m"],
            "t_max_kpa": t_max,
            "tz_kpa": tz_curve(layer["type"], diameter, t_max, residual_ratio),
        })
        top += layer["thickness_m"]
    static = evaluate_case(case, catalogue_directory)
    q_max = static["end_bearing_kn"]
    return {
        "case_id": case["case_id"],
        "slices": slices,
        "tip": {"q_max_kn": q_max, "tip_basis": static["tip_basis"],
                "qz_kn": qz_curve(diameter, q_max)},
        "method": SOURCE,
    }
