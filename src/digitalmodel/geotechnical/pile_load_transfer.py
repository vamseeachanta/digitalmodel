# ABOUTME: Pile axial load-transfer curves, t-z (shaft) and Q-z (tip) (#7316).
# ABOUTME: Builds the curves for one solver-neutral case spec from pile_axial_cases.
"""Axial load-transfer curves for driven piles.

The clay t-z and the Q-z ordinates are those of API RP 2GEO (2011) Sec. 8.4;
the same numbers are in API RP 2A-WSD 21st edition, Sec. 6.7.2 and Figure
6.7.2-1 (t-z) and Sec. 6.7.3 and Figure 6.7.3-1 (Q-z). The sand t-z curve is
NOT the RP 2GEO one: it is the older linear RP 2A-WSD 21st edition curve
(``SAND_TZ_SOURCE``). RP 2GEO (2011) replaced it with a nonlinear sand curve,
which is not built here. Only values are held here, no text.

- Clay t-z: t/tmax 0.30, 0.50, 0.75, 0.90 and 1.00 at z/D 0.0016, 0.0031,
  0.0057, 0.0080 and 0.0100; after the peak, t falls to the residual
  t_res/tmax at z/D 0.0200 and stays there. The standard gives the residual
  as a range, 0.70 to 0.90; the caller chooses, there is no default.
- Sand t-z (API RP 2A-WSD 21st ed. Sec. 6.7.2, not RP 2GEO): t rises
  linearly to tmax at z = 0.1 in (2.54 mm), whatever the diameter, and stays
  at tmax.
- Q-z: Q/Qp 0.25, 0.50, 0.75, 0.90 and 1.00 at z/D 0.002, 0.013, 0.042, 0.073
  and 0.100; Q stays at Qp beyond.

tmax is the unit shaft friction and Qp the end bearing q Ap of the static
capacity (Sec. 8.1), so the curves of a case end at the capacity that
:func:`digitalmodel.geotechnical.pile_axial_cases.evaluate_case` gives.
The terminal clay springs contribute residual shaft resistance instead.

Unplugged open-ended pile (#7350 after-merge read): the static tip value of
Sec. 8.1.2 is the annulus bearing plus the internal shaft friction. The
internal friction is friction on the inner wall, so it mobilises on the t-z
curve of each slice, over the inner perimeter pi Di, with the same unit
friction as the outer wall (Sec. 8.1.3 and 8.1.4) and the same curve (D the
outer diameter). Only the annulus bearing is Qp on the Q-z curve. Each slice
carries ``perimeter_m``, pi (D + Di) for an unplugged pile and pi D otherwise,
and the springs still add up to the capacity. A ``tip_condition`` of
"open_lower_bound" is refused: its tip value is a lower bound of the
capacity, not an end bearing, so it has no Q-z curve.

Su = 0 in a clay slice (accepted by ``evaluate_case``) gives a zero t-z
curve, and Su = 0 at the tip a zero Q-z curve.

Not covered here (see #7316), and refused by :func:`case_load_transfer`:
CPT cases (``soil.type: cpt``, Unified CPT-based method; no load-transfer
curves are built for it here) and tension cases (``static_axial_tension``:
no end bearing, so no Q-z curve; the shaft t-z in tension is not built here).
Cyclic degradation is not covered either. The springs are integrated along
the pile by :mod:`digitalmodel.geotechnical.pile_load_displacement`.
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

SOURCE = ("API RP 2GEO (2011) Sec. 8.4; values also in API RP 2A-WSD 21st ed. "
          "Sec. 6.7.2, Figure 6.7.2-1 and Sec. 6.7.3, Figure 6.7.3-1; "
          "sand t-z from RP 2A-WSD 21st ed. only, not RP 2GEO")
# The linear sand curve is the older RP 2A-WSD one; RP 2GEO (2011) Sec. 8.4
# gives a nonlinear sand t-z curve instead, which is not implemented here.
SAND_TZ_SOURCE = ("API RP 2A-WSD 21st ed. Sec. 6.7.2, Figure 6.7.2-1 (linear to "
                  "tmax at z = 0.1 in); not the nonlinear API RP 2GEO (2011) sand curve")

# (z/D, t/tmax) up to the peak; API RP 2GEO (2011) Sec. 8.4.
TZ_CLAY_ORDINATES = ((0.0, 0.0), (0.0016, 0.30), (0.0031, 0.50),
                     (0.0057, 0.75), (0.0080, 0.90), (0.0100, 1.00))
# z/D at which the clay residual t_res is reached and held.
TZ_CLAY_RESIDUAL_Z_OVER_D = 0.0200
# Range of t_res/tmax that the standard gives.
TZ_CLAY_RESIDUAL_RANGE = (0.70, 0.90)
# Displacement at tmax in sand: 0.1 in (SAND_TZ_SOURCE).
SAND_TZ_PEAK_DISPLACEMENT_M = 0.00254
# (z/D, Q/Qp); API RP 2GEO (2011) Sec. 8.4.
QZ_ORDINATES = ((0.0, 0.0), (0.002, 0.25), (0.013, 0.50),
                (0.042, 0.75), (0.073, 0.90), (0.100, 1.00))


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

    Accepted inputs: ``soil_type`` exactly "clay" or "sand" (a str);
    ``diameter_m`` a finite real scalar > 0; ``t_max_kpa`` a finite real
    scalar >= 0 (0 gives a zero curve, as for a clay slice with Su = 0);
    ``residual_ratio`` None or a finite real scalar in [0.70, 0.90], checked
    whenever given, also for sand, where it is not used. Real scalars are
    Python or NumPy ints and floats (checked by
    :mod:`digitalmodel.common.validate`); booleans, None, NaN, infinities,
    text, complex, timedelta and datetime values are refused (TypeError for a
    wrong type, ValueError for a value outside the domain).
    """
    if not isinstance(soil_type, str) or soil_type not in ("clay", "sand"):
        raise ValueError(f"soil_type must be 'clay' or 'sand', got {soil_type!r}")
    diameter = validate.positive("diameter_m", diameter_m)
    t_max = validate.non_negative("t_max_kpa", t_max_kpa)
    low, high = TZ_CLAY_RESIDUAL_RANGE
    ratio = None if residual_ratio is None else validate.in_range(
        "residual_ratio", residual_ratio, low, high)
    if soil_type == "sand":
        return [(0.0, 0.0), (SAND_TZ_PEAK_DISPLACEMENT_M, t_max)]
    if ratio is None:
        raise ValueError("clay needs residual_ratio (t_res/tmax, 0.70 to 0.90); "
                         "API RP 2GEO Sec. 8.4 gives a range, not a value")
    curve = [(z * diameter, t * t_max) for z, t in TZ_CLAY_ORDINATES]
    curve.append((TZ_CLAY_RESIDUAL_Z_OVER_D * diameter, ratio * t_max))
    return curve


def qz_curve(diameter_m: float, q_max: float) -> list[tuple[float, float]]:
    """Tip Q-z curve as (displacement m, tip resistance) points, in the units of q_max.

    Accepted inputs: ``diameter_m`` a finite real scalar > 0 and ``q_max`` a
    finite real scalar >= 0 (0 gives a zero curve, as for Su = 0 at the tip),
    checked by :mod:`digitalmodel.common.validate`; booleans, None, NaN,
    infinities, text, complex, timedelta and datetime values are refused.
    """
    diameter = validate.positive("diameter_m", diameter_m)
    q_max = validate.non_negative("q_max", q_max)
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
    (outer and, for an unplugged pile, inner wall) and the tip resistance add
    up to its static capacity: sum(t_max_kpa * perimeter_m * thickness_m) +
    q_max_kn = total_capacity_kn. For an unplugged pile ``tip`` also gives
    ``inner_diameter_m`` and ``internal_friction_kn``; ``q_max_kn`` is then the
    annulus bearing only (see the module notes). For clay,
    ``residual_ratio`` is required (0.70 to 0.90).

    Accepted inputs: ``case`` a compression spec from
    :func:`pile_axial_cases.expand_cases` with uniform or layered sand or
    clay and a tip basis of
    ``wall_thickness_ratio`` or ``tip_condition`` "closed" or "plugged".
    Refused with ValueError: CPT profiles, tension cases and
    ``tip_condition="open_lower_bound"``. ``residual_ratio`` None or a finite
    real scalar in [0.70, 0.90] (:func:`digitalmodel.common.validate.in_range`);
    booleans, NaN, text, complex and time values are refused whatever the soil.
    ``catalogue_directory`` must be a string or Path naming an existing directory.
    """
    if not isinstance(case, dict):
        raise ValueError("case must be a compression case from expand_cases")
    if case["soil"]["type"] == "cpt":
        raise ValueError("load-transfer curves are not established here for CPT cases "
                         "(Unified CPT-based method)")
    if case["load_case"]["type"] == "static_axial_tension":
        raise ValueError("a tension case has no end bearing, so no Q-z curve, and tension "
                         "t-z curves are not built here; give a compression case")
    if case["geometry"]["tip_condition"] == "open_lower_bound":
        raise ValueError("tip_condition 'open_lower_bound' gives a lower bound of the "
                         "capacity, not an end bearing, so it has no Q-z curve; give "
                         "wall_thickness_ratio, or tip_condition 'closed' or 'plugged'")
    if (not isinstance(catalogue_directory, (str, Path)) or not catalogue_directory
            or not Path(catalogue_directory).is_dir()):
        raise ValueError("catalogue_directory must name an existing directory")
    if residual_ratio is not None:
        residual_ratio = validate.in_range("residual_ratio", residual_ratio,
                                           *TZ_CLAY_RESIDUAL_RANGE)
    static = evaluate_case(case, catalogue_directory)
    diameter = validate.positive("outer_diameter_m", case["geometry"]["outer_diameter_m"])
    inner_ratio = 0.0
    if static["tip_basis"] == "unplugged":
        inner_ratio = 1.0 - 2.0 * case["geometry"]["wall_thickness_m"] / diameter
    perimeter = math.pi * diameter * (1.0 + inner_ratio)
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
            "perimeter_m": perimeter,
            "tz_kpa": tz_curve(layer["type"], diameter, t_max, residual_ratio),
        })
        top += layer["thickness_m"]
    # Unplugged (Sec. 8.1.2): end_bearing_kn = annulus bearing + Qf * Di / D.
    internal = static["skin_friction_kn"] * inner_ratio
    q_max = static["end_bearing_kn"] - internal
    tip = {"q_max_kn": q_max, "tip_basis": static["tip_basis"],
           "qz_kn": qz_curve(diameter, q_max)}
    if inner_ratio:
        tip["inner_diameter_m"] = diameter * inner_ratio
        tip["internal_friction_kn"] = internal
    return {
        "case_id": case["case_id"],
        "slices": slices,
        "tip": tip,
        "method": SOURCE,
    }
