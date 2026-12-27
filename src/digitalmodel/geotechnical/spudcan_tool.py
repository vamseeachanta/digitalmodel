# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""MCP-ready spudcan punch-through screen over plain JSON arguments (#7321).

``spudcan_punch_through`` takes keyword SI numbers, runs the Hu et al.
(2015) equations 4-14 screen of :mod:`digitalmodel.geotechnical.spudcan` for a
sand-over-clay profile and returns a JSON-serialisable result: peak and
interface leg reactions, the punch-through flag for the supplied preload, the
static equilibrium depths and the load-penetration curve.

``worked_example_arguments`` builds the pinned worked example from the cited
catalogue row ``hossain-2019-site-3`` in ``data/spudcan_penetration/``.

The three method assumptions (critical-state friction angle, natural log of
crushing strength, base cone angle) default to the illustrative values stated
in :data:`digitalmodel.geotechnical.spudcan_cases.METHOD`; every result echoes
the values used. The curve is evaluated only down to the supplied investigated
depth: the clay branch is never extrapolated below the soil data.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

from digitalmodel.geotechnical.spudcan import (
    SandOverClay,
    finite,
    penetration_curve,
    punch_through_screen,
)
from digitalmodel.geotechnical.spudcan_cases import METHOD, load_spudcan_cases

TOOL_NAME = "spudcan_punch_through"
WORKED_EXAMPLE_ROW = "hossain-2019-site-3"
CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "spudcan_penetration"

REQUIRED = (
    "diameter_m", "area_m2", "sand_thickness_m", "interface_su_kpa",
    "clay_gradient_kpa_m", "sand_submerged_weight_kn_m3",
    "clay_submerged_weight_kn_m3", "relative_density", "preload_kn",
)
ASSUMPTIONS = ("critical_state_friction_deg", "log_crushing_strength_kpa",
               "base_cone_angle_deg")

LIMITS = (
    "Research screening of one sand layer over clay (Hu et al. 2015); "
    "requires 0.16 <= H/D <= 1.0.",
    "Static force equilibrium only: dynamics, buoyancy, cyclic degradation, "
    "scour and structural interaction are excluded.",
    "Mobilisation from zero to the peak and the peak-to-interface connection "
    "are illustrative straight lines, not the research post-peak solution.",
    "Depths are bearing-plane depths below mudline, not tip depths.",
    "No safety factor is applied; a False flag is not an installation "
    "acceptance criterion.",
)


def _number(name: str, value: object, *, strict: bool = True) -> float:
    finite(name, value, strict=strict)
    return float(value)  # type: ignore[arg-type]


def _grid(sand_thickness_m: float, depths_m: object,
          investigated_depth_m: object) -> tuple[list[float] | None, float | None]:
    investigated = None
    if investigated_depth_m is not None:
        investigated = _number("investigated_depth_m", investigated_depth_m)
        if investigated < sand_thickness_m:
            raise ValueError("investigated_depth_m must reach the sand-clay interface")
    if depths_m is None:
        return None, investigated
    if investigated is None:
        raise ValueError("depths_m requires investigated_depth_m (no extrapolation)")
    if not isinstance(depths_m, (list, tuple)) or not depths_m:
        raise ValueError("depths_m must be a non-empty list of depths")
    grid = []
    for depth in depths_m:
        grid.append(_number("depths_m", depth, strict=False))
        if grid[-1] > investigated:
            raise ValueError("depths_m extends below investigated_depth_m")
    return grid, investigated


def spudcan_punch_through(
    *,
    diameter_m: float,
    area_m2: float,
    sand_thickness_m: float,
    interface_su_kpa: float,
    clay_gradient_kpa_m: float,
    sand_submerged_weight_kn_m3: float,
    clay_submerged_weight_kn_m3: float,
    relative_density: float,
    preload_kn: float,
    critical_state_friction_deg: float = METHOD["assumptions"]["critical_state_friction_deg"],
    log_crushing_strength_kpa: float = METHOD["assumptions"]["log_crushing_strength_kpa"],
    base_cone_angle_deg: float = METHOD["assumptions"]["base_cone_angle_deg"],
    depths_m: list[float] | None = None,
    investigated_depth_m: float | None = None,
) -> dict[str, Any]:
    """Screen a sand-over-clay spudcan case and return a JSON-ready result.

    Inputs are SI: diameter and area of the spudcan, sand thickness, clay
    strength at the sand-clay interface and its gradient below it, submerged
    unit weights, relative density (fraction) and the vertical preload.
    The three method assumptions default to the illustrative values of
    ``spudcan_cases.METHOD``. ``depths_m`` (bearing-plane depths) needs
    ``investigated_depth_m``; without a grid the curve holds the anchor
    points (mudline, peak, interface).

    ``punch_through_flag`` is True when the resistance falls after the peak
    and the preload reaches it. Depths are static equilibrium values; None
    means no finite depth was established within the investigation.

    Raises:
        ValueError: non-numeric or out-of-range inputs, naming the input.
    """
    values = {
        "diameter_m": diameter_m, "area_m2": area_m2,
        "sand_thickness_m": sand_thickness_m, "interface_su_kpa": interface_su_kpa,
        "clay_gradient_kpa_m": clay_gradient_kpa_m,
        "sand_submerged_weight_kn_m3": sand_submerged_weight_kn_m3,
        "clay_submerged_weight_kn_m3": clay_submerged_weight_kn_m3,
        "relative_density": relative_density,
        "critical_state_friction_deg": critical_state_friction_deg,
        "log_crushing_strength_kpa": log_crushing_strength_kpa,
        "base_cone_angle_deg": base_cone_angle_deg,
    }
    profile = SandOverClay(**{name: _number(name, value, strict=name != "clay_gradient_kpa_m")
                              for name, value in values.items()})
    profile.validate()
    preload = _number("preload_kn", preload_kn)
    grid, investigated = _grid(profile.sand_thickness_m, depths_m, investigated_depth_m)
    screen = punch_through_screen(profile, preload)
    anchors = [0.0, profile.sand_thickness_m]
    points = penetration_curve(profile, grid if grid is not None else anchors)
    flag = screen.capacity_drop and screen.preload_reaches_peak
    result = {
        "tool": TOOL_NAME,
        "peak_load_kn": screen.peak_load_kn,
        "peak_depth_m": screen.peak_depth_m,
        "interface_load_kn": screen.interface_load_kn,
        "interface_depth_m": profile.sand_thickness_m,
        "post_peak_drop_kn": max(0.0, screen.peak_load_kn - screen.interface_load_kn),
        "capacity_drop": screen.capacity_drop,
        "preload_kn": preload,
        "preload_utilisation_of_peak": preload / screen.peak_load_kn,
        "preload_reaches_peak": screen.preload_reaches_peak,
        "punch_through_flag": flag,
        "peak_recovery_depth_m": screen.peak_recovery_depth_m,
        "preload_equilibrium_depth_m": screen.preload_equilibrium_depth_m,
        "investigated_depth_m": investigated,
        "curve": [{"depth_m": p.depth_m, "pressure_kpa": p.pressure_kpa,
                   "load_kn": p.load_kn, "branch": p.branch} for p in points],
        "assumptions": {**{name: getattr(profile, name) for name in ASSUMPTIONS},
                        "basis": METHOD["assumptions"]["basis"]},
        "method": {"name": METHOD["name"], "reference": METHOD["reference"],
                   "url": METHOD["url"]},
        "limits": list(LIMITS),
    }
    if investigated is not None:
        for key in ("peak_recovery_depth_m", "preload_equilibrium_depth_m"):
            if result[key] is not None and result[key] > investigated:
                result[key] = None
                result["limits"].append(
                    f"{key} not established within investigated_depth_m = {investigated:g} m.")
    # Every number is finite by construction; json rejects anything else.
    json.dumps(result, allow_nan=False)
    return result


def worked_example_arguments(directory: str | Path = CATALOGUE) -> dict[str, float]:
    """Arguments of the pinned worked example, read from the cited catalogue row."""
    row = next(r for r in load_spudcan_cases(directory) if r["id"] == WORKED_EXAMPLE_ROW)
    soil, spudcan = row["soil"], row["spudcan"]
    arguments = {**spudcan, **{key: soil[key] for key in REQUIRED if key in soil},
                 "preload_kn": row["published"]["preload_kn"]}
    if set(arguments) != set(REQUIRED) or not all(
            isinstance(v, (int, float)) and math.isfinite(v) for v in arguments.values()):
        raise ValueError("catalogue row does not supply every required argument")
    return arguments
