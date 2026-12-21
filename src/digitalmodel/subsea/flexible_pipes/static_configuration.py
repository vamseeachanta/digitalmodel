# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Static shape screen for a free-hanging flexible riser (issue 3948, first slice).

The riser is treated as an inextensible planar cable with uniform submerged
weight and a horizontal touchdown tangent. Bending stiffness is neglected, so
the reported minimum bend radius is the cable-curve radius at touchdown,
``H / w``. Within the bending boundary-layer length ``sqrt(EI / T)`` of the
hang-off and the touchdown, the real pipe curvature differs from the cable
curve; both lengths are reported beside the radius for that reason.

The geometry reuses ``riser_configuration_screen.static.scr_offsets``; its
inputs are geometry and submerged weight only, so it is not restricted to steel
pipe. Lazy-wave and lazy-S forms, worked configurations, dynamic curvature at the
hang-off, bend-stiffener sizing, armour stresses and fatigue are not established
by this slice.

Every input is a mapping with ``value``, ``unit``, ``status`` (``cited`` or
``assumed``) and ``source``. No engineering default is supplied.
"""

import math

from digitalmodel.riser_configuration_screen.static import scr_offsets
from digitalmodel.common.limits import within_limit

INPUT_UNITS = {
    "water_depth_m": "m",
    "submerged_weight_n_m": "N/m",
    "hangoff_angle_deg": "deg",
    "grounded_length_m": "m",
    "bending_stiffness_n_m2": "N.m2",
    "operating_mbr_m": "m",
    "allowable_top_tension_n": "N",
}
STATUSES = ("cited", "assumed")
LIMITATIONS = (
    "Inextensible cable with uniform submerged weight; bending stiffness neglected.",
    "Curvature inside the bending boundary layers sqrt(EI/T) at hang-off and touchdown is not established.",
    "Dynamic curvature at the hang-off, bend-stiffener sizing, armour stresses and fatigue are not established.",
    "Seabed friction, soil interaction, current and vessel offsets are not modelled.",
)


def _quantity(inputs: dict, name: str) -> dict:
    """Validate one sourced input and return it with a float value."""
    if name not in inputs:
        raise ValueError(f"{name} is required; no default is supplied")
    entry = inputs[name]
    if not isinstance(entry, dict):
        raise ValueError(f"{name} must carry value, unit, status and source")
    if entry.get("unit") != INPUT_UNITS[name]:
        raise ValueError(f"{name} unit must be {INPUT_UNITS[name]!r}")
    if entry.get("status") not in STATUSES:
        raise ValueError(f"{name} status must be one of {STATUSES}")
    source = entry.get("source")
    if not isinstance(source, str) or not source.strip():
        raise ValueError(f"{name} source must be a non-empty string")
    raw = entry.get("value", math.nan)
    try:
        value = math.nan if isinstance(raw, bool) else float(raw)
    except (TypeError, ValueError):
        value = math.nan
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} value must be finite and positive")
    return {**entry, "value": value}


def _criterion(name: str, computed: float, limit: dict, sense: str) -> dict:
    """Bind a computed value to a supplied limit and its basis."""
    margin = computed - limit["value"] if sense == ">=" else limit["value"] - computed
    met = (within_limit(limit["value"], computed) if sense == ">="
           else within_limit(computed, limit["value"]))
    return {
        "name": name,
        "computed": computed,
        "sense": sense,
        "limit": limit["value"],
        "unit": limit["unit"],
        "basis": f"{limit['status']}: {limit['source']}",
        "margin": margin,
        "status": "pass" if met else "violation",
    }


def free_hanging_configuration(inputs: dict) -> dict:
    """Compute the static free-hanging shape, forces and screening criteria.

    Args:
        inputs: Sourced quantities keyed as in ``INPUT_UNITS`` (SI units).

    Returns:
        Shape rows ``[arc length from hang-off, horizontal offset, elevation]``
        in metres with the hang-off at elevation 0 and touchdown at minus the
        water depth, endpoint tensions in newtons, the cable-curve minimum
        bend radius and its location, bending boundary-layer lengths,
        criteria and the quantities this screen does not establish.

    Raises:
        ValueError: If an input is missing, unsourced, mis-united or invalid.
    """
    q = {name: _quantity(inputs, name) for name in INPUT_UNITS}
    depth = q["water_depth_m"]["value"]
    weight = q["submerged_weight_n_m"]["value"]
    stiffness = q["bending_stiffness_n_m2"]["value"]
    row = scr_offsets(
        {
            "water_depth_m": depth,
            "submerged_weight_n_m": weight,
            "hangoff_angle_deg": q["hangoff_angle_deg"]["value"],
            "grounded_length_m": q["grounded_length_m"]["value"],
        },
        [0.0],
    )[0]
    shape = [[arc, x, z - depth] for arc, x, z in row["shape"]]
    top = row["top_tension_n"]
    touchdown = row["touchdown_effective_tension_n"]
    radius = row["horizontal_tension_n"] / weight
    return {
        "form": "free-hanging",
        "inputs": q,
        "shape": shape,
        "top_tension_n": top,
        "touchdown_tension_n": touchdown,
        "horizontal_tension_n": row["horizontal_tension_n"],
        "top_angle_deg": row["top_angle_deg"],
        "suspended_length_m": row["suspended_length_m"],
        "horizontal_span_m": row["horizontal_span_m"],
        "grounded_length_m": row["grounded_length_m"],
        "minimum_bend_radius_m": radius,
        "minimum_bend_radius_location": {
            "description": "touchdown (cable curve)",
            "arc_length_from_hangoff_m": shape[-1][0],
            "horizontal_offset_m": shape[-1][1],
            "elevation_m": shape[-1][2],
        },
        "bending_boundary_layer_m": {
            "hangoff": math.sqrt(stiffness / top),
            "touchdown": math.sqrt(stiffness / touchdown),
        },
        "criteria": [
            _criterion("minimum_bend_radius", radius, q["operating_mbr_m"], ">="),
            _criterion("top_tension", top, q["allowable_top_tension_n"], "<="),
        ],
        "not_established": [
            {
                "name": "sag_bend_seabed_clearance",
                "reason": "free-hanging form: the sag bend is the touchdown on the seabed",
            },
            {"name": "hog_clearance", "reason": "free-hanging form has no hog bend"},
            {
                "name": "touchdown_layer_curvature",
                "reason": "bending stiffness is neglected; a beam solution is required",
            },
        ],
        "limitations": list(LIMITATIONS),
    }
