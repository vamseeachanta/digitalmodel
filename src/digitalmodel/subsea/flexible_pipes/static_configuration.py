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
pipe. The supported_shape function treats buoyed and arch spans separately. Dynamic curvature at the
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


def supported_shape(depth, weight, *, horizontal_n=None, lower_m=None,
                    uplift_n_m=None, buoyed_m=None, arch_x_m=None,
                    arch_z_m=None, upper_fraction=None):
    """Integrate from horizontal touchdown to the surface (SI units).

    Supply either a fixed arch location relative to touchdown and the upper
    horizontal fraction of arch tension, or the lower length, horizontal
    tension and net upward weight and length of the buoyed span. Each trial
    solves for a new suspended length. No arch contact radius is implied.
    """
    arch = (arch_x_m, arch_z_m, upper_fraction)
    wave = (horizontal_n, lower_m, uplift_n_m, buoyed_m)
    supported = any(v is not None for v in arch)
    if supported and any(v is not None for v in wave):
        raise ValueError("choose one support form")
    for value in (depth, weight, *(arch if supported else wave)):
        if value is None or not math.isfinite(value) or value <= 0:
            raise ValueError("positive finite dimensions and forces required")
    points = [(0.0, 0.0)]

    def advance(h, start, end, slope):
        # Exact primitives of dx/dV and dz/dV. Sample only for drawing.
        x, z = points[-1]
        for j in range(1, 33):
            v = start + (end-start)*j/32
            dx = h*(math.asinh(v/h)-math.asinh(start/h))/slope
            dz = (math.hypot(h, v)-math.hypot(h, start))/slope
            points.append((x+dx, z+dz))

    extra = {}
    if supported:
        if upper_fraction >= 1 or arch_z_m >= depth:
            raise ValueError("arch must be submerged with a descending upper span")
        # Solve (cosh u - 1)/u = rise/run, with u = x/a.
        lo, hi = 0.0, 1.0
        def rise_ratio(u):
            return 2*math.sinh(u/2)**2/u
        while rise_ratio(hi) < arch_z_m/arch_x_m:
            hi *= 2
        for _ in range(80):
            mid = (lo+hi)/2
            if rise_ratio(mid) < arch_z_m/arch_x_m:
                lo = mid
            else:
                hi = mid
        lower_h = weight*arch_x_m/hi
        incoming = lower_h*math.sinh(hi)
        advance(lower_h, 0, incoming, weight)
        tension = math.hypot(lower_h, incoming)
        h = upper_fraction*tension
        start = -math.sqrt(tension**2-h**2)
        extra.update(reaction_x_n=lower_h-h, reaction_z_n=incoming-start)
        radius = min(lower_h, h) / weight
        location = "touchdown" if lower_h < h else "upper sag"
    else:
        lower_h = h = horizontal_n
        incoming = weight*lower_m
        start = incoming-uplift_n_m*buoyed_m
        if start >= 0:
            raise ValueError("buoyancy does not produce a hog and sag")
        advance(h, 0, incoming, weight)
        advance(h, incoming, 0, -uplift_n_m)
        tension = h
        radius = h / max(weight, uplift_n_m)
        location = "hog" if uplift_n_m > weight else "touchdown and sag"
    hog = points[-1][1]
    if not supported:
        advance(h, 0, start, -uplift_n_m)
    advance(h, start, 0, weight)
    sag = points[-1][1]
    # Opposite vertical excursions can cancel to a few ulps of the span.
    if sag <= 8 * math.ulp(hog) or hog >= depth:
        raise ValueError("sag or hog crosses a boundary")
    top = h + weight*(depth-sag)
    vertical = math.sqrt((top-h)*(top+h))
    advance(h, 0, vertical, weight)
    return dict(top_n=top, top_vertical_n=vertical, touchdown_n=lower_h,
                support_tension_n=tension, radius_m=radius, location=location,
                hog_m=hog, sag_m=sag, upper_m=(vertical-start)/weight,
                points=points, **extra)
