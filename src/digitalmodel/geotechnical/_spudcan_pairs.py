"""Assumed extension of Hu et al. (2015), Eqs 4–14, to successive sand/clay pairs.

Only local two-layer reactions use the research equations. See the worked
example in docs/domains/geotechnical/jackup-screening.md for the limitations.
"""

from dataclasses import asdict, replace
from itertools import pairwise
from typing import Any

from digitalmodel.geotechnical.spudcan import (
    PenetrationPoint,
    SandOverClay,
    finite,
    hu_clay_resistance_kpa,
    penetration_curve,
)

PAIR_METHOD = "hu_2015_assumed_successive_pairs"
PAIR_REFERENCE = "Hu et al. (2015), Eqs 4–14 per pair, assumed multi-layer extension"
LIMITS = (
    "Screening result. Verify with a qualified engineer before use.",
    "Assumed independent sand/clay pairs with local depth reset, no surcharge "
    "or plug carry-over from previous pairs and no interaction across pairs.",
    "Assumed zero gradient for the sand peak over weakening clay only. "
    "Clay reactions retain the signed gradient down to the layer base.",
    "Assumed straight connections to and from each sand peak. Sand angles "
    "are solved from relative density, with tabulated angles for context only.",
    "Static bearing-plane depths below mudline. Dynamic arrest and field "
    "punch-through classification are not established.",
)


def _pair_points(sand, clay, geometry, assumptions):
    """Return the local peak and both ends of the affine clay branch."""
    for key in ("friction_angle_deg", "dilation_angle_deg"):
        finite(key, sand[key], strict=key == "friction_angle_deg")
        if sand[key] >= 90:
            raise ValueError(f"{key} must be below 90 degrees")
    k = clay["su_gradient_kpa_m"]
    finite("su_gradient_kpa_m", k, minimum=-float("inf"))
    finite("su_top_kpa", clay["su_top_kpa"], strict=True)
    base_su = clay["su_top_kpa"] + k * (clay["bottom_m"] - clay["top_m"])
    finite("clay base strength", base_su, strict=True)
    h = sand["bottom_m"] - sand["top_m"]
    profile = SandOverClay(
        diameter_m=geometry["diameter_m"], area_m2=geometry["area_m2"],
        sand_thickness_m=h, interface_su_kpa=clay["su_top_kpa"],
        clay_gradient_kpa_m=k if k >= 0 else 0.0,  # assumed for Eqs 4–12 only
        sand_submerged_weight_kn_m3=sand["submerged_weight_kn_m3"],
        clay_submerged_weight_kn_m3=clay["submerged_weight_kn_m3"],
        relative_density=sand["relative_density"],
        critical_state_friction_deg=assumptions["critical_state_friction_deg"],
        log_crushing_strength_kpa=assumptions["log_crushing_strength_kpa"],
        base_cone_angle_deg=geometry["base_cone_angle_deg"],
    )
    peak, interface = penetration_curve(profile, [h])
    # Eqs 13–14 depend on local su. Evaluating at H with the base su avoids
    # extending a negative gradient to an unbounded half-space.
    pressure = hu_clay_resistance_kpa(replace(profile, interface_su_kpa=base_su), h)
    return (
        replace(peak, depth_m=sand["top_m"] + peak.depth_m, branch="local_sand_peak"),
        replace(interface, depth_m=clay["top_m"], branch="clay_interface"),
        PenetrationPoint(clay["bottom_m"], pressure, pressure * profile.area_m2, "clay_base"),
    )


def _curve(spec: dict[str, Any]) -> list[PenetrationPoint]:
    soil, geometry = spec["soil"], spec["geometry"]
    layers = soil["layers"]
    if (soil["su_datum"] != "layer_top" or not isinstance(layers, list)
            or len(layers) < 4 or len(layers) % 2):
        raise ValueError("expected at least two sand/clay pairs with su_datum layer_top")
    assumptions = spec["method"]["assumptions"]
    finite("base_cone_angle_deg", assumptions["base_cone_angle_deg"], strict=True)
    if assumptions["base_cone_angle_deg"] != geometry["base_cone_angle_deg"]:
        raise ValueError("base_cone_angle_deg differs between geometry and method")
    points = [PenetrationPoint(0.0, 0.0, 0.0, "mudline")]
    for index in range(0, len(layers), 2):
        sand, clay = layers[index:index + 2]
        top = points[-1].depth_m
        for layer, kind in ((sand, "sand"), (clay, "clay")):
            if layer["type"] != kind:
                raise ValueError("expected alternating sand/clay pairs")
            finite("top_m", layer["top_m"])
            if layer["top_m"] != top:
                raise ValueError("layers must be contiguous from mudline")
            finite("bottom_m", layer["bottom_m"], minimum=top, strict=True)
            top = layer["bottom_m"]
        for point in _pair_points(sand, clay, geometry, assumptions):
            finite("depth_m", point.depth_m, minimum=points[-1].depth_m, strict=True)
            finite("load_kn", point.load_kn, strict=True)
            points.append(point)
    return points


def _support(points: list[PenetrationPoint], target: float) -> float | None:
    """Require an upward crossing with reserve beyond it, even at equality."""
    for a, b in pairwise(points):
        if a.load_kn <= target < b.load_kn:
            fraction = (target - a.load_kn) / (b.load_kn - a.load_kn)
            return a.depth_m + fraction * (b.depth_m - a.depth_m)
    return None


def _events(points: list[PenetrationPoint], preload: float) -> list[dict[str, Any]]:
    """Group consecutive losses and keep earlier barriers in the reach test."""
    events = []
    barrier = 0.0
    start = 0
    for index, (a, b) in enumerate(pairwise(points)):
        barrier = max(barrier, a.load_kn)
        if b.load_kn > a.load_kn:
            start = index + 1
            continue
        if index + 2 < len(points) and points[index + 2].load_kn <= b.load_kn:
            continue
        peak = points[start]
        if peak.load_kn > b.load_kn:
            events.append({
                "peak_depth_m": peak.depth_m, "peak_load_kn": peak.load_kn,
                "trough_depth_m": b.depth_m, "trough_load_kn": b.load_kn,
                "drop_kn": peak.load_kn - b.load_kn,
                "preload_reaches_peak": preload >= barrier,
                "peak_recovery_depth_m": _support(points[index + 1:], peak.load_kn),
            })
    return events


def _check_field_record(published):
    finite("published preload_kn", published["preload_kn"], strict=True)
    observed = published["observed_punch_through"]
    if observed is not None and not isinstance(observed, bool):
        raise ValueError("observed_punch_through must be boolean or unknown")
    depths = published["observed_final_penetration_m"]
    if depths is not None:
        if not isinstance(depths, list) or len(depths) != 2:
            raise ValueError("observed_final_penetration_m requires two depths")
        finite("observed lower depth", depths[0])
        finite("observed upper depth", depths[1], minimum=depths[0])


def evaluate_pairs(spec: dict[str, Any]) -> dict[str, Any]:
    """Screen a neutral spec. An untriggered assumed screen cannot clear a site."""
    try:
        load = spec["load_case"]
        if load["type"] != "vertical_preload" or spec["geometry"]["type"] != "spudcan":
            raise ValueError("expected spudcan geometry and vertical_preload")
        preload = load["preload_kn"]
        finite("preload_kn", preload, strict=True)
        finite("preload_factor", load["preload_factor"], strict=True)
        finite("water_depth_m", spec["environment"]["water_depth_m"])
        published = spec["sources"]["published"]
        _check_field_record(published)
        points = _curve(spec)
    except (KeyError, TypeError, ArithmeticError) as exc:
        raise ValueError(f"invalid layered spec or numerical range: {exc}") from None
    events = _events(points, preload)
    support = _support(points, preload)
    flagged = any(event["preload_reaches_peak"] for event in events)
    status = "review required — " + ("capacity loss reached" if flagged
                                    else "punch-through not established")
    if support is None:
        status += ", support not established within investigated depth"
    result = {
        "case_id": spec["case_id"], "method": PAIR_REFERENCE,
        "assumptions": dict(spec["method"]["assumptions"]), "limits": list(LIMITS),
        "sources": spec["sources"]["url"], "locator": spec["sources"]["locator"],
        "status": status, "preload_kn": preload,
        "curve": [asdict(point) for point in points], "events": events,
        "capacity_drop": bool(events), "punch_through_flag": True if flagged else None,
        "preload_equilibrium_depth_m": support,
    }
    depths = published["observed_final_penetration_m"]
    if load["preload_factor"] == 1 and preload == published["preload_kn"] and depths is not None:
        low, high = depths
        result["published_comparison"] = {
            "observed_final_penetration_m": depths,
            "observed_punch_through": published["observed_punch_through"],
            "difference_from_range_m": (
                None if support is None else support - min(max(support, low), high)
            ),
        }
    return result
