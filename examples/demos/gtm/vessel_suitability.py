"""Compare illustrative vessel envelopes with GTM operation requirements."""

from __future__ import annotations

from math import isclose, isfinite
from statistics import mean
from urllib.parse import urlsplit

LIFT_OPERATIONS = ("installation", "heavy_lift", "mudmat", "jumper", "manifold", "subsea_structure")
_COMMON = {"operation", "water_depth_m", "hs_m", "wind_ms", "current_ms"}
_LIFT = {
    "tp_s",
    "window_h",
    "required_window_h",
    "min_dp_class",
    "hook_load_te",
    "radius_m",
    "hook_height_m",
    "min_wire_mbl_te",
    "max_heave_m",
    "max_roll_deg",
    "max_pitch_deg",
}
_PIPELAY = {
    "lay_method",
    "pipe_od_in",
    "tension_te",
    "min_stinger_length_m",
    "departure_angle_deg",
    "min_lay_rate_km_per_day",
    "max_cost_units_per_km",
}


def _validate_scenario(scenario: dict) -> None:
    if not isinstance(scenario, dict) or scenario.get("operation") not in (
        *LIFT_OPERATIONS,
        "pipelay",
    ):
        raise ValueError("Expected a lift or pipelay operation")
    pipelay = scenario["operation"] == "pipelay"
    fields = _COMMON | (_PIPELAY if pipelay else _LIFT)
    if scenario.keys() != fields:
        raise ValueError(f"Missing or unexpected fields {sorted(scenario.keys() ^ fields)}")
    if pipelay and scenario["lay_method"] not in ("S-lay", "J-lay", "reel-lay"):
        raise ValueError("Expected S-lay, J-lay or reel-lay for lay_method")
    if not pipelay and (
        type(scenario["min_dp_class"]) is not int or scenario["min_dp_class"] not in (1, 2, 3)
    ):
        raise ValueError("Expected 1, 2 or 3 for min_dp_class")
    for key in sorted(fields - {"operation", "lay_method"}):
        value = scenario[key]
        allow_zero = key in {"hs_m", "wind_ms", "current_ms", "window_h", "departure_angle_deg"}
        if (
            type(value) not in (int, float)
            or not isfinite(value)
            or value < 0
            or (value == 0 and not allow_zero)
        ):
            raise ValueError(f"Invalid numeric requirement for {key}")


def validate_catalog(catalog: dict) -> None:
    """Keep every candidate traceable to class context and demo assumptions."""
    vessels = catalog["vessels"]
    ids = [v["id"] for v in vessels]
    if not ids or len(set(ids)) != len(ids):
        raise ValueError("Expected unique vessel IDs in a nonempty catalog")
    if not isinstance(catalog.get("_version"), str) or not catalog["_version"].strip():
        raise ValueError("Missing catalog version")
    for field in ("_assumptions", "_references"):
        notes = catalog.get(field)
        if (
            not isinstance(notes, list)
            or not notes
            or not all(isinstance(note, str) and note.strip() for note in notes)
        ):
            raise ValueError(f"Missing catalog {field}")
    sources = catalog.get("_sources")
    if not isinstance(sources, dict):
        raise ValueError("Missing catalog sources")
    for key in ("standard", *ids):
        if key not in sources:
            raise ValueError(f"Missing source for {key}")
    for key, ref in sources.items():
        if not isinstance(ref, dict) or not isinstance(ref.get("url"), str):
            raise ValueError(f"Missing source URL for {key}")
        url = urlsplit(ref["url"])
        title = ref.get("title")
        if (
            not isinstance(title, str)
            or not title.strip()
            or url.scheme != "https"
            or not url.hostname
        ):
            raise ValueError(f"Missing or invalid source for {key}")


def _lift_checks(s: dict, vessel: dict) -> dict:
    general = vessel["general"]
    crane = vessel["crane_main"]
    curve = crane["crane_capacity_curve"]
    radius = s["radius_m"]
    motion = vessel["motion_characteristics"]
    amplitude = s["hs_m"] / 2
    periods = vessel["operational_limits"]["heavy_lift"]["max_tp_range_s"]
    checks = {
        "Water depth (m)": {
            "value": s["water_depth_m"],
            "min": general["draft_operational_m"],
            "max": general["max_water_depth_m"],
        },
        "DP class": {
            "value": general["dp_class"],
            "required": f"DP{s['min_dp_class']} or higher",
            "passed": int(general["dp_class"].removeprefix("DP")) >= s["min_dp_class"],
        },
        "Peak period Tp (s)": {"value": s["tp_s"], "min": periods[0], "max": periods[1]},
        "Weather window (h)": {"value": s["window_h"], "min": s["required_window_h"]},
        "Crane radius (m)": {
            "value": radius,
            "min": curve[0]["radius_m"],
            "max": curve[-1]["radius_m"],
        },
        "Hook height (m)": {"value": s["hook_height_m"], "max": crane["max_hook_height_m"]},
        "Wire MBL (t)": {"value": crane["main_wire_mbl_te"], "min": s["min_wire_mbl_te"]},
    }
    # Drop floating-point noise at inclusive limits, e.g. 0.75 * 0.8 vs 0.6 m.
    for axis, unit in (("heave", "m"), ("roll", "deg"), ("pitch", "deg")):
        peak = motion[f"{axis}_rao"][f"peak_amplitude_{unit}_per_m"]
        checks[f"{axis.title()} ({unit})"] = {
            "value": round(amplitude * peak, 12),
            "max": s[f"max_{axis}_{unit}"],
        }
    # Never extrapolate a load chart. Outside it the radius itself fails.
    for a, b in zip(curve, curve[1:]):
        if a["radius_m"] <= radius <= b["radius_m"]:
            fraction = (radius - a["radius_m"]) / (b["radius_m"] - a["radius_m"])
            swl = a["swl_te"] + fraction * (b["swl_te"] - a["swl_te"])
            checks["Crane SWL (t)"] = {"value": s["hook_load_te"], "max": round(swl, 10)}
            break
    return checks


def _pipelay_checks(s: dict, vessel: dict) -> dict:
    system = vessel["pipelay_system"]
    depths = system["water_depth_range"]
    pipe = system["pipe_capacity"]
    stinger = system["stinger"]
    angles = stinger["adjustable_angle_range_deg"]
    rates = system["typical_lay_rate"]
    rate = (rates["min_km_per_day"] + rates["max_km_per_day"]) / 2
    return {
        "Lay method": {
            "value": system["method"],
            "required": s["lay_method"],
            "passed": system["method"] == s["lay_method"],
        },
        "Water depth (m)": {
            "value": s["water_depth_m"],
            "min": depths["min_m"],
            "max": depths["max_m"],
        },
        "Pipe OD (in)": {
            "value": s["pipe_od_in"],
            "min": pipe["min_diameter_in"],
            "max": pipe["max_diameter_in"],
        },
        "Tension (t)": {"value": s["tension_te"], "max": system["tensioner"]["capacity_te"]},
        "Stinger length (m)": {"value": stinger["length_m"], "min": s["min_stinger_length_m"]},
        "Departure angle (deg)": {
            "value": s["departure_angle_deg"],
            "min": angles[0],
            "max": angles[1],
        },
        "Lay rate (km/day)": {"value": rate, "min": s["min_lay_rate_km_per_day"]},
        "Cost (units/km)": {
            "value": vessel["daily_cost_units"] / rate,
            "max": s["max_cost_units_per_km"],
        },
    }


def _evaluate(vessel: dict, checks: dict) -> dict:
    """Hard gates precede ranking. Score the available fractional reserves."""
    margins = {}
    failed = []
    for name, check in checks.items():
        value = check["value"]
        if "required" in check:
            if not check["passed"]:
                failed.append(name)
            continue
        low, high = check.get("min"), check.get("max")
        if (low is not None and value < low) or (high is not None and value > high):
            failed.append(name)
        else:
            margins[name] = 1 - max(low / value if low else 0, value / high if high else 0)

    tightest = min(margins.values(), default=0)
    return {
        "vessel_id": vessel["id"],
        "name": vessel["name"],
        "go_nogo": "NO_GO" if failed else "GO",
        "suitability_score": 0 if failed else round(100 * mean(margins.values()), 1),
        "limiting_drivers": failed or [k for k, v in margins.items() if isclose(v, tightest)],
        "checks": checks,
    }


def rank_vessels(scenario: dict, catalog: dict) -> list[dict]:
    """Return an ordered comparison of the candidates in a single vessel class catalog."""
    _validate_scenario(scenario)
    validate_catalog(catalog)
    pipelay = scenario["operation"] == "pipelay"
    operation = "pipelay_operations" if pipelay else "heavy_lift"
    operation_checks = _pipelay_checks if pipelay else _lift_checks
    rows = []
    for vessel in catalog["vessels"]:
        limits = vessel["operational_limits"][operation]
        checks = {
            "Wave height Hs (m)": {"value": scenario["hs_m"], "max": limits["max_hs_m"]},
            "Wind (m/s)": {"value": scenario["wind_ms"], "max": limits["max_wind_speed_ms"]},
            "Current (m/s)": {"value": scenario["current_ms"], "max": limits["max_current_ms"]},
        }
        checks.update(operation_checks(scenario, vessel))
        rows.append(_evaluate(vessel, checks))

    rows.sort(key=lambda row: (row["go_nogo"] != "GO", -row["suitability_score"], row["vessel_id"]))
    for rank, row in enumerate(rows, start=1):
        row["rank"] = rank
    return rows
