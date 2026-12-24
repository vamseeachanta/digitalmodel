# ABOUTME: Regulatory compliance engine — IMO/ABS/DNV automated checks
# ABOUTME: Preliminary checks with explicit missing-data status
"""Legacy compliance screens with PASS, FAIL and NOT_EVALUATED results."""

import math
from numbers import Real

from digitalmodel.naval_architecture.damage_stability import (
    check_imo_intact_stability,
)
from digitalmodel.naval_architecture.imo_weather_criterion import (
    imo_weather_criterion,
    not_evaluated as weather_not_evaluated,
)
from digitalmodel.common.limits import within_limit

_FREEBOARD_COEFF = 0.025  # module screening rule, not ICLL Type B (#6178)
_FREEBOARD_BASIS = (
    "module screening rule 0.025 x LWL, not ICLL 1966 Type B; "
    "46 CFR 42.20-15(b)(1) table and 42.20-5 corrections not applied"
)
_IMO_INTACT_NAME = "IMO Intact Stability (Part A 2.2, 6 criteria)"
_POSITIVE_INPUTS = {
    "lwl_m", "beam_m", "draft_m", "depth_m", "prop_diameter_m",
    "displacement_tonnes", "min_ratio", "max_ratio", "max_trim_fraction",
}


def _not_evaluated(name, code, reason, unit=None) -> dict:
    """Issue #2597: absence of evidence must never produce a passing check."""
    return {"name": name, "code": code, "pass": False,
            "status": "NOT_EVALUATED", "reason": reason,
            "value": None, "required": None, "unit": unit}


def _finite(value) -> bool:
    if not isinstance(value, Real) or isinstance(value, bool):
        return False
    try:
        return math.isfinite(value)
    except OverflowError:
        return False


def _validate_inputs(name, code, unit=None, **inputs):
    """Apply the same input contract to direct and aggregate calls."""
    invalid = []
    for key, value in inputs.items():
        if key in ("angles_deg", "gz_m"):
            valid = (isinstance(value, (list, tuple)) and len(value) >= 2
                     and all(_finite(v) for v in value))
        else:
            valid = _finite(value)
            if valid and key in _POSITIVE_INPUTS:
                valid = value > 0
            elif valid and key == "cb":
                valid = 0 < value <= 1
            elif valid and key == "actual_z_cm3":
                valid = value >= 0
        if not valid:
            invalid.append(key)
    if invalid:
        return _not_evaluated(
            name, code, "Missing or invalid inputs: " + ", ".join(invalid), unit)
    if "min_ratio" in inputs and inputs["min_ratio"] > inputs["max_ratio"]:
        return _not_evaluated(name, code, "min_ratio must not exceed max_ratio", unit)
    if "angles_deg" in inputs:
        angles, gz = inputs["angles_deg"], inputs["gz_m"]
        if (len(angles) != len(gz)
                or any(b <= a for a, b in zip(angles, angles[1:]))):
            return _not_evaluated(
                name, code, "angles_deg and gz_m require equal lengths and increasing angles")
    return None


def _evaluated(name, code, passed, **values) -> dict:
    """Return a consistent status and a native boolean for every public check."""
    passed = bool(passed)
    return {"name": name, "code": code, "pass": passed,
            "status": "PASS" if passed else "FAIL", **values}


def check_imo_intact(angles_deg, gz_m, gm_m, *, downflooding_angle_deg=None,
                     downflooding_not_limiting=None) -> dict:
    """Screen the six Part A 2.2 criteria; Part A 2.3 is ``check_imo_weather``.

    Give the downflooding angle, or the reason no opening limits the curve.
    Without either, a curve that meets the criteria is NOT_EVALUATED.
    """
    invalid = _validate_inputs(_IMO_INTACT_NAME, "IMO-IS-2008",
                               angles_deg=angles_deg, gz_m=gz_m, gm_m=gm_m)
    if invalid is not None:
        return invalid
    limit = 40.0
    if downflooding_angle_deg is not None:
        if not _finite(downflooding_angle_deg) or downflooding_angle_deg <= 0:
            return _not_evaluated(_IMO_INTACT_NAME, "IMO-IS-2008",
                                  "Invalid downflooding_angle_deg")
        limit = max(30.0, min(40.0, downflooding_angle_deg))
    if angles_deg[0] != 0 or angles_deg[-1] < limit:
        return _not_evaluated(
            _IMO_INTACT_NAME, "IMO-IS-2008",
            f"angles_deg must start at 0 and cover at least {limit:g} degrees")
    try:
        r = check_imo_intact_stability(
            angles_deg, gz_m, gm_m, downflooding_angle_deg=downflooding_angle_deg,
            downflooding_not_limiting=downflooding_not_limiting)
    except ValueError as exc:
        return _not_evaluated(_IMO_INTACT_NAME, "IMO-IS-2008", str(exc))
    if r["status"] == "not_evaluated":
        return {**_not_evaluated(_IMO_INTACT_NAME, "IMO-IS-2008", r["reason"]),
                "details": r["criteria"]}
    return _evaluated(_IMO_INTACT_NAME, "IMO-IS-2008", r["overall_pass"],
                      details=r["criteria"])


_WEATHER_KEYS = (
    "windage_area_m2", "windage_lever_m", "kg_m", "deck_edge_immersion_deg",
    "downflooding_angle_deg", "bilge", "bilge_keel_area_m2", "roll_period_s",
    "wind_pressure_pa", "wind_pressure_basis",
)


def check_imo_weather(angles_deg, gz_m, gm_m, lwl_m, beam_m, draft_m,
                      displacement_tonnes, cb, weather) -> dict:
    """IMO IS Code 2008 Part A 2.3 severe wind and rolling criterion.

    ``weather`` holds the windage and roll inputs (``_WEATHER_KEYS``); the hull
    and GZ inputs are shared with the other checks. Missing data is
    NOT_EVALUATED (see ``imo_weather_criterion``).
    """
    if not isinstance(weather, dict):
        return weather_not_evaluated("Missing or invalid inputs: imo_weather")
    unknown = sorted(set(weather) - set(_WEATHER_KEYS))
    if unknown:
        return weather_not_evaluated("Unknown imo_weather keys: " + ", ".join(unknown))
    inputs = {key: weather.get(key) for key in _WEATHER_KEYS}
    inputs["wind_pressure_pa"] = weather.get("wind_pressure_pa", 504.0)
    result = imo_weather_criterion(
        heel_deg=angles_deg, gz_m=gz_m, gm_m=gm_m, lwl_m=lwl_m, beam_m=beam_m,
        draft_m=draft_m, displacement_t=displacement_tonnes,
        block_coefficient=cb, **inputs)
    if "wind_pressure_pa" not in weather:
        result["defaulted_inputs"] = [
            "wind_pressure_pa = 504 Pa (IS Code 2008 Part A 2.3.2, unrestricted service)"
        ]
    return result


def check_min_freeboard(freeboard_m: float, lwl_m: float) -> dict:
    """Module screening rule: freeboard >= 0.025 x LWL (issue #6178).

    This is not the ICLL 1966 Type B freeboard. The Load Line tabular value
    (46 CFR 42.20-15(b)(1)) is 33 % to 65 % of 0.025 L over 80-1200 ft, and
    the 42.20-5 corrections are not applied here. A ship at its assigned
    Load Line freeboard can fail this screen.
    """
    name, code = "Minimum freeboard screen (0.025 x LWL)", "MODULE-SCREEN"
    invalid = _validate_inputs(name, code, "m", freeboard_m=freeboard_m, lwl_m=lwl_m)
    if invalid is not None:
        invalid["basis"] = _FREEBOARD_BASIS
        return invalid
    req = _FREEBOARD_COEFF * lwl_m
    return _evaluated(name, code, within_limit(req, freeboard_m),
                      value=round(freeboard_m, 2), required=round(req, 2), unit="m",
                      basis=_FREEBOARD_BASIS)


def check_beam_draft_ratio(beam_m, draft_m, max_ratio=5.0, min_ratio=1.8) -> dict:
    """DNV beam/draft ratio check for conventional ships."""
    name, code = "Beam/draft ratio", "DNV-RU-SHIP"
    invalid = _validate_inputs(name, code, "dimensionless", beam_m=beam_m,
                               draft_m=draft_m, max_ratio=max_ratio, min_ratio=min_ratio)
    if invalid is not None:
        return invalid
    r = beam_m / draft_m
    return _evaluated(name, code, (within_limit(min_ratio, r) and within_limit(r, max_ratio)),
                      value=round(r, 2), required=f"{min_ratio}-{max_ratio}",
                      unit="dimensionless")


def check_length_beam_ratio(lwl_m, beam_m, max_ratio=11.0, min_ratio=4.0) -> dict:
    """DNV length/beam ratio check."""
    name, code = "Length/beam ratio", "DNV-RU-SHIP"
    invalid = _validate_inputs(name, code, "dimensionless", lwl_m=lwl_m,
                               beam_m=beam_m, max_ratio=max_ratio, min_ratio=min_ratio)
    if invalid is not None:
        return invalid
    r = lwl_m / beam_m
    return _evaluated(name, code, (within_limit(min_ratio, r) and within_limit(r, max_ratio)),
                      value=round(r, 2), required=f"{min_ratio}-{max_ratio}",
                      unit="dimensionless")


def check_draft_depth_ratio(draft_m, depth_m=None, max_ratio=0.85) -> dict:
    """DNV draft/depth ratio for adequate reserve buoyancy."""
    name, code = "Draft/depth ratio", "DNV-RU-SHIP"
    invalid = _validate_inputs(name, code, "dimensionless", draft_m=draft_m,
                               depth_m=depth_m, max_ratio=max_ratio)
    if invalid is not None:
        return invalid
    r = draft_m / depth_m
    return _evaluated(name, code, within_limit(r, max_ratio),
                      value=round(r, 2), required=f"≤{max_ratio}", unit="dimensionless")


def check_section_modulus(lwl_m, beam_m, draft_m, cb, actual_z_cm3) -> dict:
    """Legacy strength screen; coefficient and unit qualification remain open."""
    name, code = "Hull girder section modulus", "ABS-SVR"
    invalid = _validate_inputs(name, code, "cm³", lwl_m=lwl_m, beam_m=beam_m,
                               draft_m=draft_m, cb=cb, actual_z_cm3=actual_z_cm3)
    if invalid is not None:
        return invalid
    z_req = 0.01 * lwl_m**2 * beam_m * (cb + 0.7)
    return _evaluated(name, code, within_limit(z_req, actual_z_cm3),
                      value=round(actual_z_cm3, 0), required=round(z_req, 0), unit="cm³")


def check_displacement_lwl_ratio(displacement_tonnes, lwl_m) -> dict:
    """Displacement/length ratio (slenderness) — general range check."""
    name, code = "Displacement/length ratio", "GENERAL"
    unit = "tonnes/((0.01·L)³)"
    invalid = _validate_inputs(name, code, unit,
                               displacement_tonnes=displacement_tonnes, lwl_m=lwl_m)
    if invalid is not None:
        return invalid
    r = displacement_tonnes / (0.01 * lwl_m) ** 3
    return _evaluated(name, code, (within_limit(30.0, r) and within_limit(r, 600.0)),
                      value=round(r, 1), required="30-600", unit=unit)


def check_propeller_immersion(draft_m, prop_diameter_m=None) -> dict:
    """Minimum propeller immersion for cavitation avoidance."""
    name, code = "Propeller tip immersion", "DNV-RU-SHIP"
    invalid = _validate_inputs(name, code, "m", draft_m=draft_m,
                               prop_diameter_m=prop_diameter_m)
    if invalid is not None:
        return invalid
    tip = draft_m - prop_diameter_m
    req = 0.1 * prop_diameter_m
    return _evaluated(name, code, within_limit(req, tip),
                      value=round(tip, 2), required=round(req, 2), unit="m")


def check_max_trim(trim_m, lwl_m, max_trim_fraction=0.015) -> dict:
    """Maximum trim check (general practice: trim < 1.5% LWL)."""
    name, code = "Maximum trim", "GENERAL"
    invalid = _validate_inputs(name, code, "m", trim_m=trim_m, lwl_m=lwl_m,
                               max_trim_fraction=max_trim_fraction)
    if invalid is not None:
        return invalid
    mx = max_trim_fraction * lwl_m
    return _evaluated(name, code, within_limit(abs(trim_m), mx),
                      value=round(abs(trim_m), 2), required=round(mx, 2), unit="m")


def run_compliance_checks(vessel: dict) -> dict:
    """Evaluate the complete check set, exposing missing or invalid inputs.

    Each check requires every named input; no geometry or measured strength is
    inferred. Missing, None, nonfinite or malformed data is NOT_EVALUATED.
    FAIL takes precedence over NOT_EVALUATED in the aggregate. ``overall_pass``
    is true only when every intended check was evaluated and passed. ``failed``
    excludes unevaluated checks, counted separately as ``not_evaluated``.

    IMO stability covers Part A 2.2 and the Part A 2.3 weather criterion; the
    weather inputs are read from ``vessel["imo_weather"]``. These are legacy preliminary screens; their approximate rule coefficients
    are unchanged and do not establish class or statutory compliance.
    """
    specifications = (
        (check_imo_weather, ("angles_deg", "gz_m", "gm_m", "lwl_m", "beam_m",
                             "draft_m", "displacement_tonnes", "cb",
                             "imo_weather")),
        (check_min_freeboard, ("freeboard_m", "lwl_m")),
        (check_beam_draft_ratio, ("beam_m", "draft_m")),
        (check_length_beam_ratio, ("lwl_m", "beam_m")),
        (check_draft_depth_ratio, ("draft_m", "depth_m")),
        (check_displacement_lwl_ratio, ("displacement_tonnes", "lwl_m")),
        (check_section_modulus, ("lwl_m", "beam_m", "draft_m", "cb", "actual_z_cm3")),
        (check_propeller_immersion, ("draft_m", "prop_diameter_m")),
        (check_max_trim, ("trim_m", "lwl_m")),
    )
    weather = vessel.get("imo_weather")
    checks = [check_imo_intact(
        vessel.get("angles_deg"), vessel.get("gz_m"), vessel.get("gm_m"),
        downflooding_angle_deg=(
            weather.get("downflooding_angle_deg") if isinstance(weather, dict) else None
        ),
    )]
    checks.extend(function(*(vessel.get(key) for key in keys))
                  for function, keys in specifications)

    passed = sum(c["status"] == "PASS" for c in checks)
    failed = sum(c["status"] == "FAIL" for c in checks)
    not_evaluated = sum(c["status"] == "NOT_EVALUATED" for c in checks)
    if failed:
        status = "FAIL"
    elif not checks or not_evaluated:
        status = "NOT_EVALUATED"
    else:
        status = "PASS"
    return {
        "name": "Preliminary compliance screens (IMO Part A 2.2 and 2.3)",
        "overall_pass": status == "PASS",
        "status": status,
        "checks": checks,
        "total": len(checks),
        "passed": passed,
        "failed": failed,
        "not_evaluated": not_evaluated,
    }
