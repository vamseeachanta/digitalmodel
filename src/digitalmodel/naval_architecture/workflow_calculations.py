"""Calculation adapters for engine-routed naval architecture workflows."""

from __future__ import annotations

import math
from dataclasses import asdict
from typing import Any


def run_damage_stability(input_payload: dict[str, Any]) -> dict[str, Any]:
    from digitalmodel.naval_architecture.damage_stability import (
        angle_of_max_gz,
        check_imo_intact_stability,
        flooded_gm,
        gz_area_under_curve,
        interpolate_gz,
        lost_buoyancy_sinkage,
    )

    intact = input_payload["intact_stability"]
    flooding = input_payload["flooding"]
    angles = intact["angles_deg"]
    gz_values = intact["gz_m"]
    return {
        "area_to_30_m_rad": gz_area_under_curve(angles, gz_values, 30.0),
        "area_to_40_m_rad": (
            gz_area_under_curve(angles, gz_values, 40.0) if angles[-1] >= 40 else None
        ),
        "gz_at_30_m": interpolate_gz(angles, gz_values, 30.0),
        "angle_of_max_gz_deg": angle_of_max_gz(angles, gz_values),
        "imo_intact_stability": check_imo_intact_stability(
            angles,
            gz_values,
            intact["gm_m"],
            downflooding_angle_deg=intact.get("downflooding_angle_deg"),
            downflooding_not_limiting=intact.get("downflooding_not_limiting"),
        ),
        "sinkage_m": lost_buoyancy_sinkage(
            flooding["compartment_volume_m3"],
            flooding["permeability"],
            flooding["waterplane_area_m2"],
        ),
        "flooded_gm_m": flooded_gm(
            flooding["intact_gm_m"],
            flooding["lost_waterplane_inertia_m4"],
            flooding["displacement_tonnes"],
        ),
    }


def run_platform_stability(input_payload: dict[str, Any]) -> dict[str, Any]:
    """Screen a platform with finite real hydrostatics and increasing heel grids.

    Displacement, waterplane area and inertia, GM, supplied draught, immersion
    and flooding angles are positive. KG, KB and KN are signed metres. Wind
    load factors are nonnegative. Omit optional inputs when unavailable.
    With KN, the reported and assessed curve includes every cross-curve station.
    """
    from digitalmodel.common import validate
    from digitalmodel.naval_architecture.floating_platform_stability import (
        check_intact_stability,
        compute_gm,
        compute_gz_curve,
        compute_wind_heel,
    )

    vessel = input_payload["vessel"]
    wind_input = input_payload["wind"]
    platform_type = input_payload["platform_type"]
    displacement = validate.positive("displacement_t", vessel["displacement_t"])
    kg = validate.finite("kg_m", vessel["kg_m"])
    kb = validate.finite("kb_m", vessel["kb_m"])
    gm_m = compute_gm(
        displacement, kg, kb,
        validate.positive("waterplane_area_m2", vessel["waterplane_area_m2"]),
        waterplane_inertia_m4=validate.positive(
            "waterplane_inertia_m4", vessel.get("waterplane_inertia_m4")
        ),
    )
    curve = input_payload["gz_curve"]
    heels = validate.finite_values("heel_angles_deg", curve["heel_angles_deg"])
    if heels.ndim != 1 or not heels.size or (heels[1:] <= heels[:-1]).any():
        raise ValueError("heel_angles_deg must be a nonempty increasing vector")
    angles = heels.tolist()
    kn = stations = None
    if "kn_values" in curve:
        values = validate.finite_values("kn_values", curve["kn_values"])
        if values.ndim != 1 or not values.size:
            raise ValueError("kn_values must be a nonempty vector")
        kn = values.tolist()
        if "kn_angles_deg" in curve:
            grid = validate.finite_values("kn_angles_deg", curve["kn_angles_deg"])
            if grid.shape != values.shape:
                raise ValueError("kn_angles_deg must match kn_values")
            stations = grid.tolist()
        else:
            stations = [5.0 * i for i in range(len(kn))]
        # Keep the original table order for compute_gz_curve's monotonicity check.
        angles = sorted(set(angles).union(stations))
    elif "kn_angles_deg" in curve:
        raise ValueError("kn_angles_deg needs kn_values")
    gz_curve = compute_gz_curve(
        gm_m, angles, kg_m=kg if kn is not None else None,
        kn_values=kn, kn_angles_deg=stations,
    )
    deck = "deck_edge_immersion_deg"
    flood = "flooding_angle_deg"
    if "draught_m" in wind_input and wind_input["draught_m"] is None:
        raise ValueError("omit draught_m or supply a positive draught")
    wind = compute_wind_heel(
        wind_input["wind_pressure_kpa"],
        wind_input["projected_area_m2"],
        wind_input["heeling_arm_m"],
        displacement,
        gm_m,
        draught_m=wind_input.get("draught_m"),
        deck_edge_immersion_deg=(
            validate.positive(deck, wind_input[deck]) if deck in wind_input else None
        ),
        gz_curve=gz_curve if kn is not None else None,
    )
    stability = asdict(check_intact_stability(
        platform_type, gm_m, gz_curve, wind,
        flooding_angle_deg=(
            validate.positive(flood, input_payload[flood]) if flood in input_payload else None
        ),
    ))
    return {
        **stability,
        "kz_m": kg,
        "kb_m": kb,
        "bm_m": gm_m + kg - kb,
        "platform_type": platform_type,
        "wind_heel_angle_deg": wind.heel_angle_deg,
        "wind_pressure_kpa": wind.wind_pressure_kpa,
        "heeling_arm_m": wind.heeling_arm_m,
        "gz_curve": [{"heel_deg": heel, "gz_m": gz} for heel, gz in gz_curve],
        "inputs_not_used": _not_used("vessel", vessel, _PLATFORM_VESSEL_NOT_USED),
    }


# NB-13: hull keys the hull_resistance adapter evaluates. Unknown keys (for
# example a trim) are rejected rather than ignored.
_HULL_RESISTANCE_REQUIRED = (
    "lwl_m",
    "beam_m",
    "draft_m",
    "displacement_m3",
    "midship_area_m2",
    "waterplane_area_m2",
    "lcb_pct",
    "cstern",
    "bulbous_bow_area_m2",
    "transom_area_m2",
)
_HULL_RESISTANCE_OPTIONAL = (
    "cm",
    "cp",
    "bulb_centre_height_m",
    "draft_forward_m",
    "appendage_areas_m2",
    "appendage_factors",
)


def _validate_hull_resistance_hull(hull: dict[str, Any]) -> None:
    """Fail closed on missing, unknown or inconsistent hull resistance inputs."""
    if not isinstance(hull, dict):
        raise ValueError("hull_resistance.hull must be a mapping")
    missing = [k for k in _HULL_RESISTANCE_REQUIRED if hull.get(k) is None]
    if missing:
        raise ValueError(
            f"hull_resistance.hull missing required keys {missing}; transom and "
            "bulbous-bow areas must be declared explicitly (0 when absent)"
        )
    known = set(_HULL_RESISTANCE_REQUIRED) | set(_HULL_RESISTANCE_OPTIONAL)
    unknown = sorted(set(hull) - known)
    if unknown:
        raise ValueError(
            f"hull_resistance.hull has unsupported keys {unknown}; they are not "
            "evaluated by the Holtrop-Mennen adapter"
        )
    for key in ("bulbous_bow_area_m2", "transom_area_m2"):
        value = float(hull[key])
        if not (math.isfinite(value) and value >= 0.0):
            raise ValueError(f"hull_resistance.hull.{key} must be finite and >= 0")
    if float(hull["bulbous_bow_area_m2"]) > 0.0:
        absent = [
            k
            for k in ("bulb_centre_height_m", "draft_forward_m")
            if hull.get(k) is None
        ]
        if absent:
            raise ValueError(
                f"hull_resistance.hull requires {absent} when bulbous_bow_area_m2 > 0"
            )
    areas = hull.get("appendage_areas_m2")
    factors = hull.get("appendage_factors")
    if (areas is None) != (factors is None) or (
        areas is not None and len(areas) != len(factors)
    ):
        raise ValueError(
            "hull_resistance.hull appendage_areas_m2 and appendage_factors must "
            "be supplied together with equal lengths"
        )


def run_hull_resistance(input_payload: dict[str, Any]) -> dict[str, Any]:
    hull = input_payload["hull"]
    _validate_hull_resistance_hull(hull)
    speed_ms = input_payload["operating"]["speed_ms"]
    coefficients = _hull_form_coefficients(hull)
    wetted_surface, resistance_n = _holtrop_resistance(hull, speed_ms, coefficients)

    from digitalmodel.naval_architecture.holtrop_mennen import (
        effective_power,
        range_flags,
    )
    from digitalmodel.naval_architecture.hull_form import (
        displacement_from_cb,
        froude_number,
    )

    return {
        "coefficients": coefficients,
        "displacement_tonnes": displacement_from_cb(
            coefficients["cb"], hull["lwl_m"], hull["beam_m"], hull["draft_m"]
        ),
        "froude_number": froude_number(speed_ms, hull["lwl_m"]),
        "wetted_surface_m2": wetted_surface,
        "total_resistance_N": resistance_n,
        "effective_power_W": effective_power(resistance_n, speed_ms),
        "method_range_flags": range_flags(
            hull["lwl_m"], hull["beam_m"], hull["draft_m"],
            coefficients["cp"], hull["cstern"],
        ),
        "inputs_not_used": _not_used("hull", hull, _HULL_RESISTANCE_NOT_USED),
    }


def _hull_form_coefficients(hull: dict[str, Any]) -> dict[str, float]:
    from digitalmodel.naval_architecture.hull_form import (
        block_coefficient,
        midship_coefficient,
        prismatic_coefficient,
        vertical_prismatic_coefficient,
        volumetric_coefficient,
        waterplane_coefficient,
    )

    cb = block_coefficient(
        hull["displacement_m3"], hull["lwl_m"], hull["beam_m"], hull["draft_m"]
    )
    cm = midship_coefficient(hull["midship_area_m2"], hull["beam_m"], hull["draft_m"])
    cwp = waterplane_coefficient(
        hull["waterplane_area_m2"], hull["lwl_m"], hull["beam_m"]
    )
    cp_from_cb_cm = prismatic_coefficient(cb, cm)
    return {
        "cb": cb,
        "cm": cm,
        "cwp": cwp,
        "cvp": vertical_prismatic_coefficient(cb, cwp),
        "cv": volumetric_coefficient(hull["displacement_m3"], hull["lwl_m"]),
        "cp": hull.get("cp", cp_from_cb_cm),
        "cp_from_cb_cm": cp_from_cb_cm,
    }


def _holtrop_resistance(
    hull: dict[str, Any],
    speed_ms: float,
    coefficients: dict[str, float],
) -> tuple[float, float]:
    from digitalmodel.naval_architecture.holtrop_mennen import (
        total_resistance,
        wetted_surface_holtrop,
    )

    abt = float(hull["bulbous_bow_area_m2"])
    at = float(hull["transom_area_m2"])
    # hb enters only the bulb terms; tf also enters the correlation allowance.
    tf = float(hull.get("draft_forward_m", hull["draft_m"]))
    hb = float(hull.get("bulb_centre_height_m", 0.0))
    wetted_surface = wetted_surface_holtrop(
        hull["lwl_m"],
        hull["beam_m"],
        hull["draft_m"],
        coefficients["cb"],
        coefficients["cm"],
        coefficients["cwp"],
        abt,
    )
    resistance_n = total_resistance(
        hull["lwl_m"],
        hull["beam_m"],
        hull["draft_m"],
        coefficients["cb"],
        coefficients["cm"],
        coefficients["cwp"],
        coefficients["cp"],
        hull["lcb_pct"],
        hull["cstern"],
        speed_ms,
        abt,
        tf,
        hb,
        at,
        appendage_areas=hull.get("appendage_areas_m2"),
        appendage_factors=hull.get("appendage_factors"),
    )
    return wetted_surface, resistance_n


def run_hull_seakeeping(input_payload: dict[str, Any]) -> dict[str, Any]:
    """Use one rigid load case for both periods when the vessel supplies one."""
    from digitalmodel.naval_architecture.gyradius import gyradius_from_mass_distribution
    from digitalmodel.naval_architecture.mass_properties import BodyInput
    from digitalmodel.naval_architecture.seakeeping import (
        encounter_frequency,
        motion_sickness_incidence,
        natural_heave_period,
        natural_pitch_period,
        natural_roll_period,
        significant_motion,
        simple_heave_rao,
    )

    vessel = input_payload["vessel"]
    wave = input_payload["wave"]
    rigid = None
    if "mass_distribution" in vessel:
        loads = {
            group: [BodyInput(**body) for body in bodies]
            for group, bodies in vessel["mass_distribution"].items()
        }
        rigid = gyradius_from_mass_distribution(**loads)
        if not math.isclose(rigid.mass_kg, 1000 * vessel["displacement_tonnes"]):
            raise ValueError("mass distribution must match vessel displacement_tonnes")

    heave_period_s = natural_heave_period(
        vessel["displacement_tonnes"], vessel["waterplane_area_m2"]
    )
    natural_heave_frequency = 2.0 * math.pi / heave_period_s
    encounter = encounter_frequency(
        wave["frequency_rad_s"], vessel["speed_ms"], wave["heading_deg"]
    )
    result: dict[str, Any] = {
        "natural_roll_period_s": natural_roll_period(
            vessel["beam_m"], vessel["gm_m"], inertia=rigid
        ),
        "natural_heave_period_s": heave_period_s,
        "natural_pitch_period_s": natural_pitch_period(
            vessel["lwl_m"],
            vessel["gml_m"],
            vessel["displacement_tonnes"],
            inertia=rigid,
        ),
        "encounter_frequency_rad_s": encounter,
        "simple_heave_rao": simple_heave_rao(
            abs(encounter), natural_heave_frequency, wave["damping_ratio"]
        ),
        "motion_sickness_incidence_pct": motion_sickness_incidence(
            wave["vertical_accel_rms_g"], wave["exposure_hours"]
        ),
        "significant_motion_m": significant_motion(
            wave["rao_values"], wave["spectrum_values"], wave["frequency_step_rad_s"]
        ),
    }
    if rigid is not None:
        result["gyradii_m"] = {
            "roll": rigid.roll,
            "pitch": rigid.pitch,
            "yaw": rigid.yaw,
        }
    return result


# #5415: supplied inputs the methods above do not read, named beside the result.
_PLATFORM_VESSEL_NOT_USED = {
    "waterplane_area_m2": "not used: GM = KB + I_wp / V - KG takes BM from "
    "waterplane_inertia_m4; the area is only checked to be positive",
}
_HULL_RESISTANCE_NOT_USED = {
    "cm": "not used: Cm is computed from midship_area_m2 / (beam_m x draft_m) "
    "and that value enters the Holtrop-Mennen resistance",
}


def _not_used(where: str, block: Any, reasons: dict[str, str]) -> list[dict[str, str]]:
    from digitalmodel.common.workflow_inputs import inputs_not_used

    return inputs_not_used(where, block, reasons)
