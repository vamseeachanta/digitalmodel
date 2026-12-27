"""Solver-neutral plain-skirt installation cases for generic normally consolidated clay.

OTRC 6/06B171 (June 2006), Fig. 3 supplies the generic strength profile.
Using that profile for both DSS and average tip strength is assumed. The
crane carries the full submerged weight throughout this screen. Water depth
is context only. No caisson installation builder exists in modular_generator.

Use write_suction_caisson_cases to write one YAML file per case. It refuses
any output path that already exists, so no earlier screen is replaced.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from dataclasses import asdict
from itertools import product
from pathlib import Path
from typing import Any

from digitalmodel.common.validate import in_range, positive

from .anchor_cases import AnchorCaseError, load_anchor_methods, write_case_specs
from .regional_soil_profiles import load_regional_soil_profiles
from .suction_caisson_installation import NC_HEAVE_RANGE, suction_caisson_installation

_PROFILE = "gom_generic_nc_clay"
_DIMENSIONS = ("diameter_m", "wall_thickness_m", "skirt_length_m")


def _axis(name: str, values: Sequence) -> Sequence:
    if not isinstance(values, (list, tuple)) or not values:
        raise ValueError(f"{name} must be a non-empty list or tuple")
    return values


def _geometry(row: Mapping[str, float]) -> dict[str, float]:
    if not isinstance(row, Mapping) or set(row) != set(_DIMENSIONS):
        raise ValueError(f"each caisson row needs exactly {_DIMENSIONS}")
    geometry = {key: positive(key, row[key]) for key in _DIMENSIONS}
    d = geometry["diameter_m"]
    if not 0 < d - 2 * geometry["wall_thickness_m"] < d:
        raise ValueError("wall_thickness_m must leave distinct positive inner and outer diameters")
    return geometry


def _screen(geometry: dict[str, float], soil: dict[str, Any], load: dict[str, float]) -> dict:
    """DNV-RP-E303 (October 2005), Appendix A, A-1 to A-3 and A2.4."""
    try:
        result = asdict(suction_caisson_installation(
            diameter_m=geometry["diameter_m"],
            wall_thickness_m=geometry["wall_thickness_m"],
            su_dss_avg_kpa=soil["su_dss_avg_kpa"],
            su_tip_avg_kpa=soil["su_tip_avg_kpa"],
            submerged_unit_weight_kn_m3=soil["submerged_unit_weight_kn_m3"],
            **load,
        ))
    except ArithmeticError as exc:
        raise ValueError("caisson geometry or load outside numerical range") from exc

    # With zero effective weight all forces, pressures and heave are positive.
    # Reject overflow and underflow before comparing either limit.
    result.pop("within_allowable")
    for name, value in result.items():
        if name != "reference":
            positive(name, value)
    margin = result["allowable_underpressure_kpa"] - result["required_underpressure_kpa"]
    clearance = geometry["skirt_length_m"] - load["penetration_m"] - result["plug_heave_m"]
    # Never round a small exceedance into the engine's equality tolerance.
    result.update(
        pressure_margin_kpa=margin,
        plug_clearance_m=clearance,
        pressure_limit_exceeded=margin < 0,
        plug_reaches_lid=clearance <= 0,
        installation_status="screen failed" if margin < 0 or clearance <= 0 else "not established",
    )
    return result


def suction_caisson_case_matrix(
    caissons: Sequence[Mapping[str, float]],
    penetrations_m: Sequence[float],
    alphas: Sequence[float],
    *,
    water_depth_m: float,
    submerged_unit_weight_kn_m3: float,
    nc_tip: float,
    nc_heave: float,
) -> list[dict[str, Any]]:
    """Expand plain skirts × penetrations × adhesion factors into YAML-ready cases.

    Each axis is a non-empty list or tuple with distinct entries. Each row
    gives diameter_m, wall_thickness_m and skirt_length_m, all positive with
    2t < D. Penetration is in (0, skirt length], alpha in (0, 1], nc_heave
    in [6.2, 9]. Other inputs are positive. The lid must be submerged.
    A non-negative pressure margin and positive plug clearance leave the
    remaining installation checks open.
    """
    try:
        skirts = [_geometry(row) for row in _axis("caissons", caissons)]
        depths = [positive("penetrations_m", z) for z in _axis("penetrations_m", penetrations_m)]
        factors = [in_range("alphas", a, 0, 1, low_inclusive=False)
                   for a in _axis("alphas", alphas)]
        water = positive("water_depth_m", water_depth_m)
        gamma = positive("submerged_unit_weight_kn_m3", submerged_unit_weight_kn_m3)
        tip = positive("nc_tip", nc_tip)
        heave = in_range("nc_heave", nc_heave, *NC_HEAVE_RANGE)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc

    profile = load_regional_soil_profiles().profiles[_PROFILE]
    intercept = profile.values["su_mudline_kpa"]
    gradient = profile.values["su_gradient_kpa_per_m"]
    s0 = positive("su_mudline_kpa", intercept.value)
    k = positive("su_gradient_kpa_per_m", gradient.value)
    method = load_anchor_methods()["suction_caisson_installation"]
    cases = []
    seen = set()
    for geometry, z, alpha in product(skirts, depths, factors):
        length = geometry["skirt_length_m"]
        if z > length:
            raise ValueError("penetrations_m cannot exceed skirt_length_m")
        if water <= length - z:
            raise ValueError("water_depth_m must submerge the lid at each penetration")
        # Every independent input enters the identity, so two different
        # screens never share a file name. Float str() is a round-trip repr.
        case_id = (f"caisson-d{geometry['diameter_m']}-t{geometry['wall_thickness_m']}"
                   f"-l{length}-z{z}-a{alpha}-w{water}-g{gamma}-nt{tip}-nh{heave}")
        if case_id in seen:
            raise ValueError(f"duplicate case_id {case_id}")
        seen.add(case_id)
        soil = {
            "profile_id": profile.id,
            "source": "OTRC 6/06B171 (June 2006), Fig. 3",
            "su_mudline_kpa": intercept.as_dict(),
            "su_gradient_kpa_per_m": gradient.as_dict(),
            "su_dss_avg_kpa": s0 + k * z / 2,
            "su_tip_avg_kpa": s0 + k * z,
            "submerged_unit_weight_kn_m3": gamma,
            "not_established": dict(profile.gaps),
        }
        load = dict(penetration_m=z, alpha=alpha, nc_tip=tip, nc_heave=heave,
                    submerged_weight_kn=0.0, self_weight_penetration_m=0.0)
        cases.append({
            "case_id": case_id,
            "geometry": geometry.copy(),
            "materials": {"skirt": "assumed rigid", "wall_strength": "not established"},
            "environment": {"water_depth_m": water},
            "soil": soil,
            "load_case": load,
            "method": {key: method[key] for key in ("source_id", "locator", "implementation")},
            "assumptions": [
                "Geometry, water depth, submerged unit weight and installation factors assumed.",
                "Generic linear strength assumed for both DSS and tip down to the target depth.",
                "Full crane support assumed. Lid at skirt top assumed.",
            ],
            "result": _screen(geometry, soil, load),
            "gaps": ["Cavitation, wall buckling, stops and holding capacity not evaluated.",
                     "Published installation pressure for this geometry not established."],
            "notice": "Screening result. Verify with a qualified engineer before use.",
        })
    return cases


def write_suction_caisson_cases(cases: Sequence[Mapping[str, Any]],
                                directory: str | Path) -> list[Path]:
    """Write one ``<case_id>.yml`` per case without replacing any file.

    Accepted input: ``cases`` as for anchor_cases.write_case_specs (a list or
    tuple of mappings with distinct file-name case_ids); ``directory`` a str
    or Path. Every target is checked before any file is written. A target
    that already exists, compared case-insensitively as some file systems
    do, is refused, so a refused call writes nothing and keeps earlier
    screens intact.
    """
    if not isinstance(directory, (str, Path)) or isinstance(directory, bool):
        raise AnchorCaseError(f"directory must be a str or Path, got {directory!r}")
    folder = Path(directory)
    if isinstance(cases, (list, tuple)) and folder.is_dir():
        existing = {entry.name.casefold() for entry in folder.iterdir()}
        for case in cases:
            case_id = case.get("case_id") if isinstance(case, Mapping) else None
            if isinstance(case_id, str) and f"{case_id}.yml".casefold() in existing:
                raise AnchorCaseError(
                    f"{folder / (case_id + '.yml')} already exists; "
                    "write to an empty directory so no earlier case is replaced")
    return write_case_specs(cases, folder)
