# ABOUTME: Solver-neutral pile axial capacity case specs from parameter ranges (#7316).
# ABOUTME: Expands diameter x penetration x water depth x soil profile; evaluates by API RP 2GEO.
"""Pile axial capacity case generator, API RP 2GEO main text method.

``expand_cases`` turns parameter ranges and soil profiles into solver-neutral
case specs (geometry, material, environment, soil, load case). ``evaluate_case``
computes the static axial compressive capacity of one spec with
:func:`digitalmodel.geotechnical.piles.axial_capacity`, the sand values coming
from the cited catalogue ``data/pile_axial_capacity`` (API RP 2GEO (2011)
Sec. 8.1.4, Table 1).

Soil profiles are supplied by the caller. A uniform profile is sand with one
Table 1 density class, or clay with Su = su_mudline + gradient * z. A layered
profile (``type: layered``) lists strata from the mudline, each with its
thickness, submerged unit weight and either a Table 1 class or a clay law
Su = su_top + gradient * (z - z_top). Effective vertical stress is the
submerged unit weight integrated over depth. Slices never cross a stratum
boundary. No correction is made for a weaker stratum close below the tip:
that check is not established here, and profiles must reach the tip. The pile is
cut into slices; each slice takes the friction at its mid-depth, except the
last, which carries the tip values (the convention of ``axial_capacity``). Water depth is carried for the solver but does not enter
the capacity, which depends on effective stress only.

Tension (``load_direction="tension"``): the static axial pullout capacity is
taken as Qf, the total shaft friction of the same profile, with no end bearing.
API RP 2A-WSD 21st ed. Sec. 6.4.1 states that the pullout capacity should not
exceed Qf, so the value is the upper bound of that clause. The unit friction is
the compression value; for sand that follows Sec. 6.4.3, where K = 0.8 holds for
both tension and compression of open-ended unplugged pipe piles. Not established:
the matching API RP 2GEO (2011) clause locator, any reduction of unit friction in
tension, and the submerged pile and plug weight, which are not added.

Clay profiles resolved from the geotechnical database rows come from
:func:`digitalmodel.geotechnical.pile_axial_soil.pile_axial_soil_profile`.

A CPT profile (``type: cpt``) lists ``depth_m`` from the mudline, ``qc_kpa``
and either ``sigma_v_kpa`` or one ``submerged_unit_weight_kn_m3`` (then
s_v = gamma' z). Its cases are evaluated by the Unified CPT-based method for
sand, :func:`digitalmodel.geotechnical.pile_axial_cpt.unified_axial_capacity`
(Lehane et al. 2020, Tables 4 and 5). That method needs the inner diameter, so
a CPT case takes ``wall_thickness_ratio`` (Di = D - 2 t) or
``tip_condition="closed"`` (Di = 0); "plugged" and "open_lower_bound" are API
RP 2GEO tip bases and are refused for it. Not covered here (see #7316):
ICP-05, UWA-05, Fugro-05 and NGI-05, filtered qp in layered sand, sand and
layered profiles from the database, and benchmark piles.
"""

from __future__ import annotations

import itertools
import math
from pathlib import Path
from typing import Any

from digitalmodel.data_systems.engineering_databases import load_pile_axial_capacity
from digitalmodel.geotechnical.pile_axial_cpt import SOURCE as UNIFIED_CPT_SOURCE
from digitalmodel.geotechnical.pile_axial_cpt import unified_axial_capacity
from digitalmodel.geotechnical.piles import SandDesignParameters, axial_capacity

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "pile_axial_capacity"

# Top-level keys of every case spec.
CASE_SCHEMA = ("case_id", "geometry", "material", "environment", "soil", "load_case", "method")

LOAD_DIRECTIONS = ("compression", "tension")

API_METHOD = "API RP 2GEO (2011) Sec. 8.1.2 to 8.1.4"

TENSION_SOURCE = ("API RP 2A-WSD 21st ed. Sec. 6.4.1 (pullout capacity not above Qf, "
                  "the total skin friction) and Sec. 6.4.3 (K = 0.8 in tension and compression)")
TENSION_GAPS = (
    "API RP 2GEO (2011) clause locator for the pullout limit: not established",
    "reduction of unit shaft friction in tension: not established, compression value used",
    "submerged pile weight and plug weight: not added to the pullout capacity",
)


def sand_parameters_from_catalogue(
    relative_density: str, soil: str = "sand", directory: str | Path = DEFAULT_CATALOGUE
) -> SandDesignParameters:
    """Return the Table 1 sand parameters of one row of the cited catalogue."""
    for row in load_pile_axial_capacity(directory):
        if row["relative_density"] == relative_density and row["soil"] == soil:
            citation = row["citation"]
            return SandDesignParameters(
                beta=row["beta"],
                limiting_friction_kpa=row["limiting_friction_kpa"],
                nq=row["nq"],
                limiting_bearing_kpa=row["limiting_bearing_kpa"],
                source=(f"{citation['catalogue_number']} ({citation['date'][:4]}) "
                        f"{citation['page']}, {citation['table']}, {relative_density} {soil}"),
            )
    raise ValueError(
        f"catalogue has no row for relative_density={relative_density!r}, soil={soil!r}; "
        "Table 1 gives no values for loose sand or silt (CPT-based methods: not established here)"
    )


def _positive_list(name: str, values: Any) -> list[float]:
    values = list(values)
    if not values:
        raise ValueError(f"{name} must not be empty")
    for value in values:
        if isinstance(value, bool) or not isinstance(value, (int, float)):
            raise ValueError(f"{name} values must be numbers")
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} values must be finite and positive")
    return [float(v) for v in values]


def _check_number(name: str, value: Any, *, positive: bool) -> None:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) \
            or (value <= 0 if positive else value < 0):
        kind = "positive" if positive else "non-negative"
        raise ValueError(f"{name} must be a finite {kind} number")


def _check_layer(layer: dict[str, Any], *, su_keys: tuple[str, str]) -> None:
    if layer.get("type") == "sand":
        if "relative_density" not in layer:
            raise ValueError("sand profile needs relative_density")
    elif layer.get("type") == "clay":
        for key in su_keys:
            if key not in layer:
                raise ValueError(f"clay profile needs finite non-negative {key!r}")
            _check_number(key, layer[key], positive=False)
    else:
        raise ValueError(f"soil type must be 'sand' or 'clay', got {layer.get('type')!r}")


def _number_list(name: str, values: Any) -> list[float]:
    if isinstance(values, (str, bytes, dict)) or not hasattr(values, "__iter__"):
        raise ValueError(f"{name} must be a list of numbers")
    values = list(values)
    for value in values:
        _check_number(name, value, positive=False)
    return [float(v) for v in values]


def _check_cpt_profile(profile: dict[str, Any]) -> None:
    for key in ("depth_m", "qc_kpa"):
        if key not in profile:
            raise ValueError(f"CPT profile needs {key!r}")
    depth = _number_list("depth_m", profile["depth_m"])
    if len(depth) < 2 or depth[0] != 0.0 or any(b <= a for a, b in zip(depth, depth[1:])):
        raise ValueError("CPT depth_m must start at 0 (the mudline) and strictly increase")
    if len(_number_list("qc_kpa", profile["qc_kpa"])) != len(depth):
        raise ValueError("CPT qc_kpa must have one value per depth")
    stress_keys = [k for k in ("sigma_v_kpa", "submerged_unit_weight_kn_m3") if k in profile]
    if len(stress_keys) != 1:
        raise ValueError("CPT profile needs exactly one of 'sigma_v_kpa' or "
                         "'submerged_unit_weight_kn_m3'")
    if stress_keys[0] == "sigma_v_kpa":
        if len(_number_list("sigma_v_kpa", profile["sigma_v_kpa"])) != len(depth):
            raise ValueError("CPT sigma_v_kpa must have one value per depth")
    else:
        _check_number("submerged_unit_weight_kn_m3", profile["submerged_unit_weight_kn_m3"],
                      positive=True)


def _check_profile(profile: dict[str, Any]) -> None:
    for key in ("name", "status", "basis", "type"):
        if key not in profile:
            raise ValueError(f"soil profile needs {key!r}")
    if profile["type"] == "cpt":
        _check_cpt_profile(profile)
        return
    if profile["type"] == "layered":
        layers = profile.get("layers")
        if not isinstance(layers, list) or not layers:
            raise ValueError("layered profile needs a non-empty list of layers")
        for layer in layers:
            for key in ("thickness_m", "submerged_unit_weight_kn_m3"):
                if key not in layer:
                    raise ValueError(f"layer needs {key!r}")
                _check_number(key, layer[key], positive=True)
            _check_layer(layer, su_keys=("su_top_kpa", "su_gradient_kpa_per_m"))
        return
    if "submerged_unit_weight_kn_m3" not in profile:
        raise ValueError("soil profile needs 'submerged_unit_weight_kn_m3'")
    _positive_list("submerged_unit_weight_kn_m3", [profile["submerged_unit_weight_kn_m3"]])
    _check_layer(profile, su_keys=("su_mudline_kpa", "su_gradient_kpa_per_m"))


def expand_cases(
    *,
    water_depths_m: Any,
    diameters_m: Any,
    penetrations_m: Any,
    soil_profiles: list[dict[str, Any]],
    wall_thickness_ratio: float | None = None,
    tip_condition: str | None = None,
    slice_m: float = 1.0,
    load_direction: str = "compression",
) -> list[dict[str, Any]]:
    """Expand ranges into solver-neutral static axial case specs.

    For compression give exactly one tip basis: ``wall_thickness_ratio`` (t/D,
    the plugged and unplugged comparison of API RP 2GEO Sec. 8.1.2 is made) or
    ``tip_condition`` ("closed", "plugged" or "open_lower_bound"). A tension
    case (``load_direction="tension"``) has no end bearing and needs no tip
    basis; one given is carried in the geometry.

    Returns:
        One dict per combination, in the order water depth, diameter,
        penetration, profile; keys as in ``CASE_SCHEMA``.
    """
    if load_direction not in LOAD_DIRECTIONS:
        raise ValueError(f"load_direction must be one of {LOAD_DIRECTIONS}, not {load_direction!r}")
    if wall_thickness_ratio is not None and tip_condition is not None:
        raise ValueError("give exactly one of wall_thickness_ratio or tip_condition")
    if load_direction == "compression" and wall_thickness_ratio is None and tip_condition is None:
        raise ValueError("give exactly one of wall_thickness_ratio or tip_condition")
    if wall_thickness_ratio is not None:
        (ratio,) = _positive_list("wall_thickness_ratio", [wall_thickness_ratio])
        if ratio >= 0.5:
            raise ValueError("wall_thickness_ratio must be less than 0.5")
    (slice_m,) = _positive_list("slice_m", [slice_m])
    depths = _positive_list("water_depths_m", water_depths_m)
    diameters = _positive_list("diameters_m", diameters_m)
    penetrations = _positive_list("penetrations_m", penetrations_m)
    if not soil_profiles:
        raise ValueError("soil_profiles must not be empty")
    for profile in soil_profiles:
        _check_profile(profile)
        if profile["type"] == "cpt" and wall_thickness_ratio is None and tip_condition != "closed":
            raise ValueError("a CPT profile (Unified method) needs wall_thickness_ratio or "
                             "tip_condition='closed'; the inner diameter sets Are")

    cases = []
    for depth, diameter, penetration, profile in itertools.product(
            depths, diameters, penetrations, soil_profiles):
        wall = None if wall_thickness_ratio is None else wall_thickness_ratio * diameter
        suffix = "-tension" if load_direction == "tension" else ""
        cases.append({
            "case_id": (f"wd{depth:g}-d{diameter:g}-l{penetration:g}-{profile['name']}{suffix}"),
            "geometry": {"outer_diameter_m": diameter, "wall_thickness_m": wall,
                         "penetration_m": penetration, "tip_condition": tip_condition},
            "material": {"type": "steel pipe pile"},
            "environment": {"water_depth_m": depth},
            "soil": {**profile, "slice_m": slice_m},
            "load_case": {"type": f"static_axial_{load_direction}"},
            "method": UNIFIED_CPT_SOURCE if profile["type"] == "cpt" else API_METHOD,
        })
    return cases


def _strata(soil: dict[str, Any]) -> list[dict[str, Any]]:
    """Soil as a list of strata from the mudline: top, bottom, gamma', su law."""
    if soil["type"] != "layered":
        return [{"type": soil["type"], "top_m": 0.0, "bottom_m": math.inf,
                 "gamma": soil["submerged_unit_weight_kn_m3"],
                 "su_top_kpa": soil.get("su_mudline_kpa"),
                 "su_gradient_kpa_per_m": soil.get("su_gradient_kpa_per_m"),
                 "relative_density": soil.get("relative_density"),
                 "soil": soil.get("soil", "sand")}]
    strata, top = [], 0.0
    for layer in soil["layers"]:
        bottom = top + layer["thickness_m"]
        strata.append({"type": layer["type"], "top_m": top, "bottom_m": bottom,
                       "gamma": layer["submerged_unit_weight_kn_m3"],
                       "su_top_kpa": layer.get("su_top_kpa"),
                       "su_gradient_kpa_per_m": layer.get("su_gradient_kpa_per_m"),
                       "relative_density": layer.get("relative_density"),
                       "soil": layer.get("soil", "sand")})
        top = bottom
    return strata


def _sigma_v(strata: list[dict[str, Any]], z: float) -> float:
    """Effective vertical stress: submerged unit weight integrated to depth z."""
    return math.fsum(s["gamma"] * (min(z, s["bottom_m"]) - s["top_m"])
                     for s in strata if s["top_m"] < z)


def _su(stratum: dict[str, Any], z: float) -> float:
    return stratum["su_top_kpa"] + stratum["su_gradient_kpa_per_m"] * (z - stratum["top_m"])


def _layers(case: dict[str, Any], directory: str | Path) -> list[dict[str, Any]]:
    soil = case["soil"]
    length = case["geometry"]["penetration_m"]
    strata = _strata(soil)
    if strata[-1]["bottom_m"] < length - 1e-9:
        raise ValueError(f"layered profile does not reach the pile tip ({strata[-1]['bottom_m']:g} m "
                         f"< {length:g} m); soil below is not established")
    layers = []
    for stratum in strata:
        top, bottom = stratum["top_m"], min(stratum["bottom_m"], length)
        if bottom <= top:
            break
        sand = None
        if stratum["type"] == "sand":
            sand = sand_parameters_from_catalogue(stratum["relative_density"], stratum["soil"],
                                                  directory)
        count = max(1, math.ceil((bottom - top) / soil["slice_m"] - 1e-9))
        thickness = (bottom - top) / count
        for index in range(count):
            z_mid = top + (index + 0.5) * thickness
            layer = {"type": stratum["type"], "thickness_m": thickness,
                     "sigma_v_kpa": _sigma_v(strata, z_mid)}
            if sand is not None:
                layer["sand_parameters"] = sand
            else:
                layer["su_kpa"] = _su(stratum, z_mid)
            layers.append(layer)
        tip_stratum = stratum
    # axial_capacity takes the end bearing from the last layer, so that layer
    # carries the tip values (Sec. 8.1.3, Eq. 20; Sec. 8.1.4, Eq. 22). Its friction
    # then uses the tip values too: at most half a slice of extra depth.
    tip = layers[-1]
    tip["sigma_v_kpa"] = _sigma_v(strata, length)
    if tip_stratum["type"] == "clay":
        tip["su_kpa"] = _su(tip_stratum, length)
    return layers


def _evaluate_cpt_case(case: dict[str, Any], direction: str) -> dict[str, Any]:
    """Unified CPT-based capacity of a ``type: cpt`` case (Lehane et al. 2020)."""
    geometry, soil = case["geometry"], case["soil"]
    _check_cpt_profile(soil)
    diameter, wall = geometry["outer_diameter_m"], geometry["wall_thickness_m"]
    if wall is not None:
        inner = diameter - 2.0 * wall
    elif geometry["tip_condition"] == "closed":
        inner = 0.0
    else:
        raise ValueError("a CPT case (Unified method) needs a wall thickness or a closed tip")
    depth = [float(z) for z in soil["depth_m"]]
    if "sigma_v_kpa" in soil:
        sigma_v = [float(s) for s in soil["sigma_v_kpa"]]
    else:
        sigma_v = [soil["submerged_unit_weight_kn_m3"] * z for z in depth]
    result = unified_axial_capacity(depth, soil["qc_kpa"], sigma_v, outer_diameter_m=diameter,
                                    inner_diameter_m=inner,
                                    penetration_m=geometry["penetration_m"],
                                    load_direction=direction)
    return {
        "case_id": case["case_id"],
        "load_direction": direction,
        "total_capacity_kn": result.total_kn,
        "skin_friction_kn": result.shaft_kn,
        "end_bearing_kn": result.base_kn,
        "tip_basis": f"inner diameter {inner:g} m, Are {result.effective_area_ratio:.6g}",
        "plug_length_ratio": result.plug_length_ratio,
        "effective_area_ratio": result.effective_area_ratio,
        "qp_kpa": result.qp_kpa,
        "sources": [result.source],
        "not_established": list(result.limits),
        "method": case["method"],
    }


def evaluate_case(
    case: dict[str, Any], catalogue_directory: str | Path = DEFAULT_CATALOGUE
) -> dict[str, Any]:
    """Static axial capacity (kN) of one case spec, in compression or tension.

    A ``static_axial_tension`` case returns the shaft friction Qf as its
    capacity, with zero end bearing (API RP 2A-WSD 21st ed. Sec. 6.4.1), and
    lists its gaps under ``not_established``.
    """
    geometry = case["geometry"]
    load_type = case["load_case"]["type"]
    if load_type not in {f"static_axial_{d}" for d in LOAD_DIRECTIONS}:
        raise ValueError(f"unknown load case type {load_type!r}")
    tension = load_type == "static_axial_tension"
    if case["soil"]["type"] == "cpt":
        return _evaluate_cpt_case(case, "tension" if tension else "compression")
    wall, tip_condition = geometry["wall_thickness_m"], geometry["tip_condition"]
    if tension and wall is None and tip_condition is None:
        # The shaft friction does not depend on the tip basis; the end bearing
        # that axial_capacity needs one for is discarded in tension.
        tip_condition = "closed"
    result = axial_capacity(
        pile_diameter_m=geometry["outer_diameter_m"],
        pile_length_m=geometry["penetration_m"],
        layers=_layers(case, catalogue_directory),
        wall_thickness_m=wall,
        tip_condition=tip_condition,
    )
    sources = result.sand_sources or ["API RP 2GEO (2011) Sec. 8.1.3, Eq. 17, 18 and 20"]
    if tension:
        return {
            "case_id": case["case_id"],
            "load_direction": "tension",
            "total_capacity_kn": result.skin_friction_kn,
            "skin_friction_kn": result.skin_friction_kn,
            "end_bearing_kn": 0.0,
            "tip_basis": "none (tension: no end bearing)",
            "sources": [*sources, TENSION_SOURCE],
            "not_established": list(TENSION_GAPS),
            "method": case["method"],
        }
    return {
        "case_id": case["case_id"],
        "load_direction": "compression",
        "total_capacity_kn": result.total_capacity_kn,
        "skin_friction_kn": result.skin_friction_kn,
        "end_bearing_kn": result.end_bearing_kn,
        "tip_basis": result.tip_condition,
        "sources": sources,
        "method": case["method"],
    }
