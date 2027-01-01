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
cut into slices of at most ``slice_m``; every slice takes the friction at its
mid-depth, and the end bearing is evaluated separately at the tip depth L
(sigma'v(L), Su(L)). Mid-depth friction integrates a linear friction profile
exactly. Sand slices split at the Table 1 friction limit. Clay friction
can still vary nonlinearly with depth under the alpha law.
``slice_m`` is therefore bounded by a tenth of the shortest
penetration (at least ten slices per pile and per penetrated clay layer); that bound is a choice of this
module, not a clause of the standard. Water depth is carried for the solver but does not enter
the capacity, which depends on effective stress only.

Tension (``load_direction="tension"``): the static axial pullout capacity is
taken as Qf, the total shaft friction of the same profile, with no end bearing.
The pullout clause of API RP 2A-WSD 21st ed. states that the pullout capacity
should not exceed Qf, so the value is the upper bound of that clause. Its
locator is assumed: no licensed copy was read, and Sec. 6.4.1 (cited here
before, #7427 after-merge read) is the compression clause, Eq. 6.4.1-1
Qd = Qf + Qp. The unit friction is the compression value. For sand, the wording
"K = 0.8 for both tension and compression of open-ended unplugged pipe piles"
is assumed to come from the December 2000 text of Sec. 6.4.3, before
Supplement 3 (October 2007), whose Table 6.4.3-1 beta values this module uses;
whether the supplement keeps that wording is not established. Not established:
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
from copy import deepcopy
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.data_systems.engineering_databases import load_pile_axial_capacity
from digitalmodel.geotechnical.pile_axial_cpt import SOURCE as UNIFIED_CPT_SOURCE
from digitalmodel.geotechnical.pile_axial_cpt import unified_axial_capacity
from digitalmodel.geotechnical.piles import (
    TIP_CONDITIONS,
    SandDesignParameters,
    axial_capacity,
    end_bearing_clay,
    end_bearing_sand,
    tip_resistance,
)

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "pile_axial_capacity"

# Top-level keys of every case spec.
CASE_SCHEMA = ("case_id", "geometry", "material", "environment", "soil", "load_case", "method")

LOAD_DIRECTIONS = ("compression", "tension")

# Coarsest slice: this fraction of the penetration (at least ten slices per pile).
MAX_SLICE_FRACTION = 0.1

API_METHOD = "API RP 2GEO (2011) Sec. 8.1.2 to 8.1.4"

TENSION_SOURCE = ("API RP 2A-WSD 21st ed., pullout clause (locator assumed, not read "
                  "from a licensed copy): pullout capacity not above Qf, the total skin "
                  "friction; K = 0.8 in tension and compression for open-ended unplugged "
                  "piles: wording assumed from the December 2000 text, before Supplement 3 "
                  "(October 2007)")
TENSION_GAPS = (
    "API RP 2A-WSD 21st ed. pullout clause locator and the edition of the K = 0.8 "
    "wording: assumed, not read from a licensed copy",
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


def _text(name: str, value: Any) -> str:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} must be non-empty text, got {value!r}")
    return value


def _check_layer(layer: dict[str, Any], *, su_keys: tuple[str, str]) -> None:
    if layer.get("type") == "sand":
        if "relative_density" not in layer:
            raise ValueError("sand profile needs relative_density")
        _text("relative_density", layer["relative_density"])
        _text("soil", layer.get("soil", "sand"))
    elif layer.get("type") == "clay":
        for key in su_keys:
            if key not in layer:
                raise ValueError(f"clay profile needs finite non-negative {key!r}")
            validate.non_negative(key, layer[key])
    else:
        raise ValueError(f"soil type must be 'sand' or 'clay', got {layer.get('type')!r}")


def _number_list(name: str, values: Any) -> list[float]:
    """A 1-D column of finite non-negative reals, read by ``validate.non_negative_values``."""
    array = validate.non_negative_values(name, values)
    if array.ndim != 1:
        raise ValueError(f"{name} must be a list of numbers")
    return [float(v) for v in array]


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
        validate.positive("submerged_unit_weight_kn_m3", profile["submerged_unit_weight_kn_m3"])


def _check_profile(profile: dict[str, Any]) -> None:
    if not isinstance(profile, dict):
        raise ValueError(f"soil profile must be a mapping, got {type(profile).__name__}")
    for key in ("name", "status", "basis", "type"):
        if key not in profile:
            raise ValueError(f"soil profile needs {key!r}")
    _text("name", profile["name"])
    if profile["type"] == "cpt":
        _check_cpt_profile(profile)
        return
    if profile["type"] == "layered":
        layers = profile.get("layers")
        if not isinstance(layers, list) or not layers:
            raise ValueError("layered profile needs a non-empty list of layers")
        for layer in layers:
            if not isinstance(layer, dict):
                raise ValueError(f"layer must be a mapping, got {type(layer).__name__}")
            for key in ("thickness_m", "submerged_unit_weight_kn_m3"):
                if key not in layer:
                    raise ValueError(f"layer needs {key!r}")
                validate.positive(key, layer[key])
            _check_layer(layer, su_keys=("su_top_kpa", "su_gradient_kpa_per_m"))
        return
    if "submerged_unit_weight_kn_m3" not in profile:
        raise ValueError("soil profile needs 'submerged_unit_weight_kn_m3'")
    validate.positive("submerged_unit_weight_kn_m3", profile["submerged_unit_weight_kn_m3"])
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

    Accepted input domain (checked with :mod:`digitalmodel.common.validate`):
        water_depths_m, diameters_m, penetrations_m: non-empty 1-D lists,
            tuples or arrays of finite reals > 0 (Python or NumPy integers and
            floats). Booleans, NaN, infinity, None, masked entries, time and
            complex values and text are refused.
        soil_profiles: non-empty list of profile mappings (see the module
            docstring); unit weights and thicknesses finite > 0, Su terms and
            CPT columns finite >= 0, names and sand classes non-empty text.
        wall_thickness_ratio: None, or a finite real in the open interval (0, 0.5).
        tip_condition: None, or one of ``piles.TIP_CONDITIONS``.
        slice_m: finite real in (0, MAX_SLICE_FRACTION x the shortest
            penetration]; with mid-depth friction a coarser slice over-reads the
            shaft (#7332 after-merge read: slice = L doubled it under the old
            tip-slice convention).
        load_direction: one of ``LOAD_DIRECTIONS``.
    Case IDs must be unique; ranges whose values print alike (``:g``) or two
    profiles with one name are refused.

    Returns:
        One dict per combination, in the order water depth, diameter,
        penetration, profile; keys as in ``CASE_SCHEMA``.
        Layered cases retain the original float16 or float32 penetration
        precision in geometry so shaft and toe use the same interface.
    """
    if load_direction not in LOAD_DIRECTIONS:
        raise ValueError(f"load_direction must be one of {LOAD_DIRECTIONS}, not {load_direction!r}")
    if wall_thickness_ratio is not None and tip_condition is not None:
        raise ValueError("give exactly one of wall_thickness_ratio or tip_condition")
    if load_direction == "compression" and wall_thickness_ratio is None and tip_condition is None:
        raise ValueError("give exactly one of wall_thickness_ratio or tip_condition")
    if tip_condition is not None and (not isinstance(tip_condition, str)
                                      or tip_condition not in TIP_CONDITIONS):
        raise ValueError(f"tip_condition must be one of {TIP_CONDITIONS}, got {tip_condition!r}")
    if wall_thickness_ratio is not None:
        wall_thickness_ratio = validate.in_range(
            "wall_thickness_ratio", wall_thickness_ratio, 0.0, 0.5,
            low_inclusive=False, high_inclusive=False)
    ranges = []
    for name, values in (("water_depths_m", water_depths_m), ("diameters_m", diameters_m),
                         ("penetrations_m", penetrations_m)):
        array = validate.finite_values(name, values)
        if array.ndim != 1 or array.size == 0:
            raise ValueError(f"{name} must be a non-empty list of numbers")
        ranges.append([validate.positive(name, value) for value in array])
    depths, diameters, penetrations = ranges
    slice_m = validate.in_range("slice_m", slice_m, 0.0, MAX_SLICE_FRACTION * min(penetrations),
                                low_inclusive=False)
    if not isinstance(soil_profiles, list) or not soil_profiles:
        raise ValueError("soil_profiles must be a non-empty list")
    for profile in soil_profiles:
        _check_profile(profile)
        if profile["type"] == "cpt" and wall_thickness_ratio is None and tip_condition != "closed":
            raise ValueError("a CPT profile (Unified method) needs wall_thickness_ratio or "
                             "tip_condition='closed'; the inner diameter sets Are")

    cases = []
    for depth, diameter, (penetration, raw), profile in itertools.product(
            depths, diameters, zip(penetrations, penetrations_m, strict=True), soil_profiles):
        wall = None if wall_thickness_ratio is None else wall_thickness_ratio * diameter
        suffix = "-tension" if load_direction == "tension" else ""
        geometry = {"outer_diameter_m": diameter, "wall_thickness_m": wall,
                    "penetration_m": penetration, "tip_condition": tip_condition}
        dtype = np.asarray(raw).dtype
        if profile["type"] == "layered" and dtype.kind == "f" and dtype.itemsize < 8:
            geometry["penetration_dtype"] = dtype.name
        cases.append({
            "case_id": (f"wd{depth:g}-d{diameter:g}-l{penetration:g}-{profile['name']}{suffix}"),
            "geometry": geometry,
            "material": {"type": "steel pipe pile"},
            "environment": {"water_depth_m": depth},
            "soil": {**deepcopy(profile), "slice_m": slice_m},
            "load_case": {"type": f"static_axial_{load_direction}"},
            "method": UNIFIED_CPT_SOURCE if profile["type"] == "cpt" else API_METHOD,
        })
    ids = [case["case_id"] for case in cases]
    if len(set(ids)) != len(ids):
        duplicate = next(i for i in ids if ids.count(i) > 1)
        raise ValueError(f"case_id {duplicate!r} is not unique: two range values print alike "
                         "(6 significant figures) or two profiles share a name")
    return cases


def _strata(soil: dict[str, Any], geometry: dict[str, Any]) -> list[dict[str, Any]]:
    """Return strata for a checked sand, clay or layered profile and positive length.

    Thicknesses and unit weights are finite positive reals. Clay strengths
    and gradients are finite and nonnegative. An interface within the input
    rounding bound of the tip belongs to the layer above it. Penetration
    is a positive finite real, optionally recorded as float16 or float32.
    """
    length = validate.positive("penetration_m", geometry["penetration_m"])
    _check_profile(soil)
    if soil["type"] != "layered":
        return [{"type": soil["type"], "top_m": 0.0, "bottom_m": math.inf,
                 "gamma": soil["submerged_unit_weight_kn_m3"],
                 "su_top_kpa": soil.get("su_mudline_kpa"),
                 "su_gradient_kpa_per_m": soil.get("su_gradient_kpa_per_m"),
                 "relative_density": soil.get("relative_density"),
                 "soil": soil.get("soil", "sand")}]
    strata, top = [], 0.0
    thicknesses = []
    # Each reduced-precision operand can round in the opposite direction
    # to the others. Account for half a step at each original precision.
    rounding_bound = 0.0
    if "penetration_dtype" in geometry:
        precision = _text("penetration_dtype", geometry["penetration_dtype"])
        if precision not in ("float16", "float32"):
            raise ValueError("penetration_dtype must be float16 or float32")
        info = np.finfo(precision)
        exponent = max(math.frexp(length)[1] - 1, info.minexp)
        rounding_bound = math.ldexp(0.5, exponent - info.nmant)
    for layer in soil["layers"]:
        raw = layer["thickness_m"]
        thicknesses.append(float(raw))  # validated by _check_profile
        bottom = math.fsum(thicknesses)
        # fsum cannot recover precision already lost on input. Allow half
        # a step per stored thickness, keeping the existing 1 nm tolerance.
        dtype = np.asarray(raw).dtype
        if dtype.kind == "f" and dtype.itemsize < 8:
            info = np.finfo(dtype)
            exponent = max(math.frexp(float(raw))[1] - 1, info.minexp)
            rounding_bound += math.ldexp(0.5, exponent - info.nmant)
        if math.isclose(bottom, length, rel_tol=0.0, abs_tol=max(1e-9, rounding_bound)):
            bottom = length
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


def _slice_length(case: dict[str, Any]) -> tuple[float, float]:
    """Penetration and slice of a case, checked as ``expand_cases`` checks them."""
    length = validate.positive("penetration_m", case["geometry"]["penetration_m"])
    slice_m = validate.in_range("slice_m", case["soil"]["slice_m"], 0.0,
                                MAX_SLICE_FRACTION * length, low_inclusive=False)
    return length, slice_m


def _layers(case: dict[str, Any], directory: str | Path) -> list[dict[str, Any]]:
    """Mid-depth shaft slices for an expand_cases spec and sand catalogue path.

    Penetration and slice length are finite and positive. The slice limit
    and the profile domain are the same as in expand_cases.
    """
    soil = case["soil"]
    length, slice_m = _slice_length(case)
    strata = _strata(soil, case["geometry"])
    if strata[-1]["bottom_m"] < length - 1e-9:
        raise ValueError(f"layered profile does not reach the pile tip ({strata[-1]['bottom_m']:g} m "
                         f"< {length:g} m); soil below is not established")
    layers = []
    for stratum in strata:
        top, bottom = stratum["top_m"], min(stratum["bottom_m"], length)
        if bottom <= top:
            break
        sand = None
        cap_depth = math.inf
        if stratum["type"] == "sand":
            sand = sand_parameters_from_catalogue(stratum["relative_density"], stratum["soil"],
                                                  directory)
            if sand.beta > 0:
                cap_stress = sand.limiting_friction_kpa / sand.beta
                cap_depth = top + (cap_stress - _sigma_v(strata, top)) / stratum["gamma"]
        count = max(1, math.ceil((bottom - top) / slice_m - 1e-9))
        if stratum["type"] == "clay":
            count = max(10, count)
        thickness = (bottom - top) / count
        for index in range(count):
            z_mid = top + (index + 0.5) * thickness
            dz = thickness
            if top + index * thickness < cap_depth < top + (index + 1) * thickness:
                start = top + index * thickness
                end = top + (index + 1) * thickness
                # Each side of the cap is linear, so both midpoints are exact.
                layers.append({"type": "sand", "thickness_m": cap_depth - start,
                               "sigma_v_kpa": _sigma_v(strata, (start + cap_depth) / 2),
                               "sand_parameters": sand})
                dz = end - cap_depth
                z_mid = (cap_depth + end) / 2
            layer = {"type": stratum["type"], "thickness_m": dz,
                     "sigma_v_kpa": _sigma_v(strata, z_mid)}
            if sand is not None:
                layer["sand_parameters"] = sand
            else:
                layer["su_kpa"] = _su(stratum, z_mid)
            layers.append(layer)
    return layers


def _tip_unit_bearing(case: dict[str, Any], directory: str | Path) -> float:
    """Unit end bearing (kPa) at L per Sec. 8.1.3, Eq. 20 or Sec. 8.1.4, Eq. 22.

    Accept an expand_cases soil profile, finite positive penetration and
    a path to the sand catalogue.
    """
    length = validate.positive("penetration_m", case["geometry"]["penetration_m"])
    strata = _strata(case["soil"], case["geometry"])
    # The tip stratum is the deepest one that starts above the tip.
    stratum = [s for s in strata if s["top_m"] < length][-1]
    if stratum["type"] == "clay":
        return end_bearing_clay(_su(stratum, length)).unit_bearing_kpa
    sand = sand_parameters_from_catalogue(stratum["relative_density"], stratum["soil"], directory)
    return end_bearing_sand(_sigma_v(strata, length), sand).unit_bearing_kpa


def _evaluate_cpt_case(case: dict[str, Any], direction: str) -> dict[str, Any]:
    """Unified CPT-based capacity of a ``type: cpt`` case (Lehane et al. 2020)."""
    geometry, soil = case["geometry"], case["soil"]
    _slice_length(case)
    diameter = validate.positive("outer_diameter_m", geometry["outer_diameter_m"])
    wall = geometry["wall_thickness_m"]
    if wall is not None:
        if geometry["tip_condition"] is not None:
            raise ValueError("a CPT case cannot specify both wall_thickness_m and tip_condition")
        wall = validate.in_range("wall_thickness_m", wall, 0.0, diameter / 2,
                                 low_inclusive=False, high_inclusive=False)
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
    capacity, with zero end bearing (API RP 2A-WSD 21st ed., pullout clause,
    locator assumed), and
    lists its gaps under ``not_established``.

    The shaft friction is the sum over mid-depth slices (:func:`_layers`); the
    end bearing is evaluated at the tip depth and passed to
    :func:`piles.tip_resistance` (#7332 after-merge read), not read from the
    last slice. Accepted input domain: a spec from :func:`expand_cases`; its
    profile, penetration and slice are checked again here with the same rules.
    """
    if not isinstance(case, dict):
        raise ValueError(f"case must be a mapping, got {type(case).__name__}")
    for key in CASE_SCHEMA:
        if key not in case:
            raise ValueError(f"case spec has no {key!r}")
    _check_profile(case["soil"])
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
    diameter = validate.positive("outer_diameter_m", geometry["outer_diameter_m"])
    if wall is not None:
        wall = validate.positive("wall_thickness_m", wall)
    # axial_capacity sums the slice friction; the end bearing it reads from the
    # last (mid-depth) slice is not used. The tip is evaluated at depth L below.
    result = axial_capacity(
        pile_diameter_m=diameter,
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
    end_bearing_kn, tip_basis = tip_resistance(
        _tip_unit_bearing(case, catalogue_directory), diameter, result.skin_friction_kn,
        wall, tip_condition)
    return {
        "case_id": case["case_id"],
        "load_direction": "compression",
        "total_capacity_kn": result.skin_friction_kn + end_bearing_kn,
        "skin_friction_kn": result.skin_friction_kn,
        "end_bearing_kn": end_bearing_kn,
        "tip_basis": tip_basis,
        "sources": sources,
        "method": case["method"],
    }
