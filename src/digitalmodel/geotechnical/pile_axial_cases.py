# ABOUTME: Solver-neutral pile axial capacity case specs from parameter ranges (#7316).
# ABOUTME: Expands diameter x penetration x water depth x soil profile; evaluates by API RP 2GEO.
"""Pile axial capacity case generator, API RP 2GEO main text method.

``expand_cases`` turns parameter ranges and soil profiles into solver-neutral
case specs (geometry, material, environment, soil, load case). ``evaluate_case``
computes the static axial compressive capacity of one spec with
:func:`digitalmodel.geotechnical.piles.axial_capacity`, the sand values coming
from the cited catalogue ``data/pile_axial_capacity`` (API RP 2GEO (2011)
Sec. 8.1.4, Table 1).

Soil profiles are supplied by the caller. A profile is uniform in type: sand
with one Table 1 density class, or clay with Su = su_mudline + gradient * z.
Effective vertical stress is the submerged unit weight times depth. The pile is
cut into slices; each slice takes the friction at its mid-depth, except the
last, which carries the tip values (the convention of ``axial_capacity``). Water depth is carried for the solver but does not enter
the capacity, which depends on effective stress only.

Not covered here (see #7316): CPT-based methods (ICP-05, UWA-05, Fugro-05,
NGI-05), t-z and Q-z curves, tension capacity, layered profiles from the
geotechnical database and benchmark piles.
"""

from __future__ import annotations

import itertools
import math
from pathlib import Path
from typing import Any

from digitalmodel.data_systems.engineering_databases import load_pile_axial_capacity
from digitalmodel.geotechnical.piles import SandDesignParameters, axial_capacity

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "pile_axial_capacity"

# Top-level keys of every case spec.
CASE_SCHEMA = ("case_id", "geometry", "material", "environment", "soil", "load_case", "method")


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


def _check_profile(profile: dict[str, Any]) -> None:
    for key in ("name", "status", "basis", "type", "submerged_unit_weight_kn_m3"):
        if key not in profile:
            raise ValueError(f"soil profile needs {key!r}")
    _positive_list("submerged_unit_weight_kn_m3", [profile["submerged_unit_weight_kn_m3"]])
    if profile["type"] == "sand":
        if "relative_density" not in profile:
            raise ValueError("sand profile needs relative_density")
    elif profile["type"] == "clay":
        for key in ("su_mudline_kpa", "su_gradient_kpa_per_m"):
            value = profile.get(key)
            if isinstance(value, bool) or not isinstance(value, (int, float)) \
                    or not math.isfinite(value) or value < 0:
                raise ValueError(f"clay profile needs finite non-negative {key!r}")
    else:
        raise ValueError(f"soil profile type must be 'sand' or 'clay', got {profile['type']!r}")


def expand_cases(
    *,
    water_depths_m: Any,
    diameters_m: Any,
    penetrations_m: Any,
    soil_profiles: list[dict[str, Any]],
    wall_thickness_ratio: float | None = None,
    tip_condition: str | None = None,
    slice_m: float = 1.0,
) -> list[dict[str, Any]]:
    """Expand ranges into solver-neutral static axial case specs.

    Give exactly one tip basis: ``wall_thickness_ratio`` (t/D, the plugged and
    unplugged comparison of API RP 2GEO Sec. 8.1.2 is made) or ``tip_condition``
    ("closed", "plugged" or "open_lower_bound").

    Returns:
        One dict per combination, in the order water depth, diameter,
        penetration, profile; keys as in ``CASE_SCHEMA``.
    """
    if (wall_thickness_ratio is None) == (tip_condition is None):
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

    cases = []
    for depth, diameter, penetration, profile in itertools.product(
            depths, diameters, penetrations, soil_profiles):
        wall = None if wall_thickness_ratio is None else wall_thickness_ratio * diameter
        cases.append({
            "case_id": (f"wd{depth:g}-d{diameter:g}-l{penetration:g}-{profile['name']}"),
            "geometry": {"outer_diameter_m": diameter, "wall_thickness_m": wall,
                         "penetration_m": penetration, "tip_condition": tip_condition},
            "material": {"type": "steel pipe pile"},
            "environment": {"water_depth_m": depth},
            "soil": {**profile, "slice_m": slice_m},
            "load_case": {"type": "static_axial_compression"},
            "method": "API RP 2GEO (2011) Sec. 8.1.2 to 8.1.4",
        })
    return cases


def _layers(case: dict[str, Any], directory: str | Path) -> list[dict[str, Any]]:
    soil = case["soil"]
    length = case["geometry"]["penetration_m"]
    count = max(1, math.ceil(length / soil["slice_m"] - 1e-9))
    thickness = length / count
    gamma = soil["submerged_unit_weight_kn_m3"]
    sand = None
    if soil["type"] == "sand":
        sand = sand_parameters_from_catalogue(soil["relative_density"], soil.get("soil", "sand"),
                                              directory)
    layers = []
    for index in range(count):
        z_mid = (index + 0.5) * thickness
        layer = {"type": soil["type"], "thickness_m": thickness, "sigma_v_kpa": gamma * z_mid}
        if sand is not None:
            layer["sand_parameters"] = sand
        else:
            layer["su_kpa"] = soil["su_mudline_kpa"] + soil["su_gradient_kpa_per_m"] * z_mid
        layers.append(layer)
    # axial_capacity takes the end bearing from the last layer, so that layer
    # carries the tip values (Sec. 8.1.3, Eq. 20; Sec. 8.1.4, Eq. 22). Its friction
    # then uses the tip values too: at most half a slice of extra depth.
    tip = layers[-1]
    tip["sigma_v_kpa"] = gamma * length
    if sand is None:
        tip["su_kpa"] = soil["su_mudline_kpa"] + soil["su_gradient_kpa_per_m"] * length
    return layers


def evaluate_case(
    case: dict[str, Any], catalogue_directory: str | Path = DEFAULT_CATALOGUE
) -> dict[str, Any]:
    """Static axial compressive capacity (kN) of one case spec."""
    geometry = case["geometry"]
    result = axial_capacity(
        pile_diameter_m=geometry["outer_diameter_m"],
        pile_length_m=geometry["penetration_m"],
        layers=_layers(case, catalogue_directory),
        wall_thickness_m=geometry["wall_thickness_m"],
        tip_condition=geometry["tip_condition"],
    )
    return {
        "case_id": case["case_id"],
        "total_capacity_kn": result.total_capacity_kn,
        "skin_friction_kn": result.skin_friction_kn,
        "end_bearing_kn": result.end_bearing_kn,
        "tip_basis": result.tip_condition,
        "sources": result.sand_sources or ["API RP 2GEO (2011) Sec. 8.1.3, Eq. 17, 18 and 20"],
        "method": case["method"],
    }
