# ABOUTME: Solver-neutral dynamic power cable case specs from the cited catalogue (#7296).
# ABOUTME: Expands COREWIND D3.1 66 kV property sets x water depth x horizontal tension.
"""Dynamic power cable case generator, free-hanging catenary screen.

``dynamic_cable_sets`` reads the two indicative 66 kV dynamic three-core
cable property sets of ``data/cross_sections/power_cable_source_catalogue.yaml``
(COREWIND D3.1, 2020, Table 3.3-2, p. 27) after validating the catalogue
against its JSON Schema. ``expand_cases`` turns the sets and parameter ranges
(water depth, horizontal tension at touchdown) into solver-neutral case specs
(geometry, material, environment, soil, load case, criteria). ``evaluate_case``
screens one spec with the closed-form inextensible catenary of
:meth:`SimplifiedCatenarySolver.solve_from_force`, touchdown horizontal:
top tension T = H + w d, suspended length s = sqrt(d (d + 2 H / w)).

The top tension is compared with the source's terminated axial working load
limit. That ratio compares with a supplied limit; it is not a code criterion.

Not established in this slice (see #7296): bending stiffness and minimum
bend radius (no value was read for any family, catalogue ``limits``); lazy-wave
buoyancy modules and bend stiffeners; umbilical cross-sections; current, wave
and vessel-motion loads; axial elasticity (the stored EA is not used); the
seabed (touchdown is a point); a solver writer.
"""

from __future__ import annotations

import itertools
import json
import math
from pathlib import Path
from typing import Any

import jsonschema
import yaml

from digitalmodel.common.limits import within_limit
from digitalmodel.marine_ops.marine_analysis.catenary.simplified import SimplifiedCatenarySolver

DEFAULT_CATALOGUE = (Path(__file__).resolve().parents[4] / "data" / "cross_sections"
                     / "power_cable_source_catalogue.yaml")
NOT_ESTABLISHED = "not established"
GRAVITY_M_S2 = 9.80665  # standard gravity, CGPM 1901
METHOD = "closed-form inextensible catenary, touchdown horizontal"

# Top-level keys of every case spec, in order.
CASE_SCHEMA = (
    "case_id", "status", "geometry", "material", "environment", "soil",
    "load_case", "criteria", "method",
)
_UNITS = {"outer_diameter": ("mm", 1e-3), "weight_in_air": ("kg/m", 1.0),
          "weight_in_seawater": ("kg/m", 1.0), "axial_stiffness": ("MN", 1e6),
          "terminated_axial_working_load_limit": ("kN", 1e3)}
_GAPS = (
    f"{NOT_ESTABLISHED}: bending stiffness and minimum bend radius (no value read "
    "for any family, see the catalogue limits)",
    f"{NOT_ESTABLISHED}: lazy-wave buoyancy and bend stiffener inputs",
    f"{NOT_ESTABLISHED}: current, wave and vessel-motion loads (static catenary only)",
)


def _schema_path(catalogue: Path) -> Path:
    return catalogue.with_name(catalogue.name.replace(".yaml", ".schema.json"))


def dynamic_cable_sets(catalogue: str | Path = DEFAULT_CATALOGUE) -> list[dict[str, Any]]:
    """Return the dynamic cable property sets in SI units, each with its source.

    Raises ValueError when the catalogue fails its schema or a unit differs.
    """
    catalogue = Path(catalogue)
    data = yaml.safe_load(catalogue.read_text(encoding="utf-8"))
    schema = json.loads(_schema_path(catalogue).read_text(encoding="utf-8"))
    try:
        jsonschema.validate(data, schema)
    except jsonschema.ValidationError as exc:
        raise ValueError(f"power cable catalogue fails its schema: {exc.message}") from None
    sources = {source["id"]: source["source"] for source in data["sources"]}
    rows = []
    for item in data["dynamic_cable_66kv"]["property_sets"]:
        props = item["properties"]
        out: dict[str, Any] = {"conductor_mm2": item["conductor_mm2"]}
        for name, (unit, scale) in _UNITS.items():
            prop = props[name]
            if prop["unit"] != unit:
                raise ValueError(f"{name} must be in {unit}, not {prop['unit']}")
            out[name] = prop["value"] * scale
        title = sources[item["source_id"]].split(",")[0]
        year = sources[item["source_id"]].rsplit("(", 1)[-1].rstrip(")")
        rows.append({
            "conductor_mm2": item["conductor_mm2"],
            "outer_diameter_m": out["outer_diameter"],
            "mass_in_air_kg_m": out["weight_in_air"],
            "mass_in_seawater_kg_m": out["weight_in_seawater"],
            "axial_stiffness_n": out["axial_stiffness"],
            "working_load_limit_n": out["terminated_axial_working_load_limit"],
            "source": f"{title} ({year}), {item['locator']}",
        })
    return rows


def _numbers(name: str, values: Any) -> list[float]:
    values = list(values)
    if not values:
        raise ValueError(f"{name} must not be empty")
    out = []
    for value in values:
        if isinstance(value, bool) or not isinstance(value, (int, float)) \
                or not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} values must be finite positive numbers")
        out.append(float(value))
    return out


def expand_cases(
    *,
    water_depths_m: Any,
    horizontal_tensions_n: Any,
    conductors_mm2: Any = None,
    catalogue: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Expand cable sets and ranges into solver-neutral free-hanging cable cases.

    Returns one dict per combination, in the order cable set, water depth,
    horizontal tension; keys as in ``CASE_SCHEMA``. ``conductors_mm2`` selects
    sets by conductor size (default: every set in the catalogue).
    """
    depths = _numbers("water_depths_m", water_depths_m)
    tensions = _numbers("horizontal_tensions_n", horizontal_tensions_n)
    sets = dynamic_cable_sets(catalogue)
    if conductors_mm2 is not None:
        wanted = list(conductors_mm2)
        known = {row["conductor_mm2"] for row in sets}
        missing = [size for size in wanted if size not in known]
        if missing or not wanted:
            raise ValueError(
                f"conductor sizes {missing or wanted}: {NOT_ESTABLISHED} as dynamic cable "
                f"sets in the catalogue (it holds {sorted(known)} mm2)"
            )
        sets = [row for row in sets if row["conductor_mm2"] in wanted]

    cases = []
    for cable, depth, tension in itertools.product(sets, depths, tensions):
        cases.append({
            "case_id": f"c{cable['conductor_mm2']}-d{depth:g}-h{tension / 1e3:g}",
            "status": "incomplete",
            "geometry": {"configuration": "free_hanging", "cable": "66 kV dynamic three-core",
                         "conductor_mm2": cable["conductor_mm2"],
                         "outer_diameter_m": cable["outer_diameter_m"]},
            "material": {"mass_in_air_kg_m": cable["mass_in_air_kg_m"],
                         "mass_in_seawater_kg_m": cable["mass_in_seawater_kg_m"],
                         "axial_stiffness_n": cable["axial_stiffness_n"],
                         "bending_stiffness": _GAPS[0], "source": cable["source"]},
            "environment": {"water_depth_m": depth, "current": _GAPS[2]},
            "soil": {"touchdown": "point touchdown; seabed contact not modelled"},
            "load_case": {"type": "static_free_hanging_cable",
                          "horizontal_tension_n": tension},
            "criteria": {"working_load_limit_n": cable["working_load_limit_n"],
                         "basis": "terminated axial working load limit of the source; "
                                  "not a code criterion",
                         "source": cable["source"]},
            "method": METHOD,
        })
    return cases


def evaluate_case(case: dict[str, Any]) -> dict[str, Any]:
    """Screen one case: top tension, suspended length, span and top angle.

    The status stays ``incomplete``: bending, buoyancy and dynamic loads are
    not established, so only the static free-hanging tension is screened.
    """
    depth = case["environment"]["water_depth_m"]
    horizontal = case["load_case"]["horizontal_tension_n"]
    w = case["material"]["mass_in_seawater_kg_m"] * GRAVITY_M_S2
    top = horizontal + w * depth
    shape = SimplifiedCatenarySolver().solve_from_force(top, w, depth)
    ratio = top / case["criteria"]["working_load_limit_n"]
    return {
        "case_id": case["case_id"],
        "status": "incomplete",
        "submerged_weight_n_per_m": w,
        "top_tension_n": top,
        "suspended_length_m": shape.arc_length,
        "horizontal_span_m": shape.horizontal_distance,
        "top_angle_from_vertical_deg": math.degrees(math.atan2(horizontal, w * shape.arc_length)),
        "wll_ratio": ratio,
        "within_wll": within_limit(ratio, 1.0),
        "gaps": list(_GAPS),
        "method": case["method"],
    }
