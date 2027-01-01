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
bend radius for these COREWIND sets (see ``array_cable_cases`` for separate
Task 49 designs); lazy-wave
buoyancy modules and bend stiffeners; umbilical cross-sections; current, wave
and vessel-motion loads; axial elasticity (the stored EA is not used); the
seabed (touchdown is a point).

``reconcile_reference_cable`` sets the 630 mm2 reference cable of
Janocha et al. (2024) between the two COREWIND sets on outer diameter,
weight in air and axial stiffness, the properties both sources print.

``to_modular_spec`` writes one case as an OrcaFlex modular-generator
``ProjectInputSpec`` dictionary (m, te, kN): the cable from a host at mean
water level to a seabed anchor, laid along the closed-form catenary plus a
caller-chosen length on the seabed. Bending and torsional stiffness, the
hydrodynamic coefficients and the seabed are caller inputs; see
``MODULAR_BRIDGE_GAPS``.
"""

from __future__ import annotations

import itertools
import json
import math
import os
from pathlib import Path
from typing import Any

import jsonschema
import yaml

from digitalmodel.common import validate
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
    f"{NOT_ESTABLISHED}: bending stiffness and minimum bend radius for these COREWIND sets",
    f"{NOT_ESTABLISHED}: lazy-wave buoyancy and bend stiffener inputs",
    f"{NOT_ESTABLISHED}: current, wave and vessel-motion loads (static catenary only)",
)


def _schema_path(catalogue: Path) -> Path:
    return catalogue.with_name(catalogue.name.replace(".yaml", ".schema.json"))


class _CableLoader(yaml.SafeLoader):
    """Reject YAML 1.1 base-60 quantities before numeric conversion."""

    def construct_scalar(self, node):
        if node.tag in ("tag:yaml.org,2002:int", "tag:yaml.org,2002:float") and ":" in node.value:
            raise ValueError(f"time-form number in power cable catalogue: {node.value!r}")
        return super().construct_scalar(node)


def _load_catalogue(catalogue: str | Path) -> dict[str, Any]:
    catalogue = Path(catalogue)
    data = yaml.load(catalogue.read_text(encoding="utf-8"), Loader=_CableLoader)
    schema = json.loads(_schema_path(catalogue).read_text(encoding="utf-8"))
    try:
        jsonschema.validate(data, schema)
    except jsonschema.ValidationError as exc:
        raise ValueError(f"power cable catalogue fails its schema: {exc.message}") from None
    return data


def dynamic_cable_sets(catalogue: str | Path = DEFAULT_CATALOGUE) -> list[dict[str, Any]]:
    """Return the dynamic cable property sets in SI units, each with its source.

    Raises ValueError for schema, unit, source or nonfinite property errors.
    """
    data = _load_catalogue(catalogue)
    sources = {source["id"]: source["source"] for source in data["sources"]}
    rows = []
    for item in data["dynamic_cable_66kv"]["property_sets"]:
        props = item["properties"]
        validate.positive("conductor_mm2", item["conductor_mm2"])
        out: dict[str, Any] = {}
        for name, (unit, scale) in _UNITS.items():
            prop = props[name]
            if prop["unit"] != unit:
                raise ValueError(f"{name} must be in {unit}, not {prop['unit']}")
            out[name] = validate.positive(name, prop["value"]) * scale
        if item["source_id"] not in sources:
            raise ValueError(f"power cable catalogue has unresolved source_id {item['source_id']}")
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


# Properties one source holds and the other does not, so no comparison is made.
_ONE_SIDED = {
    "weight_in_seawater": "COREWIND D3.1 only; the reference cable prints no submerged weight",
    "terminated_axial_working_load_limit":
        "COREWIND D3.1 only; the reference cable gives a conductor plastic-limit tension, "
        "a different quantity",
    "torsional_stiffness": "reference cable only; COREWIND D3.1 Table 3.3-2 prints none",
    "minimum_bend_radius": "reference cable only (derived from its curvature limit); "
                           "COREWIND D3.1 Table 3.3-2 prints none",
    "bending_stiffness": "neither source prints a number",
}


def reconcile_reference_cable(catalogue: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Compare the 66 kV reference cable with the COREWIND 66 kV dynamic sets.

    The reference cable (Janocha et al. 2024, a cross-section model, 630 mm2)
    is set between the two COREWIND D3.1 indicative sets (150 and 800 mm2) on
    the three properties both sources print: outer diameter, weight in air
    and axial stiffness (Janocha section 2.4, EA as the slope of the axial
    force against strain line). The weight in N/m is converted to mass per
    metre with standard gravity.
    ``interpolated`` is a straight line in conductor area between the two
    sets, an assumption of this comparison; ``difference_pct`` is the
    reference value against that line.

    Input domain: ``catalogue`` is a str or os.PathLike naming a catalogue
    that passes its JSON Schema. Every conductor size and property value
    used must be a finite real number greater than zero
    (``digitalmodel.common.validate.positive``); NaN, infinity, booleans,
    None, dates and text are refused (the schema refuses the non-numbers,
    ``validate.positive`` the NaN and infinity that the schema lets
    through). The two COREWIND sizes must differ.

    Raises ValueError when an input lies outside that domain, the reference
    conductor lies outside the two sets or a unit differs from the catalogue's.
    """
    if isinstance(catalogue, bool) or not isinstance(catalogue, (str, os.PathLike)):
        raise ValueError(f"catalogue must be a str or os.PathLike path, got {catalogue!r}")
    data = _load_catalogue(catalogue)
    sets = sorted(dynamic_cable_sets(catalogue), key=lambda row: row["conductor_mm2"])
    low, high = sets[0], sets[-1]
    ref = data["reference_cable_66kv"]
    low_size = validate.positive("COREWIND conductor_mm2", low["conductor_mm2"])
    high_size = validate.positive("COREWIND conductor_mm2", high["conductor_mm2"])
    size = validate.positive("reference conductor_mm2", ref["conductor_mm2"])
    if not low_size < high_size:
        raise ValueError(f"the COREWIND sets need two conductor sizes; {NOT_ESTABLISHED}")
    if not low_size <= size <= high_size:
        raise ValueError(
            f"reference conductor {size} mm2 lies outside the COREWIND sets "
            f"({low['conductor_mm2']} to {high['conductor_mm2']} mm2); {NOT_ESTABLISHED}"
        )
    props = ref["properties"]
    expected = {"outer_diameter": "mm", "weight_in_air": "N/m", "axial_stiffness": "MN"}
    for name, unit in expected.items():
        if name not in props:
            raise ValueError(f"catalogue lacks reference {name} required for comparison")
        if props[name]["unit"] != unit:
            raise ValueError(f"reference {name} must be in {unit}, not {props[name]['unit']}")
    value_of = {name: validate.positive(f"reference {name}", props[name]["value"])
                for name in expected}
    reference = {
        "outer_diameter_m": value_of["outer_diameter"] * 1e-3,
        "mass_in_air_kg_m": value_of["weight_in_air"] / GRAVITY_M_S2,
        "axial_stiffness_n": value_of["axial_stiffness"] * 1e6,
    }
    fraction = (size - low_size) / (high_size - low_size)
    compared = {}
    for key, value in reference.items():
        a = validate.positive(f"COREWIND {key}", low[key])
        b = validate.positive(f"COREWIND {key}", high[key])
        line = a + fraction * (b - a)
        compared[key] = {
            "reference": value,
            "bracket": [a, b],
            "interpolated": line,
            "difference_pct": 100.0 * (value - line) / line,
            "within_bracket": min(a, b) <= value <= max(a, b),
        }
    sources = {source["id"]: source["source"] for source in data["sources"]}
    corewind = data["dynamic_cable_66kv"]["descriptor"]
    return {
        "reference_conductor_mm2": ref["conductor_mm2"],
        "bracket_conductor_mm2": [low["conductor_mm2"], high["conductor_mm2"]],
        "interpolation_fraction": fraction,
        "properties": compared,
        "not_compared": {name: f"{NOT_ESTABLISHED}: {why}" for name, why in _ONE_SIDED.items()},
        "basis": ("straight-line interpolation in conductor area between the two COREWIND "
                  "sets, an assumption of this comparison and not a source value; the "
                  "reference cable is a finite element cross-section model, the COREWIND "
                  "sets are indicative designs, so a difference is not an error in either"),
        "sources": {
            "corewind": f"{sources[corewind['source_id']]}, {corewind['locator']}",
            "reference": f"{sources[ref['source_id']]}, {ref['locator']}",
        },
    }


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
    if len({case["case_id"] for case in cases}) != len(cases):
        raise ValueError("duplicate case_id in cable cases")
    return cases


def evaluate_case(case: dict[str, Any]) -> dict[str, Any]:
    """Screen one case: top tension, suspended length, span and top angle.

    The status stays ``incomplete``: bending, buoyancy and dynamic loads are
    not established, so only the static free-hanging tension is screened.
    """
    depth = validate.positive("water_depth_m", case["environment"]["water_depth_m"])
    horizontal = validate.positive("horizontal_tension_n", case["load_case"]["horizontal_tension_n"])
    mass = validate.positive("mass_in_seawater_kg_m", case["material"]["mass_in_seawater_kg_m"])
    w = mass * GRAVITY_M_S2
    top = horizontal + w * depth
    shape = SimplifiedCatenarySolver().solve_from_force(top, w, depth)
    ratio = top / validate.positive("working_load_limit_n", case["criteria"]["working_load_limit_n"])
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


BRIDGE_KEYS = ("seawater_density_kg_m3", "bending_stiffness_kn_m2", "torsional_stiffness_kn_m2",
               "poisson_ratio", "drag_coefficient", "added_mass_coefficient", "segment_length_m",
               "seabed_length_m", "seabed_normal_stiffness_kn_m_m2",
               "seabed_shear_stiffness_kn_m_m2", "seabed_lateral_friction",
               "seabed_axial_friction")

MODULAR_BRIDGE_GAPS = (
    f"{NOT_ESTABLISHED}: bending stiffness; the writer takes a caller value, not cable data",
    "the line mass keeps the source mass in seawater; the source mass in air is not carried "
    "(a solid circle of the source OD does not reconcile the two, see modular_mass_note)",
    "static equilibrium is not run (no OrcaFlex licence); the catenary only sets the "
    "starting length and the anchor position",
    f"{NOT_ESTABLISHED}: current, wave and vessel-motion loads; zero current is written",
)


def modular_mass_note(case: dict[str, Any], *, seawater_density_kg_m3: float) -> dict[str, float]:
    """Line mass the writer uses against the source mass in air (kg/m).

    OrcaFlex takes one mass per length and one OD; the line mass is
    ``m_sw + rho_w pi OD^2 / 4`` so that the submerged mass equals the
    source's mass in seawater. ``implied_displaced_density_kg_m3`` is
    ``(m_air - m_sw) / (pi OD^2 / 4)``.
    """
    od = case["geometry"]["outer_diameter_m"]
    area = math.pi / 4.0 * od**2
    m_air = case["material"]["mass_in_air_kg_m"]
    m_sw = case["material"]["mass_in_seawater_kg_m"]
    return {"line_mass_kg_m": m_sw + seawater_density_kg_m3 * area,
            "source_mass_in_air_kg_m": m_air,
            "implied_displaced_density_kg_m3": (m_air - m_sw) / area}


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any]) -> dict[str, Any]:
    """Write one free-hanging cable case as a modular-generator spec dict.

    The hang-off is at the host origin at mean water level; End B is an
    anchor on the seabed at the catenary span plus ``seabed_length_m``; the
    line length is the suspended length plus ``seabed_length_m``. End A
    declination is 180 deg less the top angle from vertical.

    Args:
        case: A case from :func:`expand_cases`.
        bridge: Every key of ``BRIDGE_KEYS`` (seawater density kg/m3,
            stiffnesses kN.m2, segment and seabed lengths m, seabed stiffness
            kN/m/m2, friction coefficients). No value is defaulted.
    """
    if not isinstance(bridge, dict):
        raise ValueError("bridge must be a mapping")
    missing = [k for k in BRIDGE_KEYS if k not in bridge]
    extra = sorted(set(bridge) - set(BRIDGE_KEYS))
    if missing or extra:
        raise ValueError(f"bridge: missing {missing}, unknown {extra}; no value is defaulted")
    for key in BRIDGE_KEYS:
        value = bridge[key]
        if isinstance(value, bool) or not isinstance(value, (int, float)) \
                or not math.isfinite(value) or value < 0:
            raise ValueError(f"{key} must be a finite non-negative number")
    for key in ("seawater_density_kg_m3", "segment_length_m"):
        if bridge[key] <= 0:
            raise ValueError(f"{key} must be positive")
    result = evaluate_case(case)
    depth = case["environment"]["water_depth_m"]
    od = case["geometry"]["outer_diameter_m"]
    rho_w = float(bridge["seawater_density_kg_m3"])
    mass = modular_mass_note(case, seawater_density_kg_m3=rho_w)["line_mass_kg_m"]
    seabed = float(bridge["seabed_length_m"])
    length = result["suspended_length_m"] + seabed
    return {
        "metadata": {"name": case["case_id"],
                     "description": "Free-hanging 66 kV dynamic power cable",
                     "structure": "riser", "operation": "in-place",
                     "project": "Dynamic power cable cases (#7296)", "version": "1.0"},
        "environment": {
            "water": {"depth": depth, "density": rho_w / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": bridge["seabed_normal_stiffness_kn_m_m2"],
                                     "shear": bridge["seabed_shear_stiffness_kn_m_m2"]}},
            "current": {"speed": 0, "direction": 0},
            "wind": {"speed": 0, "direction": 0},
        },
        "riser": {
            "vessel": {"name": "Host", "type_name": "Vessel Type1",
                       "position": [0.0, 0.0, 0.0], "orientation": [0, 0, 0]},
            "line_types": [{
                "name": f"cable_{case['geometry']['conductor_mm2']}mm2",
                "description": f"{case['geometry']['cable']}; {case['material']['source']}",
                "outer_diameter": od, "inner_diameter": 0,
                "mass_per_length": mass / 1000.0,
                "bending_stiffness": bridge["bending_stiffness_kn_m2"],
                "axial_stiffness": case["material"]["axial_stiffness_n"] / 1000.0,
                "torsional_stiffness": bridge["torsional_stiffness_kn_m2"],
                "poisson_ratio": bridge["poisson_ratio"],
                "drag_coefficient": bridge["drag_coefficient"],
                "added_mass_coefficient": bridge["added_mass_coefficient"],
                "seabed_lateral_friction": bridge["seabed_lateral_friction"],
                "seabed_axial_friction": bridge["seabed_axial_friction"],
            }],
            "lines": [{
                "name": "Cable",
                "configuration": "free_hanging",
                "end_a": {"type": "vessel", "name": "Host", "position": [0.0, 0.0, 0.0],
                          "declination": 180.0 - result["top_angle_from_vertical_deg"],
                          "azimuth": 0},
                "end_b": {"type": "anchor",
                          "position": [result["horizontal_span_m"] + seabed, 0.0, 0.0],
                          "declination": 90, "azimuth": 0},
                "sections": [{"line_type": f"cable_{case['geometry']['conductor_mm2']}mm2",
                              "length": length,
                              "segment_length": min(float(bridge["segment_length_m"]), length)}],
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
                "lay_azimuth": 180,
            }],
        },
    }
