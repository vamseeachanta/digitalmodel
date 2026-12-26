# ABOUTME: S-lay pipelay rows from data/pipelay_installation as solver-neutral case specs (#7300).
# ABOUTME: Pipe section properties by closed form; parametric matrices via parametrics.case_spec.
"""Pipelay installation case specs from the cited catalogue (#7300).

Rows come from ``data/pipelay_installation`` only: the public Orcina E-series
S-lay example models (E01 to E04) held in ``docs/domains/orcaflex/examples/modular/``,
converted from the OrcaFlex SI unit system (m, te, kN) to m, kg and N. See the
catalogue's ``sources.yml``.

``load_pipelay_installation`` validates the files and joins each row to its
citation. Each row's ``support_types`` holds the source support geometry (U, V
or flat); the loader checks that a support path names only those types. ``base_case_spec`` writes one row as a solver-neutral case spec with
the eight sections of ``digitalmodel.parametrics.case_spec.CASE_SPEC_SCHEMA``.
``line_type`` gives the pipe with closed-form steel section properties:

- wall ``t = (OD - ID) / 2``;
- steel area ``A = pi/4 (OD^2 - ID^2)``, steel mass ``rho_s A``;
- displaced mass ``rho_w pi/4 OD^2`` (coating thickness is zero in every row);
- ``EA = E A`` and ``EI = E pi/64 (OD^4 - ID^4)``.

Masses are given per metre, not weights: no value of gravity is assumed here.

``expand_matrix`` varies dotted paths of a base spec with
``parametrics.case_spec.full_factorial``. A varied water depth changes the lay
catenary, so the cited line length no longer applies: it is set to ``None``
and the solver's static solution must supply it.

A row's ``contents_method`` is ``uniform`` (a stated contents density) or
``free_flooding`` (E04: sea water below the surface, no density stated).

E01 explicit geometry gives a derived support circle, separate from the
unstated bend radius of its underlying path. Not covered (see #7300):
tensioner capacity, ramp angle, stinger radius of
the frame-built stinger (E03, supports on frame lines) and of the articulated
stinger (E04, roller boxes with explicit supports), steel grade, J-lay and reel-lay rows, and the rest of an OrcaFlex
modular-generator S-lay spec.
``slay_stinger`` and ``slay_tensioner`` write the generator's ``Stinger`` and
``Tensioner`` blocks (``solvers/orcaflex/modular_generator/schema/equipment.py``)
where the catalogue holds them: the E01 simple-geometry support path and the
E02 and E03 set tensions. ``slay_pipeline`` writes the ``Pipeline`` block
(``schema/pipeline.py``) from a row's pipe and line sections, with the grade and
corrosion coating supplied by the caller. ``slider_line_types`` gives the E02
and E03 tensioner slider line types (General category, from the source
``05_line_types.yml``); ``slay_pipeline`` writes their sections with the segment
count and the slider as a General-category line type. ``slay_vessel`` writes
the ``Vessel`` block from a row's source vessel type draught and placement,
with the beam and draft supplied by the caller.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

import numpy as np
import yaml
from jsonschema import Draft202012Validator, FormatChecker
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)
from digitalmodel.parametrics.case_spec import full_factorial, validate_case_spec

DATABASE = "pipelay_installation"
DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / DATABASE

_GEOMETRY_PATHS = ("environment.water_depth_m",)


def load_pipelay_installation(
    directory: str | Path = DEFAULT_CATALOGUE, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation`` mapping.

    Raises:
        CatalogueValidationError: files, schema, citations or values fail.
    """
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"),
                            object_pairs_hook=_unique_pairs)
        Draft202012Validator.check_schema(schema)
        if schema["properties"]["database"]["const"] != DATABASE:
            raise CatalogueValidationError("schema database does not match request")
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"),
                          object_pairs_hook=_unique_pairs)
        sources = yaml.load((directory / "sources.yml").read_text(encoding="utf-8"),
                            Loader=_UniqueSafeLoader)
        _finite(data)
        Draft202012Validator(schema, format_checker=FormatChecker()).validate(data)
        Draft202012Validator({"$ref": "#/$defs/sources", "$defs": schema["$defs"]},
                             format_checker=FormatChecker()).validate(sources)
    except CatalogueValidationError:
        raise
    except ValidationError as exc:
        location = ".".join(str(part) for part in exc.absolute_path) or "document"
        raise CatalogueValidationError(f"{location}: {exc.validator} validation failed") from None
    except (OSError, ValueError, TypeError, KeyError, RecursionError,
            yaml.YAMLError, SchemaError):
        raise CatalogueValidationError("cannot read catalogue files or schema") from None
    citations = sources["citations"]
    seen: set[str] = set()
    used: set[str] = set()
    result = []
    for row in data["records"]:
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        if row["citation_id"] not in citations:
            raise CatalogueValidationError("unresolved row citation")
        used.add(row["citation_id"])
        citation = citations[row["citation_id"]]
        _citation_address(citation["url"])
        synthetic = citation["source_class"] == "synthetic_fixture"
        if synthetic != (row["status"] == "synthetic"):
            raise CatalogueValidationError("synthetic row and citation status disagree")
        if synthetic and not allow_synthetic:
            raise CatalogueValidationError("synthetic rows require explicit opt-in")
        if row["pipe"]["inner_diameter_m"] >= row["pipe"]["outer_diameter_m"]:
            raise CatalogueValidationError("pipe inner diameter must be below outer diameter")
        method = row.get("contents_method", "uniform")
        if method == "free_flooding" and row["contents_density_kg_m3"] is not None:
            raise CatalogueValidationError(
                "free flooding contents take the sea water density; give no contents density")
        if method == "uniform" and row["contents_density_kg_m3"] is None:
            raise CatalogueValidationError("uniform contents need a contents density")
        stinger = row["stinger"]
        if (stinger["radius_m"] is None) != (stinger["curved_length_m"] is None):
            raise CatalogueValidationError("stinger radius and curved length are given together")
        if row["stinger_type"] == "explicit_geometry_rigid":
            points = row.get("explicit_centreline")
            if not points or len(points) > row.get("explicit_support_count", 0):
                raise CatalogueValidationError("missing or inconsistent explicit_centreline stations")
            row["explicit_support_arc"] = _support_arc(points)
        elif "explicit_centreline" in row:
            raise CatalogueValidationError("explicit_centreline needs a rigid explicit stinger")
        names = [support["name"] for support in row["support_types"]]
        if len(names) != len(set(names)):
            raise CatalogueValidationError("support type names must be unique within a row")
        if "support_path" in row:
            _check_support_path(row["support_path"], stinger)
            if {s["support_type"] for s in row["support_path"]["supports"]} - set(names):
                raise CatalogueValidationError("support path names a support type the row lacks")
        _check_line_sections(row["line_sections"], row["line_length_m"])
        _check_slider_line_types(row)
        result.append({**row, "contents_method": method, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def _support_arc(points: list[dict[str, float]]) -> dict[str, Any]:
    """Orcina E01 explicit (11.5e), Vessel1 Supports 5–11 in 06_vessels.yml.

    For tangent supports the end chord spans the change in pitch. Independently
    check that each normal leads to the same centre within source precision.
    """
    for a, b in zip(points, points[1:]):
        if not (a["x_m"] < b["x_m"] and a["z_m"] > b["z_m"]
                and a["pitch_deg"] < b["pitch_deg"]):
            raise CatalogueValidationError("explicit_centreline must bend down in station order")
    first, last = points[0], points[-1]
    chord = math.hypot(last["x_m"] - first["x_m"], last["z_m"] - first["z_m"])
    half_angle = math.radians(last["pitch_deg"] - first["pitch_deg"]) / 2
    if not half_angle:
        raise CatalogueValidationError("explicit_centreline pitch change is unresolved")
    radius = chord / (2 * math.sin(half_angle))
    if not math.isfinite(radius) or radius <= 0:
        raise CatalogueValidationError("explicit_centreline radius must be finite and positive")

    def centre(point: dict[str, float]) -> tuple[float, float]:
        angle = math.radians(point["pitch_deg"])
        return (point["x_m"] - radius * math.sin(angle),
                point["z_m"] - radius * math.cos(angle))

    origin = centre(first)
    errors = [math.dist(centre(p), origin) for p in points]
    if not all(error <= 1e-6 for error in errors):
        raise CatalogueValidationError("explicit_centreline stations do not share a circle")
    return {
        "radius_m": radius,
        "max_centre_error_m": max(errors),
        "basis": "Derived from the end chord and pitch change, tangent supports assumed. "
                 "Support origins only. Underlying path radius not established.",
    }


def _check_line_sections(sections: list[dict[str, Any]], line_length: float) -> None:
    for section in sections:
        if (section["target_segment_length_m"] is None) == (section["number_of_segments"] is None):
            raise CatalogueValidationError(
                "each line section gives a target segment length or a segment count")
    if not math.isclose(sum(s["length_m"] for s in sections), line_length,
                        rel_tol=1e-12, abs_tol=1e-9):
        raise CatalogueValidationError("line sections must sum to the line length")


def _check_slider_line_types(row: dict[str, Any]) -> None:
    """A slider section (given by segment count) names a slider line type, and back."""
    sliders = [t["name"] for t in row["slider_line_types"]]
    if len(sliders) != len(set(sliders)):
        raise CatalogueValidationError("slider line type names must be unique within a row")
    used = {s["line_type"] for s in row["line_sections"] if s["number_of_segments"] is not None}
    if used != set(sliders):
        raise CatalogueValidationError(
            "slider sections and slider line types disagree: each section given by segment "
            "count needs its slider line type, and each slider line type a section")
    for slider in row["slider_line_types"]:
        if slider["inner_diameter_m"] >= slider["outer_diameter_m"]:
            raise CatalogueValidationError("slider inner diameter must be below outer diameter")


def _check_support_path(path: dict[str, Any], stinger: dict[str, Any]) -> None:
    if stinger["radius_m"] is None or stinger["straight_length_m"] is None:
        raise CatalogueValidationError("a support path needs the stinger lengths and radius")
    total = stinger["straight_length_m"] + stinger["curved_length_m"]
    arcs = [support["arc_length_m"] for support in path["supports"]]
    if arcs != sorted(set(arcs)):
        raise CatalogueValidationError("support arclengths must increase")
    if arcs[-1] > total:
        raise CatalogueValidationError("support arclength beyond the support path length")


def pipelay_row(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Return one validated catalogue row with its citation."""
    rows = {row["id"]: row for row in load_pipelay_installation(directory)}
    if row_id not in rows:
        raise ValueError(f"no pipelay row {row_id!r}; known: {sorted(rows)}")
    return rows[row_id]


def line_type(row: dict[str, Any]) -> dict[str, Any]:
    """Pipe line type of a row, with closed-form steel section properties."""
    pipe = row["pipe"]
    od, bore = pipe["outer_diameter_m"], pipe["inner_diameter_m"]
    area = math.pi / 4.0 * (od**2 - bore**2)
    e = pipe["youngs_modulus_pa"]
    return {
        "name": f"{row['id']}-pipe",
        "outer_diameter_m": od,
        "inner_diameter_m": bore,
        "wall_thickness_m": (od - bore) / 2.0,
        "coating_thickness_m": pipe["coating_thickness_m"],
        "steel_density_kg_per_m3": pipe["steel_density_kg_m3"],
        "youngs_modulus_pa": e,
        "poisson_ratio": pipe["poisson_ratio"],
        "smys_pa": None,
        "smys_note": "not established: the source example gives no steel grade",
        "steel_mass_kg_per_m": pipe["steel_density_kg_m3"] * area,
        "displaced_mass_kg_per_m": row["seawater_density_kg_m3"] * math.pi / 4.0 * od**2,
        "axial_stiffness_n": e * area,
        "bending_stiffness_n_m2": e * math.pi / 64.0 * (od**4 - bore**4),
    }


def _source(row: dict[str, Any]) -> str:
    citation = row["citation"]
    return f"{citation['publisher']}, {citation['title']}; {citation['page']}"


def base_case_spec(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Write one catalogue row as a solver-neutral case spec."""
    row = pipelay_row(row_id, directory)
    source_env = row["source_environment"]
    tension = row["tensioner_set_tension_n"]
    spec = {
        "case_id": f"pipelay-{row['id']}",
        "basis": {"status": "cited",
                  "statement": f"data/pipelay_installation row {row['id']}: {_source(row)}"},
        "structure": {
            "installation_method": row["lay_method"],
            "stinger_type": row["stinger_type"],
            "stinger": dict(row["stinger"]),
            **{key: row[key] for key in ("explicit_support_count", "explicit_support_arc")
               if key in row},
            "vessel_end": dict(row["vessel_end"]),
            "vessel_end_axes": "vessel axes; OrcaFlex End A declination, 90 deg = horizontal",
            "line_length_m": row["line_length_m"],
            "tensioner_set_tension_n": tension,
            "tensioner_note": (
                "winch set tension in the source example's final stage, not a capacity"
                if tension is not None else
                "not established: the source example fixes the pipe end on the vessel"),
            "contents_method": row["contents_method"],
            "contents_density_kg_per_m3": row["contents_density_kg_m3"],
            **({"contents_note": "free flooding: sea water below the surface, empty above it"}
               if row["contents_method"] == "free_flooding" else {}),
        },
        "line_types": [line_type(row)],
        "environment": {
            "water_depth_m": row["water_depth_m"],
            "seawater_density_kg_per_m3": row["seawater_density_kg_m3"],
            "wave": dict(source_env["wave"]),
            "current": {"reference_speed_m_per_s": source_env["current_reference_speed_m_s"],
                        "direction_deg": source_env["current_direction_deg"]},
        },
        "soil": {
            "model": "linear elastic seabed",
            "normal_stiffness_n_per_m_per_m2": row["seabed"]["normal_stiffness_n_m_m2"],
            "shear_stiffness_n_per_m_per_m2": row["seabed"]["shear_stiffness_n_m_m2"],
            "lateral_friction": row["seabed"]["lateral_friction"],
        },
        "load_case": {"type": "irregular_wave_and_current",
                      "note": "wave and current as given in environment"},
        "analysis": {"note": "solver-neutral; statics and dynamics settings are the solver writer's"},
    }
    validate_case_spec(spec)
    return spec


def expand_matrix(
    row_id: str, axes: dict[str, list[Any]], directory: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Full-factorial matrix of one row's case spec over the caller's axes.

    Axis values are study inputs, not catalogue values: each case keeps them in
    ``parameters`` and its basis status is ``synthetic``.
    """
    base = base_case_spec(row_id, directory)
    if "explicit_support_arc" in base["structure"] and any(
        isinstance(path, str) and (path == "structure" or path.startswith("structure.explicit_support_arc"))
        for path in axes
    ):
        raise ValueError("the derived explicit support arc cannot be varied independently")
    if any(path in axes for path in _GEOMETRY_PATHS):
        base["structure"]["line_length_m"] = None
        base["structure"]["line_length_note"] = (
            "not established: water depth is varied, so the solver's static lay "
            "catenary must set the length")
    base["basis"] = {
        "status": "synthetic",
        "statement": (f"parametric variation of cited row {row_id}; the values in parameters "
                      "are study axes chosen by the caller, not cited values"),
    }
    return full_factorial(base, axes)


def _check_writable(value: float, what: str) -> float:
    if not math.isfinite(value):
        raise ValueError(f"{what} must be finite")
    return float(value)


def slay_stinger(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Modular-generator ``equipment.stinger`` block of a row's vessel support path.

    The source path runs aft from its origin (orientation ``[180, 0, 0]``): a
    straight section of length ``L`` and then one curved section of radius
    ``R``. The generator's stinger curves from its own origin and lays a level
    firing line of ``firing_line_length`` ahead of it, so the block sets the
    origin ``L`` aft of the source origin (``x0 - L``), ``firing_line_length = L``
    and one section of the curved length bent with ``R``. A support at source
    arclength ``s >= L`` becomes a roller at ``s - L``. The generator places
    firing-line supports itself, at ``firing_line_spacing`` from the curve start
    forward, with the first roller's type and z offset: the block takes the
    spacing from the source straight supports and refuses the row if a source
    station would be lost, the straight supports differ in type or offset, or
    the first curved roller is not at the curve start (its rewritten z offset
    would move the straight supports).
    Stations the generator adds are listed in ``notes``.

    ``support_types`` gives the geometry of the roller support types as
    ``equipment.support_types`` entries (``support_type_blocks``). Not carried:
    the support stiffness (the generator writes its defaults; the source unit
    basis is not established). The source z offset
    is normal to the path; the generator applies it vertically, so each
    curved-section roller's arc length and offset are rewritten to land on the
    source position (``z_offset_correction`` gives the largest shift a
    vertical offset would make). Equivalence of the
    generated model with the source model is not established by this block.

    Raises:
        ValueError: the row has no simple vessel support path, or the path
            cannot be written without losing a source support.
    """
    row = pipelay_row(row_id, directory)
    path = row.get("support_path")
    if path is None:
        raise ValueError(
            f"row {row_id!r} has no simple vessel support path in the catalogue "
            f"(stinger type {row['stinger_type']}); its stinger block is not established")
    if path["origin_orientation_deg"] != [180.0, 0.0, 0.0]:
        raise ValueError("support path orientation other than [180, 0, 0] is not written")
    stinger = row["stinger"]
    straight = _check_writable(stinger["straight_length_m"], "straight length")
    radius = _check_writable(stinger["radius_m"], "stinger radius")
    curved = _check_writable(stinger["curved_length_m"], "curved length")
    supports = path["supports"]
    on_straight = [s for s in supports if s["arc_length_m"] < straight]
    on_curve = [s for s in supports if s["arc_length_m"] >= straight]
    if not on_curve:
        raise ValueError("no support on the curved section; the generator writes "
                         "firing-line supports only with stinger rollers")
    first = on_curve[0]
    spacing = 5.0
    notes = []
    if on_straight:
        stations = sorted({s["arc_length_m"] for s in on_straight} | {straight})
        steps = {round(b - a, 9) for a, b in zip(stations, stations[1:])}
        if len(steps) != 1:
            raise ValueError("straight-section supports are not evenly spaced from the "
                             "curve start; the generator cannot place them")
        spacing = steps.pop()
        if any((s["support_type"], s["z_offset_m"]) != (first["support_type"],
                                                         first["z_offset_m"])
               for s in on_straight):
            raise ValueError("straight-section supports differ from the first roller in "
                             "type or z offset; the generator uses the first roller's")
        if round(first["arc_length_m"], 9) != round(straight, 9):
            raise ValueError("straight-section supports are written at the first curved "
                             "roller's z offset, and the first curved roller is not at the "
                             "curve start: its path-normal rewrite would move them")
    count = math.ceil(straight / spacing) if straight else 0
    generated = {round(index * spacing, 9) for index in range(count)}
    source = {round(s["arc_length_m"], 9) for s in on_straight}
    if not source <= generated:
        raise ValueError("a straight-section support would be lost by the generator")
    for arc in sorted(generated - source):
        notes.append(f"the generator adds a firing-line support at source arclength {arc:g} m "
                     "that the source model does not hold")
    rollers, shift = _normal_offset_rollers(on_curve, straight, radius)
    origin = path["origin_position_m"]
    block = {
        "radius": radius,
        "firing_line_length": straight,
        "firing_line_spacing": spacing,
        "sections": [{"length": curved, "bend_radius": radius}],
        "rollers": rollers,
        "origin_position": [origin[0] - straight, origin[1], origin[2]],
        "origin_orientation": [180, 0, 0],
    }
    used = {s["support_type"] for s in on_curve}
    blocks = [b for b in support_type_blocks(row_id, directory) if b["name"] in used]
    notes.append("support stiffness is not carried: the generator writes its default "
                 "normal and shear stiffness; the unit basis of the source values is "
                 "not established")
    notes.append("roller arc lengths and z offsets are rewritten so that the generator's "
                 "vertical offset places each curved-section roller at the source position, "
                 "offset normal to the path. Roller pitch follows the original path.")
    return {"stinger": block, "support_types": blocks, "notes": notes,
            "z_offset_correction": shift, "source": _source(row)}


def _normal_offset_rollers(supports: list[dict[str, Any]], straight: float,
                           radius: float) -> tuple[list[dict[str, Any]], dict[str, Any]]:
    """Generator rollers that reproduce source supports offset normal to the path.

    OrcaFlex measures a simple-path support's z offset along the support path
    z axis, normal to the path at its arc length (OrcaFlex help, "Supports:
    Data", Simple geometry). The generator offsets a roller vertically from
    its arc on the curve. A source support at angle theta = (s - L) / R with
    offset z lies at x = -(R + z) sin(theta), z_rel = -R (1 - cos(theta)) +
    z cos(theta) from the curve start. The roller that lands there has
    sin(theta') = (R + z) sin(theta) / R and vertical offset
    z_rel + R (1 - cos(theta')). Use theta for pitch in the aft-facing
    frame, as in Orcina E01 explicit (11.5e), 06_vessels.yml, Supports 5–11.
    """
    rollers = []
    horizontal = vertical = 0.0
    for support in supports:
        theta = (support["arc_length_m"] - straight) / radius
        offset = support["z_offset_m"]
        sine = (radius + offset) * math.sin(theta) / radius
        if radius + offset <= 0 or not 0 <= sine <= 1.0 or theta > math.pi / 2:
            raise ValueError(f"support at arclength {support['arc_length_m']:g} m: its "
                             "path-normal offset cannot be written as a vertical roller "
                             "offset on the generator's curve")
        moved = math.asin(sine)
        target_z = -radius * (1.0 - math.cos(theta)) + offset * math.cos(theta)
        rollers.append({"arc_length": radius * moved,
                        "heading_deg": 180,
                        "pitch_deg": math.degrees(theta),
                        "support_type": support["support_type"],
                        "z_offset": target_z + radius * (1.0 - math.cos(moved))})
        horizontal = max(horizontal, abs(offset * math.sin(theta)))
        vertical = max(vertical, abs(offset * (1.0 - math.cos(theta))))
    return rollers, {
        "direction": "normal to the support path (path z axis)",
        "basis": "OrcaFlex help, Supports: Data, Simple support geometry",
        "max_horizontal_m": horizontal,
        "max_vertical_m": vertical,
    }


def support_type_blocks(row_id: str,
                        directory: str | Path = DEFAULT_CATALOGUE) -> list[dict[str, Any]]:
    """Modular-generator ``equipment.support_types`` entries of a row (#7300).

    Each catalogue ``support_types`` entry becomes ``name``, ``geometry``,
    ``diameter`` and the geometry's lengths (``flat_length``;
    ``horizontal_length`` and ``vertical_length``; ``length`` and ``angle``),
    in the source units (m, deg).
    """
    blocks = []
    for support in pipelay_row(row_id, directory)["support_types"]:
        block = {"name": support["name"], "geometry": support["geometry"],
                 "diameter": support["diameter_m"]}
        if support["geometry"] == "Flat":
            block["flat_length"] = support["length_m"]
        elif support["geometry"] == "U shaped":
            block["horizontal_length"] = support["horizontal_length_m"]
            block["vertical_length"] = support["vertical_length_m"]
        elif support["geometry"] == "V shaped":
            block["length"] = support["length_m"]
            block["angle"] = support["angle_deg"]
        else:
            raise ValueError(f"support geometry {support['geometry']!r} is not written")
        blocks.append(block)
    return blocks


def slay_tensioner(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Modular-generator ``equipment.tensioner`` block of a row's set tension.

    ``tension_value`` is the source winch set tension in kN (N / 1000). The
    capacity is not established in any row, so ``capacity_kn`` is left out
    and the generator reports the capacity check as ``NOT_EVALUATED``.

    Raises:
        ValueError: the row's source example fixes the pipe end on the vessel.
    """
    row = pipelay_row(row_id, directory)
    tension = row["tensioner_set_tension_n"]
    if tension is None:
        raise ValueError(f"row {row_id!r}: tension not established; the source example "
                         "fixes the pipe end on the vessel")
    return {
        "tensioner": {"tension_value": _check_writable(tension, "set tension") / 1000.0},
        "notes": ["tension is the source winch set tension in its final stage, not a capacity",
                  "tensioner capacity is not established; the capacity check is not evaluated"],
        "source": _source(row),
    }



def slay_vessel(row_id: str, *, beam_m: float, draft_m: float,
                directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Modular-generator ``equipment.vessel`` block of a row's source vessel.

    For scaling, ``loa`` assumes the source length between perpendiculars.
    Actual length overall is not established. ``displacement`` is the Draught1
    mass (kg to te) and ``gyration_radii`` sqrt(I/M) of the diagonal of its
    inertia tensor, so the generator writes the source mass and inertia back.
    ``cog`` is the source centre of mass and ``position`` and ``orientation``
    are the source vessel placement. The source vessel type holds no beam or
    draft, so the caller gives both; the generator writes neither when a
    displacement is given.

    Raises:
        ValueError: beam or draft is not a finite positive number.
    """
    for name, value in (("beam_m", beam_m), ("draft_m", draft_m)):
        if isinstance(value, (bool, np.bool_)) or not (math.isfinite(value) and value > 0):
            raise ValueError(f"{name} must be a finite positive number, got {value!r}")
    row = pipelay_row(row_id, directory)
    vessel = row["vessel"]
    mass_te = _check_writable(vessel["mass_kg"], "vessel mass") / 1000.0
    radii = [math.sqrt(_check_writable(i, "vessel inertia") / 1000.0 / mass_te)
             for i in vessel["inertia_diagonal_kg_m2"]]
    block = {
        "name": "Vessel1",
        "properties": {
            "loa": _check_writable(vessel["type_length_m"], "vessel type length"),
            "beam": float(beam_m),
            "draft": float(draft_m),
            "displacement": mass_te,
            "cog": [float(v) for v in vessel["centre_of_mass_m"]],
            "gyration_radii": radii,
        },
        "position": [float(v) for v in vessel["initial_position_m"]],
        "orientation": [float(v) for v in vessel["orientation_deg"]],
    }
    return {
        "vessel": block,
        "notes": [
            "the length between perpendiculars is assumed for loa to preserve generator "
            "scaling. Actual length overall is not established",
            "beam and draft are caller assumptions: the source vessel type holds neither, "
            "and the generator writes neither when a displacement is given",
            "mass, inertia and centre of mass are the source Draught1 values; the source "
            "displacement RAOs and its motion settings (PrimaryMotion None, "
            "SuperimposedMotion RAOs + harmonics) are not carried: the generator writes "
            "its own vessel motion defaults",
        ],
        "source": _source(row),
    }


def slider_line_types(row_id: str,
                      directory: str | Path = DEFAULT_CATALOGUE) -> list[dict[str, Any]]:
    """Tensioner slider line types of a row's ``Pipe`` line sections.

    Each entry is the source OrcaFlex General-category line type of a slider
    section (one segment) in m, kg and N: OD and ID, mass per metre, EI, EA, GJ,
    Poisson ratio, normal and axial drag and added-mass coefficients and seabed
    lateral friction. The source leaves the y entries of EI, Ca and Cd blank.
    Rows without a slider section give an empty list. ``slay_pipeline`` writes
    these sections as the generator's ``general_line_types``.
    """
    return [dict(t) for t in pipelay_row(row_id, directory)["slider_line_types"]]


def slay_pipeline(
    row_id: str,
    *,
    material: str | None = None,
    corrosion_coating: dict[str, Any] | None = None,
    directory: str | Path = DEFAULT_CATALOGUE,
) -> dict[str, Any]:
    """Modular-generator ``pipeline`` block of a row's pipe and line sections.

    Dimensions are the row's OD and wall ``(OD - ID) / 2``; ``youngs_modulus``
    is the row's E in kN/m^2 (Pa / 1000) and ``poissons_ratio`` the row's value.
    Each source line section becomes a segment of the source line type with its
    length and target segment length; a tensioner slider section keeps its
    segment count and its General-category line type (``general_line_types``,
    from ``slider_line_types`` in te/m, kN and kN.m2).

    The catalogue holds neither a steel grade nor a coating: every source pipe
    has coating thickness 0, and the generator schema needs a grade from its
    material table and a corrosion coating thicker than 0. Both are therefore
    caller assumptions, listed in ``notes``; a coated pipe is heavier and has a
    larger hydrodynamic diameter than the source pipe, so the written block is
    not the source model. The generator's line type also uses its own
    hydrodynamic coefficients and a steel density of 7.85 te/m^3; the block is
    refused if the row's steel density differs.

    Raises:
        ValueError: grade or coating not given, grade outside the generator's
            material table, pipe sections of more than one line type or given
            by segment count, or a steel density the generator does not use.
    """
    from digitalmodel.solvers.orcaflex.modular_generator.builders.linetype_builder import (
        MATERIAL_PROPERTIES,
    )

    row = pipelay_row(row_id, directory)
    if material is None:
        raise ValueError("pipe steel grade not established: the source example gives none; "
                         "pass material as a caller assumption")
    if corrosion_coating is None:
        raise ValueError("corrosion coating not established: the source pipe has coating "
                         "thickness 0 and the generator needs one; pass corrosion_coating")
    if material.upper() not in MATERIAL_PROPERTIES:
        raise ValueError(f"grade {material!r} is not in the generator material table "
                         f"{sorted(MATERIAL_PROPERTIES)}")
    pipe = row["pipe"]
    generator_density = MATERIAL_PROPERTIES[material.upper()]["MaterialDensity"] * 1000.0
    if not math.isclose(pipe["steel_density_kg_m3"], generator_density, rel_tol=1e-12):
        raise ValueError("row steel density differs from the generator's 7.85 te/m^3")
    sliders = {t["name"]: t for t in row["slider_line_types"]}
    pipe_types = {s["line_type"] for s in row["line_sections"]} - set(sliders)
    if len(pipe_types) != 1 or any(s["target_segment_length_m"] is None
                                   for s in row["line_sections"]
                                   if s["line_type"] in pipe_types):
        raise ValueError(f"row {row_id!r}: the pipe sections are not one line type given "
                         "by target segment length; the block is not written")
    od, bore = pipe["outer_diameter_m"], pipe["inner_diameter_m"]
    block = {
        "name": "Pipe",
        "material": material.upper(),
        "dimensions": {"outer_diameter": od, "wall_thickness": (od - bore) / 2.0},
        "coatings": {"corrosion": dict(corrosion_coating), "weight": []},
        "segments": [_segment(s) for s in row["line_sections"]],
        "youngs_modulus": _check_writable(pipe["youngs_modulus_pa"], "Young's modulus") / 1000.0,
        "poissons_ratio": pipe["poisson_ratio"],
    }
    if sliders:
        block["general_line_types"] = [_general_line_type(t) for t in sliders.values()]
    notes = [
        f"material {material.upper()} is a caller assumption; the source gives no grade",
        f"corrosion coating {corrosion_coating} is a caller assumption; the source "
        f"pipe has coating thickness {pipe['coating_thickness_m']:g} m",
        "hydrodynamic coefficients are the generator's defaults, not the source line type's",
    ]
    if sliders:
        notes.append(
            f"tensioner slider sections {sorted(sliders)} are written as General-category "
            "line types from the source (te/m, kN, kN.m2), with their segment count; the "
            "S-lay taut-span seed takes them on the stinger arc with their own weight; the "
            "J-lay seed and a slider beyond the arc refuse them (End B then needs slay_end_b_x)")
    return {"pipeline": block, "notes": notes, "source": _source(row)}


def _segment(section: dict[str, Any]) -> dict[str, Any]:
    """Generator segment of a source line section: target length or count."""
    segment = {"type": section["line_type"], "length": section["length_m"]}
    if section["number_of_segments"] is not None:
        segment["number_of_segments"] = section["number_of_segments"]
    else:
        segment["segment_length"] = section["target_segment_length_m"]
    return segment


def _general_line_type(slider: dict[str, Any]) -> dict[str, Any]:
    """Generator ``general_line_types`` entry of a slider, from kg and N to te and kN."""
    return {
        "name": slider["name"],
        "outer_diameter": slider["outer_diameter_m"],
        "inner_diameter": slider["inner_diameter_m"],
        "mass_per_length": slider["mass_per_length_kg_m"] / 1000.0,
        "bending_stiffness": slider["bending_stiffness_n_m2"] / 1000.0,
        "axial_stiffness": slider["axial_stiffness_n"] / 1000.0,
        "torsional_stiffness": slider["torsional_stiffness_n_m2"] / 1000.0,
        "poissons_ratio": slider["poisson_ratio"],
        "drag_coefficient_normal": slider["drag_coefficient_normal"],
        "drag_coefficient_axial": slider["drag_coefficient_axial"],
        "added_mass_coefficient_normal": slider["added_mass_coefficient_normal"],
        "added_mass_coefficient_axial": slider["added_mass_coefficient_axial"],
        "seabed_lateral_friction": slider["seabed_lateral_friction_coefficient"],
    }
