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
- displaced mass ``rho_w pi/4 OD^2`` (no coating is modelled: the loader and
  ``line_type`` refuse a coating thickness above 0);
- ``EA = E A`` and ``EI = E pi/64 (OD^4 - ID^4)``.

Masses are given per metre, not weights: no value of gravity is assumed here.

``expand_matrix`` varies dotted paths of a base spec with
``parametrics.case_spec.full_factorial`` and then derives every dependent value
of each case again (``_derive``): the line type from the case's pipe inputs and
sea water density, and the tensioner total from the case's pipe tensioners. An
axis on a derived value is refused. An axis that sets the water depth (alone
or within a larger section) changes the lay catenary, so the cited line length
no longer applies: it is set to ``None`` and the solver's static solution must
supply it.

A row's ``pipe_tensioners`` lists every winch of the source model on the line
``Pipe`` (E02: two winches of 240 kN), and ``tensioner_set_tension_n`` is their
sum. The source sea state records its spectral directions and spreading
exponent (E03 is short-crested: 5 directions, exponent 24).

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

from digitalmodel.common import validate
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
_LINE_LENGTH_PATH = "structure.line_length_m"
# Row pipe field -> line type field: the inputs of ``line_type``.
_PIPE_INPUTS = {
    "outer_diameter_m": "outer_diameter_m",
    "inner_diameter_m": "inner_diameter_m",
    "steel_density_kg_m3": "steel_density_kg_per_m3",
    "youngs_modulus_pa": "youngs_modulus_pa",
    "poisson_ratio": "poisson_ratio",
    "coating_thickness_m": "coating_thickness_m",
}
# Case values that ``_derive`` writes from other case values; no axis may set them.
_DERIVED_PATHS = tuple(
    [f"line_types.0.{key}" for key in (
        "name", "wall_thickness_m", "smys_pa", "smys_note", "steel_mass_kg_per_m",
        "displaced_mass_kg_per_m", "axial_stiffness_n", "bending_stiffness_n_m2")]
    + ["structure.tensioner_set_tension_n", "structure.tensioner_note", "structure.contents_note"])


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
        if row["pipe"]["coating_thickness_m"] > 0:
            raise CatalogueValidationError(
                "pipe coating thickness above 0 is not modelled by line_type")
        _check_pipe_tensioners(row)
        wave = row["source_environment"]["wave"]
        if (wave["spectral_directions"] == 1) != (wave["spreading_exponent"] is None):
            raise CatalogueValidationError(
                "a spreading exponent is given exactly when the sea has more than one "
                "spectral direction")
        method = row.get("contents_method", "uniform")
        _check_contents(method, row["contents_density_kg_m3"])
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


def _check_contents(method: str, density: float | None) -> None:
    if method == "free_flooding":
        if density is not None:
            raise CatalogueValidationError(
                "free flooding contents take the sea water density; give no contents density")
    elif method == "uniform":
        if density is None:
            raise CatalogueValidationError("uniform contents need a contents density")
        validate.non_negative("contents_density_kg_per_m3", density)
    else:
        raise CatalogueValidationError("contents_method must be uniform or free_flooding")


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


def _check_pipe_tensioners(row: dict[str, Any]) -> None:
    """The row total is the sum of its pipe winches; no winches, no total."""
    winches = row["pipe_tensioners"]
    names = [w["name"] for w in winches]
    if len(names) != len(set(names)):
        raise CatalogueValidationError("pipe tensioner names must be unique within a row")
    total = row["tensioner_set_tension_n"]
    if not winches:
        if total is not None:
            raise CatalogueValidationError(
                "a set tension needs its pipe tensioners: the sum of the pipe tensioners "
                "is not established")
        return
    if total is None or not math.isclose(sum(w["set_tension_n"] for w in winches), total,
                                         rel_tol=1e-12, abs_tol=0.0):
        raise CatalogueValidationError(
            "tensioner_set_tension_n must be the sum of the pipe tensioners")
    if any(arc > row["line_length_m"] for w in winches for arc in w["pipe_arc_lengths_m"]):
        raise CatalogueValidationError(
            "a pipe tensioner connection lies beyond the pipe length (line_length_m)")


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
    """Pipe line type of a row, with closed-form steel section properties.

    Input domain, the row schema's (each a finite real scalar, checked with
    ``digitalmodel.common.validate``): ``pipe.outer_diameter_m`` > 0;
    ``pipe.inner_diameter_m`` > 0 and below the OD; ``pipe.steel_density_kg_m3``,
    ``pipe.youngs_modulus_pa`` and ``seawater_density_kg_m3`` > 0;
    ``pipe.poisson_ratio`` in (0, 0.5); ``pipe.coating_thickness_m`` = 0, because
    the coating is not modelled (a coating would add mass and enlarge the
    displaced diameter). Python and NumPy integers and floats are accepted and
    written as ``float``. Booleans, NumPy booleans, masked entries, NaN,
    infinities, None, dates, times, time spans (``np.timedelta64`` too),
    complex numbers and text are refused.

    Raises:
        ValueError: a field is missing or a value is outside the domain.
        TypeError: a value is not a real scalar.
    """
    try:
        pipe = row["pipe"]
        raw = {key: pipe[key] for key in _PIPE_INPUTS}
        raw_sea = row["seawater_density_kg_m3"]
    except KeyError as exc:
        raise ValueError(f"line_type: the row has no {exc.args[0]}") from None
    od = validate.positive("outer_diameter_m", raw["outer_diameter_m"])
    bore = validate.positive("inner_diameter_m", raw["inner_diameter_m"])
    if bore >= od:
        raise ValueError(f"inner_diameter_m {bore!r} must be below outer_diameter_m {od!r}")
    steel = validate.positive("steel_density_kg_m3", raw["steel_density_kg_m3"])
    e = validate.positive("youngs_modulus_pa", raw["youngs_modulus_pa"])
    poisson = validate.in_range("poisson_ratio", raw["poisson_ratio"], 0.0, 0.5,
                                low_inclusive=False, high_inclusive=False)
    coating = validate.non_negative("coating_thickness_m", raw["coating_thickness_m"])
    if coating > 0:
        raise ValueError(f"coating_thickness_m {coating!r}: a coating is not modelled; "
                         "the displaced mass would omit it")
    sea = validate.positive("seawater_density_kg_m3", raw_sea)
    area = math.pi / 4.0 * (od**2 - bore**2)
    return {
        "name": f"{row['id']}-pipe",
        "outer_diameter_m": od,
        "inner_diameter_m": bore,
        "wall_thickness_m": (od - bore) / 2.0,
        "coating_thickness_m": coating,
        "steel_density_kg_per_m3": steel,
        "youngs_modulus_pa": e,
        "poisson_ratio": poisson,
        "smys_pa": None,
        "smys_note": "not established: the source example gives no steel grade",
        "steel_mass_kg_per_m": steel * area,
        "displaced_mass_kg_per_m": sea * math.pi / 4.0 * od**2,
        "axial_stiffness_n": e * area,
        "bending_stiffness_n_m2": e * math.pi / 64.0 * (od**4 - bore**4),
    }


def _tension_fields(winches: Any, pipe_length: Any) -> tuple[float | None, str]:
    """Total set tension of the pipe tensioners and its note (one place for both).

    Input domain: ``winches`` a list of mappings, each with a name (non-empty
    text, unique in the list), ``set_tension_n`` > 0 and ``pipe_arc_lengths_m``
    a non-empty one-dimensional list of arc lengths in [0, ``pipe_length``];
    ``pipe_length`` > 0, checked only when there are winches. Scalars are
    checked with ``digitalmodel.common.validate``.
    """
    if not isinstance(winches, list):
        raise TypeError(f"pipe_tensioners must be a list of winches, got {winches!r}")
    if not winches:
        return None, "not established: the source example fixes the pipe end on the vessel"
    length = validate.positive("line_length_m", pipe_length)
    total = 0.0
    names = []
    for index, winch in enumerate(winches):
        where = f"pipe_tensioners.{index}"
        if not isinstance(winch, dict):
            raise TypeError(f"{where} must be a mapping, got {winch!r}")
        name = winch["name"]
        if not isinstance(name, str) or not name.strip():
            raise ValueError(f"{where}.name must be non-empty text, got {name!r}")
        names.append(name)
        total += validate.positive(f"{where}.set_tension_n", winch["set_tension_n"])
        arcs = validate.non_negative_values(f"{where}.pipe_arc_lengths_m",
                                            winch["pipe_arc_lengths_m"])
        if arcs.ndim != 1 or arcs.size == 0:
            raise ValueError(f"{where}.pipe_arc_lengths_m must list at least one pipe "
                             "connection arc length")
        if (arcs > length).any():
            raise ValueError(f"{where}.pipe_arc_lengths_m: a connection at "
                             f"{float(arcs.max())!r} m lies beyond the pipe length {length!r} m")
    if len(set(names)) != len(names):
        raise ValueError("pipe_tensioners: winch names must be unique; a repeated winch "
                         "would be counted twice in the total")
    count = len(winches)
    what = "winch set tension" if count == 1 else f"sum of the set tensions of {count} pipe winches"
    return total, (f"{what} (pipe_tensioners) in the source example's final stage, "
                   "not a capacity")


def _wave(source: dict[str, Any]) -> dict[str, Any]:
    """Case-spec wave of a row: the spreading exponent only where one applies."""
    return {k: v for k, v in source.items() if not (k == "spreading_exponent" and v is None)}


def _source(row: dict[str, Any]) -> str:
    citation = row["citation"]
    return f"{citation['publisher']}, {citation['title']}; {citation['page']}"


def base_case_spec(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Write one catalogue row as a solver-neutral case spec."""
    row = pipelay_row(row_id, directory)
    source_env = row["source_environment"]
    winches = [dict(w, pipe_arc_lengths_m=list(w["pipe_arc_lengths_m"]))
               for w in row["pipe_tensioners"]]
    tension, tension_note = _tension_fields(winches, row["line_length_m"])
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
            "tensioner_note": tension_note,
            "pipe_tensioners": winches,
            "contents_method": row["contents_method"],
            "contents_density_kg_per_m3": row["contents_density_kg_m3"],
            **({"contents_note": "free flooding: sea water below the surface, empty above it"}
               if row["contents_method"] == "free_flooding" else {}),
        },
        "line_types": [line_type(row)],
        "environment": {
            "water_depth_m": row["water_depth_m"],
            "seawater_density_kg_per_m3": row["seawater_density_kg_m3"],
            "wave": _wave(source_env["wave"]),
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
    ``parameters`` and its basis status is ``synthetic``. After the expansion
    each case's dependent values are derived again from its own inputs
    (``_derive``), so no axis leaves a stale value.

    Input domain of each case (the row schema's; finite real scalars checked
    with ``digitalmodel.common.validate``, which refuses booleans, NumPy
    booleans, masked entries, NaN, None, dates, times, time spans, complex
    numbers and text; ``full_factorial`` refuses them in the axis values
    first): water depth, sea water density, Hs and Tz > 0; wave and current
    directions finite; current speed >= 0; the wave ``type`` non-blank text,
    and ``jonswap_parameters``, when given, non-blank text (absent, the solver
    writer sets them); ``spectral_directions``, when given, a whole number
    >= 1, with a spreading exponent > 0 exactly when it is given and above 1.
    A wave without ``spectral_directions`` is long-crested (one direction), so
    it may not carry a spreading exponent; the four-key wave ``type``,
    ``hs_m``, ``tz_s``, ``direction_deg`` stays valid.
    Uniform contents require a nonnegative density and free flooding takes
    no density. The line type inputs follow ``line_type``. Each pipe tensioner
    needs positive set tension, a unique name and a non-empty list of connection
    arc lengths in [0, line length] (before a depth axis drops the length).
    No two axes may overlap (one path a part of the
    other, such as ``structure.pipe_tensioners`` and
    ``structure.pipe_tensioners.0.set_tension_n``). Python and NumPy integers
    are accepted. A missing required field is refused; the optional ones are
    ``spectral_directions``, ``spreading_exponent`` (as above) and
    ``jonswap_parameters``.

    Raises:
        CaseSpecError: from ``full_factorial`` (empty or malformed axes).
        ValueError: an axis on a derived value, overlapping axes, a missing
            field or a value outside the domain.
        TypeError: a value is not a real scalar.
    """
    if isinstance(axes, dict):
        for path in axes:
            for derived in _DERIVED_PATHS:
                if isinstance(path, str) and _overlaps(path, derived):
                    raise ValueError(
                        f"axis {path!r} sets the derived value {derived!r}; vary its inputs "
                        "instead (pipe dimensions, densities, modulus, pipe tensioners)")
        paths = [path for path in axes if isinstance(path, str)]
        for index, first in enumerate(paths):
            for second in paths[index + 1:]:
                if _overlaps(first, second):
                    raise ValueError(
                        f"axes {first!r} and {second!r} overlap: one sets a part of the "
                        "other, so the case value would depend on the order they are set")
    base = base_case_spec(row_id, directory)
    if "explicit_support_arc" in base["structure"] and any(
        isinstance(path, str) and (path == "structure" or path.startswith("structure.explicit_support_arc"))
        for path in axes
    ):
        raise ValueError("the derived explicit support arc cannot be varied independently")
    base["basis"] = {
        "status": "synthetic",
        "statement": (f"parametric variation of cited row {row_id}; the values in parameters "
                      "are study axes chosen by the caller, not cited values"),
    }
    cases = full_factorial(base, axes)
    depth_varied = any(_overlaps(path, target) for path in axes for target in _GEOMETRY_PATHS)
    length_varied = any(_overlaps(path, _LINE_LENGTH_PATH) for path in axes)
    for case in cases:
        _derive(case, row_id, drop_length=depth_varied and not length_varied)
        validate_case_spec(case)
    return cases


def _overlaps(path: str, target: str) -> bool:
    """True when setting ``path`` sets ``target`` or a part of it, or the reverse."""
    return (path == target or target.startswith(path + ".")
            or path.startswith(target + "."))


def _derive(case: dict[str, Any], row_id: str, *, drop_length: bool) -> None:
    """Check one case's inputs and write its dependent values from them."""
    where = f"case {case['case_id']}"
    try:
        env = case["environment"]
        wave, current = env["wave"], env["current"]
        validate.positive("environment.water_depth_m", env["water_depth_m"])
        validate.positive("environment.seawater_density_kg_per_m3",
                          env["seawater_density_kg_per_m3"])
        validate.positive("environment.wave.hs_m", wave["hs_m"])
        validate.positive("environment.wave.tz_s", wave["tz_s"])
        validate.finite("environment.wave.direction_deg", wave["direction_deg"])
        validate.non_negative("environment.current.reference_speed_m_per_s",
                              current["reference_speed_m_per_s"])
        validate.finite("environment.current.direction_deg", current["direction_deg"])
        _check_wave_text("environment.wave.type", wave["type"])
        if "jonswap_parameters" in wave:
            _check_wave_text("environment.wave.jonswap_parameters",
                             wave["jonswap_parameters"])
        directions = 1.0
        if "spectral_directions" in wave:
            directions = validate.positive("environment.wave.spectral_directions",
                                           wave["spectral_directions"])
            if not directions.is_integer():
                raise ValueError("environment.wave.spectral_directions must be a whole number")
        if (directions > 1) != ("spreading_exponent" in wave):
            raise ValueError("environment.wave.spreading_exponent is given exactly when "
                             "spectral_directions is given and above 1")
        if directions > 1:
            validate.positive("environment.wave.spreading_exponent",
                              wave["spreading_exponent"])
        pipe = case["line_types"][0]
        row = {"id": row_id,
               "pipe": {key: pipe[name] for key, name in _PIPE_INPUTS.items()},
               "seawater_density_kg_m3": env["seawater_density_kg_per_m3"]}
        structure = case["structure"]
        _check_contents(structure["contents_method"], structure["contents_density_kg_per_m3"])
        if structure["contents_method"] == "uniform":
            structure.pop("contents_note", None)
        tension, note = _tension_fields(structure["pipe_tensioners"],
                                        structure["line_length_m"])
    except KeyError as exc:
        raise ValueError(f"{where}: no field {exc.args[0]!r}") from None
    except TypeError as exc:
        raise TypeError(f"{where}: {exc}") from None
    except ValueError as exc:
        raise ValueError(f"{where}: {exc}") from None
    try:
        case["line_types"][0] = line_type(row)
    except TypeError as exc:
        raise TypeError(f"{where}: line type: {exc}") from None
    except ValueError as exc:
        raise ValueError(f"{where}: line type: {exc}") from None
    structure["tensioner_set_tension_n"] = tension
    structure["tensioner_note"] = note
    if drop_length:
        structure["line_length_m"] = None
        structure["line_length_note"] = (
            "not established: water depth is varied, so the solver's static lay "
            "catenary must set the length")


def _check_wave_text(name: str, value: Any) -> None:
    """A wave text field: a ``str`` with a non-blank value (no number, None or NaN)."""
    if not isinstance(value, str):
        raise TypeError(f"{name} must be text, got {type(value).__name__}")
    if not value.strip():
        raise ValueError(f"{name} must not be blank")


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
    ``equipment.support_types`` entries (``support_type_blocks``), with the
    source normal and shear stiffness. The source z offset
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
    notes.append("support stiffness is copied unconverted from the source (both models "
                 "use UnitsSystem SI); its per-length or per-contact basis is not established")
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
    in the source units (m, deg), and ``normal_stiffness`` and
    ``shear_stiffness``: the source ``NormalStiffness`` and ``ShearStiffness``,
    unconverted. Source and generated model both use UnitsSystem SI, so the
    numbers mean the same there; their per-length basis is not established.
    """
    blocks = []
    for support in pipelay_row(row_id, directory)["support_types"]:
        block = {"name": support["name"], "geometry": support["geometry"],
                 "diameter": support["diameter_m"],
                 "normal_stiffness": support["normal_stiffness_model_units"],
                 "shear_stiffness": support["shear_stiffness_model_units"]}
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

    ``tension_value`` is the row's total pipe hold-back in kN (N / 1000): the
    sum of the final-stage set tensions of every source winch on the pipe (E02:
    ``Pipe Tensioner1`` and ``Pipe Tensioner2``, 2 x 240 = 480 kN). The
    generator writes one tensioner, so a row with more than one pipe winch is
    written as one tensioner of their sum. That is an approximation of the
    source, not an equivalent: the source connects its winches to the pipe at
    End A arc lengths 20 and 30 m (E02), while the generator's winch
    (``builders/winch_builder.py``) connects at End A, so the pipe between the
    vessel end and the last winch is not loaded as in the source. Orcina's E02
    description (``E02 Rigid hinged stinger.pdf``, pages 2 and 3) states that
    one winch applying twice the force "would produce very similar results";
    it does not state that they are the same. The capacity is not established in any row, so
    ``capacity_kn`` is left out and the generator reports the capacity check
    as ``NOT_EVALUATED``.

    Raises:
        ValueError: the row's source example fixes the pipe end on the vessel.
    """
    row = pipelay_row(row_id, directory)
    tension = row["tensioner_set_tension_n"]
    if tension is None:
        raise ValueError(f"row {row_id!r}: tension not established; the source example "
                         "fixes the pipe end on the vessel")
    winches = row["pipe_tensioners"]
    setpoint = ("the sum of the source winch set tensions" if len(winches) > 1
                else "the source winch set tension")
    notes = [f"tension is {setpoint} in their final stage, not a capacity"
             if len(winches) > 1 else
             f"tension is {setpoint} in its final stage, not a capacity",
             "tensioner capacity is not established; the capacity check is not evaluated"]
    if len(winches) > 1:
        parts = ", ".join(
            f"{w['name']} {w['set_tension_n'] / 1000.0:g} kN at End A arc "
            f"{'/'.join(f'{a:g}' for a in w['pipe_arc_lengths_m'])} m" for w in winches)
        notes.insert(0, f"tension is the sum of {len(winches)} source pipe winches ({parts}); "
                        "the generator writes one tensioner of that sum")
    return {
        "tensioner": {"tension_value": _check_writable(tension, "set tension") / 1000.0},
        "notes": notes,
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
