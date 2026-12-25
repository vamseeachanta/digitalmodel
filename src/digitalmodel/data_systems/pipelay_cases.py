# ABOUTME: S-lay pipelay rows from data/pipelay_installation as solver-neutral case specs (#7300).
# ABOUTME: Pipe section properties by closed form; parametric matrices via parametrics.case_spec.
"""Pipelay installation case specs from the cited catalogue (#7300).

Rows come from ``data/pipelay_installation`` only: the public Orcina E-series
S-lay example models (E01 to E04) held in ``docs/domains/orcaflex/examples/modular/``,
converted from the OrcaFlex SI unit system (m, te, kN) to m, kg and N. See the
catalogue's ``sources.yml``.

``load_pipelay_installation`` validates the files and joins each row to its
citation. ``base_case_spec`` writes one row as a solver-neutral case spec with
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

Not covered (see #7300): tensioner capacity, ramp angle, stinger radius of
the explicit-geometry stinger (E01 variant, 13 explicit supports), of
the frame-built stinger (E03, supports on frame lines) and of the articulated
stinger (E04, roller boxes with explicit supports), steel grade, J-lay and reel-lay rows, and a
writer to the OrcaFlex modular generator's S-lay schema
(``solvers/orcaflex/modular_generator/schema/equipment.py`` ``Stinger`` and
``Tensioner``), which needs the stinger roller layout the catalogue does not
hold.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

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
        result.append({**row, "contents_method": method, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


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
            **({"explicit_support_count": row["explicit_support_count"]}
               if "explicit_support_count" in row else {}),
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
