"""Fixed offshore wind reference supports: cited catalogue and solver-neutral case specs (#7306).

The catalogue in ``data/fixed_wind_supports/`` holds public reference designs
as numbers with their file and key locators:

- IEA Wind 15 MW monopile (IEA Wind TCP Task 37, IEA-15-240-RWT repository,
  windIO ontology file and the monopile OpenFAST model, Apache-2.0);
- NREL 5 MW on the OC3 monopile, as modelled in the OpenFAST regression test
  ``5MW_OC3Mnpl_DLL_WTurb_WavesIrr`` (pile only, clamped at the mudline).

``load_supports`` validates the files against ``schema.json`` and resolves
every citation. ``section_properties`` gives the thin-walled tube area, second
moment of area, mass per length and bending stiffness of one section
(``A = pi (D^2 - d^2) / 4``, ``I = pi (D^4 - d^4) / 64``, ``d = D - 2 t``).
``expand_cases`` turns rows x sea states x headings into solver-neutral case
specs (geometry, materials, environment, soil, load case). The sea states are
the caller's inputs; the catalogue holds no site metocean data.

The OC4 jacket is a space frame and lives in ``jacket_frames``.

Not covered: other designs, tower properties, soil and
pile-soil springs (``not established`` in every case) and an OrcaFlex writer:
the modular generator has no builder for a fixed support yet.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any, Iterable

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

DATABASE = "fixed_wind_supports"
DEFAULT_DIRECTORY = Path(__file__).resolve().parents[3] / "data" / DATABASE


def load_supports(directory: str | Path = DEFAULT_DIRECTORY, *,
                  allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation`` and ``water_depth_citation``.

    Raises:
        CatalogueValidationError: files, schema, geometry or citations fail.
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
        for key in (row["citation_id"], row["water_depth_citation_id"]):
            if key not in citations:
                raise CatalogueValidationError("unresolved row citation")
            used.add(key)
            _citation_address(citations[key]["url"])
        citation = citations[row["citation_id"]]
        synthetic = citation["source_class"] == "synthetic_fixture"
        if synthetic != (row["status"] == "synthetic"):
            raise CatalogueValidationError("synthetic row and citation status disagree")
        if synthetic and not allow_synthetic:
            raise CatalogueValidationError("synthetic rows require explicit opt-in")
        _check_sections(row)
        result.append({**row, "citation": citation,
                       "water_depth_citation": citations[row["water_depth_citation_id"]]})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def _check_sections(row: dict[str, Any]) -> None:
    sections = row["sections"]
    for section in sections:
        if section["z_top_m"] <= section["z_bottom_m"]:
            raise CatalogueValidationError(f"{row['id']}: section top must be above its bottom")
        if 2 * section["wall_thickness_m"] >= section["outer_diameter_m"]:
            raise CatalogueValidationError(f"{row['id']}: wall exceeds the radius")
    for lower, upper in zip(sections, sections[1:]):
        if lower["z_top_m"] != upper["z_bottom_m"]:
            raise CatalogueValidationError(f"{row['id']}: sections are not contiguous")
    toe = row["pile_toe_z_m"]
    if toe is not None and toe != sections[0]["z_bottom_m"]:
        raise CatalogueValidationError(f"{row['id']}: pile toe is not the lowest section bottom")


def _positive(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive")
    return float(value)


def section_properties(outer_diameter_m: float, wall_thickness_m: float, *,
                       youngs_modulus_pa: float, density_kg_m3: float) -> dict[str, float]:
    """Area (m2), second moment (m4), mass per length (kg/m) and EI (N m2) of a tube."""
    diameter = _positive("outer_diameter_m", outer_diameter_m)
    wall = _positive("wall_thickness_m", wall_thickness_m)
    if 2 * wall >= diameter:
        raise ValueError("wall_thickness_m must be less than the outer radius")
    inner = diameter - 2 * wall
    area = math.pi * (diameter**2 - inner**2) / 4
    second_moment = math.pi * (diameter**4 - inner**4) / 64
    youngs = _positive("youngs_modulus_pa", youngs_modulus_pa)
    density = _positive("density_kg_m3", density_kg_m3)
    return {"area_m2": area, "second_moment_m4": second_moment,
            "mass_per_length_kg_m": area * density,
            "bending_stiffness_nm2": youngs * second_moment}


def _headings(values: Iterable[float]) -> list[float]:
    values = list(values)
    if not values:
        raise ValueError("headings_deg must not be empty")
    for value in values:
        if (isinstance(value, bool) or not isinstance(value, (int, float))
                or not math.isfinite(value) or not 0.0 <= value < 360.0):
            raise ValueError("headings must be finite and in [0, 360) degrees")
    if len(set(values)) != len(values):
        raise ValueError("headings must be unique")
    return [float(value) for value in values]


def _sea_states(states: list[dict[str, Any]]) -> list[dict[str, Any]]:
    if not states:
        raise ValueError("sea_states must not be empty")
    names = [state.get("name") for state in states]
    if len(set(names)) != len(names) or not all(isinstance(n, str) and n for n in names):
        raise ValueError("sea_states need unique non-empty names")
    for state in states:
        for key in ("hs_m", "tp_s", "gamma"):
            _positive(f"{state['name']}.{key}", state.get(key))
        if not isinstance(state.get("source"), str) or not state["source"].strip():
            raise ValueError(f"{state['name']}: give the source of the sea state")
    return states


def _tag(value: float) -> str:
    return f"{value:g}".replace(".", "p")


def expand_cases(rows: list[dict[str, Any]], *, sea_states: list[dict[str, Any]],
                 headings_deg: Iterable[float]) -> list[dict[str, Any]]:
    """Expand rows x sea states x headings into solver-neutral case specs.

    Each sea state gives ``name``, ``hs_m``, ``tp_s``, ``gamma`` and ``source``
    (a parametric input is named as such). Order: row, sea state, heading.
    """
    states = _sea_states(sea_states)
    headings = _headings(headings_deg)
    cases = []
    for row in rows:
        material = row["material"]
        sections = []
        for section in row["sections"]:
            props = section_properties(section["outer_diameter_m"], section["wall_thickness_m"],
                                       youngs_modulus_pa=material["youngs_modulus_pa"],
                                       density_kg_m3=material["density_kg_m3"])
            sections.append({**section, **props})
        mudline = -row["water_depth_m"]
        toe = row["pile_toe_z_m"]
        for state in states:
            for heading in headings:
                cases.append({
                    "case_id": f"{row['id']}_{state['name']}_h{_tag(heading)}",
                    "geometry": {"type": "fixed_wind_support",
                                 "support_type": row["support_type"],
                                 "turbine": row["turbine"],
                                 "sections": sections,
                                 "mudline_z_m": mudline,
                                 "pile_toe_z_m": toe,
                                 "embedded_length_m": None if toe is None else mudline - toe,
                                 "transition_piece_mass_kg": row["transition_piece_mass_kg"],
                                 "outfitting_factor": row["outfitting_factor"]},
                    "materials": {"steel": dict(material)},
                    "environment": {
                        "water_depth_m": row["water_depth_m"],
                        "waves": {"type": "jonswap", "hs_m": state["hs_m"],
                                  "tp_s": state["tp_s"], "gamma": state["gamma"],
                                  "heading_deg": heading},
                        "sea_state_source": state["source"],
                        "current": "not included",
                    },
                    "soil": {"status": "not established",
                             "note": "soil and pile-soil springs are not part of the cited files"},
                    "load_case": {"type": "wave", "sea_state": state["name"]},
                    "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                                "water_depth_citation_id": row["water_depth_citation_id"],
                                "locator": row["locator"]},
                    "gaps": row["gaps"],
                })
    return cases
