"""Jacket space frames for fixed offshore wind: cited catalogue and neutral case specs (#7306).

The catalogue in ``data/jacket_frames/`` holds public reference jackets as
joints, members and circular cross-sections, each row tied to its model file:

- NREL 5 MW on the OC4 jacket, as modelled in the OpenFAST regression test
  ``5MW_OC4Jckt_DLL_WTurb_WavesIrr_MGrowth`` (SubDyn file, Apache-2.0). Its
  PropSet 5 is the grouted pile-leg connection written as one equivalent tube
  (file header); its mass is the file's equivalent, not a steel mass.

``parse_subdyn_frame`` reads the joint, reaction, interface, member and
circular cross-section tables of a SubDyn input file and checks each table
count. ``load_frames`` validates the catalogue against ``schema.json``,
resolves citations and checks that every member names existing joints and
cross-sections. ``frame_summary`` gives member lengths and the frame mass
(sum of length x ``pi (D^2 - d^2) / 4`` x density, ``d = D - 2 t``, using the
same cross-section at both ends of each member; no marine growth, flooding or
concentrated masses). ``expand_frame_cases`` turns rows x sea states x
headings into solver-neutral case specs; the sea states are caller inputs.

Not covered: hydrodynamic coefficients and marine growth (HydroDyn file),
the transition piece and tower, soil and pile-soil springs (``not
established`` in every case) and a solver writer.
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
from digitalmodel.wind_energy.fixed_support_cases import _headings, _sea_states, _tag

DATABASE = "jacket_frames"
DEFAULT_DIRECTORY = Path(__file__).resolve().parents[3] / "data" / DATABASE

# SubDyn table: (count keyword, number of columns read, header lines after the count line)
_TABLES = {
    "joints": ("NJoints", 4, 2),
    "reaction_joints": ("NReact", 7, 2),
    "interface_joints": ("NInterf", 1, 2),
    "members": ("NMembers", 5, 2),
    "cross_sections": ("NPropSetsCyl", 6, 2),
}


def _table(lines: list[str], keyword: str, columns: int, header: int) -> list[list[str]]:
    for index, line in enumerate(lines):
        parts = line.split()
        if len(parts) >= 2 and parts[1] == keyword:
            count = int(parts[0])
            start = index + 1 + header
            rows = [lines[i].split() for i in range(start, start + count) if i < len(lines)]
            if len(rows) != count or any(len(r) < columns or not r[0].lstrip("-").isdigit()
                                         for r in rows):
                raise ValueError(f"{keyword}: table has fewer rows than its count {count}")
            follower = lines[start + count].split() if start + count < len(lines) else []
            if follower and follower[0].isdigit() and len(follower) >= columns:
                raise ValueError(f"{keyword}: table has more rows than its count {count}")
            return [r[:columns] for r in rows]
    raise ValueError(f"{keyword}: table not found")


def parse_subdyn_frame(text: str) -> dict[str, Any]:
    """Return joints, members, circular cross-sections, reaction and interface joints.

    Raises:
        ValueError: a table is missing or its row count disagrees with its count line.
    """
    lines = text.splitlines()
    tables = {name: _table(lines, *spec) for name, spec in _TABLES.items()}
    # SubDyn v4.0.5 NReact specifies three translation and three rotation flags.
    for reaction in tables["reaction_joints"]:
        if reaction[1:] != ["1"] * 6:
            raise ValueError(f"NReact joint {reaction[0]}: only clamped supports are supported")
    return {
        "joints": [{"id": int(r[0]), "x_m": float(r[1]), "y_m": float(r[2]),
                    "z_m": float(r[3])} for r in tables["joints"]],
        "members": [{"id": int(r[0]), "joint_1": int(r[1]), "joint_2": int(r[2]),
                     "section_1": int(r[3]), "section_2": int(r[4])}
                    for r in tables["members"]],
        "cross_sections": [{"id": int(r[0]), "youngs_modulus_pa": float(r[1]),
                            "shear_modulus_pa": float(r[2]), "density_kg_m3": float(r[3]),
                            "outer_diameter_m": float(r[4]), "wall_thickness_m": float(r[5])}
                           for r in tables["cross_sections"]],
        "reaction_joints": [int(r[0]) for r in tables["reaction_joints"]],
        "interface_joints": [int(r[0]) for r in tables["interface_joints"]],
    }


def load_frames(directory: str | Path = DEFAULT_DIRECTORY, *,
                allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation`` and ``water_depth_citation``.

    Raises:
        CatalogueValidationError: files, schema, topology or citations fail.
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
        _check_topology(row)
        result.append({**row, "citation": citation,
                       "water_depth_citation": citations[row["water_depth_citation_id"]]})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def _ids(items: list[dict[str, Any]], what: str, row_id: str) -> set[int]:
    ids = [item["id"] for item in items]
    if len(set(ids)) != len(ids):
        raise CatalogueValidationError(f"{row_id}: duplicate {what} id")
    return set(ids)


def _check_topology(row: dict[str, Any]) -> None:
    row_id = row["id"]
    joints = _ids(row["joints"], "joint", row_id)
    sections = _ids(row["cross_sections"], "cross-section", row_id)
    _ids(row["members"], "member", row_id)
    points = {j["id"]: (j["x_m"], j["y_m"], j["z_m"]) for j in row["joints"]}
    for member in row["members"]:
        ends = (member["joint_1"], member["joint_2"])
        if not set(ends) <= joints:
            raise CatalogueValidationError(f"{row_id}: member {member['id']} names a missing joint")
        if not {member["section_1"], member["section_2"]} <= sections:
            raise CatalogueValidationError(
                f"{row_id}: member {member['id']} names a missing cross-section")
        if math.dist(points[ends[0]], points[ends[1]]) <= 0:
            raise CatalogueValidationError(f"{row_id}: member {member['id']} has zero length")
    for section in row["cross_sections"]:
        if 2 * section["wall_thickness_m"] > section["outer_diameter_m"]:
            raise CatalogueValidationError(f"{row_id}: cross-section {section['id']} wall exceeds the radius")
    for key in ("reaction_joints", "interface_joints"):
        if not set(row[key]) <= joints:
            raise CatalogueValidationError(f"{row_id}: {key} names a missing joint")


def frame_summary(frame: dict[str, Any]) -> dict[str, Any]:
    """Member lengths (m, member order), total length (m), mass (kg) and mass by cross-section."""
    points = {j["id"]: (j["x_m"], j["y_m"], j["z_m"]) for j in frame["joints"]}
    sections = {s["id"]: s for s in frame["cross_sections"]}
    lengths = []
    by_section: dict[int, float] = {}
    for member in frame["members"]:
        length = math.dist(points[member["joint_1"]], points[member["joint_2"]])
        if member["section_1"] != member["section_2"]:
            raise ValueError(f"member {member['id']}: tapered sections are unsupported for mass")
        section = sections[member["section_1"]]
        diameter, wall = section["outer_diameter_m"], section["wall_thickness_m"]
        area = math.pi * (diameter**2 - (diameter - 2 * wall) ** 2) / 4
        lengths.append(length)
        by_section[section["id"]] = (by_section.get(section["id"], 0.0)
                                     + length * area * section["density_kg_m3"])
    return {"member_lengths_m": lengths, "total_member_length_m": sum(lengths),
            "mass_kg": sum(by_section.values()),
            "mass_by_cross_section_kg": dict(sorted(by_section.items()))}


def expand_frame_cases(rows: list[dict[str, Any]], *, sea_states: list[dict[str, Any]],
                       headings_deg: Iterable[float]) -> list[dict[str, Any]]:
    """Expand rows x sea states x headings into solver-neutral space-frame case specs.

    Each sea state gives ``name``, ``hs_m``, ``tp_s``, ``gamma`` and ``source``
    (a parametric input is named as such). Order: row, sea state, heading.
    """
    states = _sea_states(sea_states)
    headings = _headings(headings_deg)
    cases = []
    for row in rows:
        summary = frame_summary(row)
        for state in states:
            for heading in headings:
                cases.append({
                    "case_id": f"{row['id']}_{state['name']}_h{_tag(heading)}",
                    "geometry": {"type": "space_frame",
                                 "support_type": row["support_type"],
                                 "turbine": row["turbine"],
                                 "joints": row["joints"],
                                 "members": row["members"],
                                 "cross_sections": row["cross_sections"],
                                 "supports": {"reaction_joints": row["reaction_joints"],
                                              "fixity": "clamped",
                                              "interface_joints": row["interface_joints"]},
                                 "mudline_z_m": -row["water_depth_m"],
                                 "frame_mass_kg": summary["mass_kg"]},
                    "materials": {"cross_sections": "per cross-section (E, G, density)"},
                    "environment": {
                        "water_depth_m": row["water_depth_m"],
                        "waves": {"type": "jonswap", "hs_m": state["hs_m"],
                                  "tp_s": state["tp_s"], "gamma": state["gamma"],
                                  "heading_deg": heading},
                        "sea_state_source": state["source"],
                        "current": "not included",
                    },
                    "soil": {"status": "not established",
                             "note": "the cited model clamps the reaction joints; no soil data"},
                    "load_case": {"type": "wave", "sea_state": state["name"]},
                    "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                                "water_depth_citation_id": row["water_depth_citation_id"],
                                "locator": row["locator"]},
                    "gaps": row["gaps"],
                })
    return cases
