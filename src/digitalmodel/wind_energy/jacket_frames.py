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
same cross-section at both ends of each member; no joint-overlap correction or
concentrated masses). When a row has its ``hydrodynamics`` block, the summary
also gives the marine-growth and flooded (fill-fluid) masses by the HydroDyn
rules (OpenFAST HydroDyn input-file guide, 4.11.2.3.10 Filled Members and
4.11.2.3.11 Marine Growth): growth thickness and density are interpolated
linearly between the depth rows and are zero outside the band they bound,
only on members listed in the block, and not on member ends; a filled member
holds fluid of diameter ``D - 2 t`` from its lower joint up to the fill level.
These are exact integrals along each member, not HydroDyn's node
discretisation. ``expand_frame_cases`` turns rows x sea states x
headings into solver-neutral case specs; the sea states are caller inputs.

``parse_hydrodyn_members`` reads the HydroDyn file of the same model: the
simple (model 1) cylindrical-member coefficients, the axial coefficient sets
(Cd, Ca, Cp; the AxFDMod, AxVnCOff and AxFDLoFSc switch columns are not
stored), each member's coefficient model, the flooded-member groups and
the marine-growth depth table. Depth-based and member-based coefficient
tables (MCoefMod 2 and 3) are refused, not read. A row's optional
``hydrodynamics`` block holds these values with its own citation; the loader
checks that every hydrodynamic member joins the same two joints as a frame
member (HydroDyn may write them in the other order) and that every filled
member exists. The cases carry the block unchanged.

A row's optional ``tower`` block holds the ElastoDyn distributed tower
properties (read with ``fixed_support_cases.tower_properties``; its base
must meet the highest interface joint) and ``platform_mass`` the ElastoDyn
rigid platform mass and inertias, each with its citation.

Not covered: the transition piece as a structure, soil and pile-soil springs (``not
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
from digitalmodel.wind_energy.fixed_support_cases import (
    _headings,
    _sea_states,
    _tag,
    tower_properties,
)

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


_SIMPLE = ("cd", "cd_mg", "ca", "ca_mg", "cp", "cp_mg", "ax_cd", "ax_cd_mg", "ax_ca",
           "ax_ca_mg", "ax_cp", "ax_cp_mg", "cb", "cb_mg")
_SIMPLE_HEADER = ("SimplCd", "SimplCdMG", "SimplCa", "SimplCaMG", "SimplCp", "SimplCpMG",
                  "SimplAxCd", "SimplAxCdMG", "SimplAxCa", "SimplAxCaMG", "SimplAxCp",
                  "SimplAxCpMG", "SimplCb", "SimplCbMG")


def _count_line(lines: list[str], keyword: str) -> int:
    for index, line in enumerate(lines):
        parts = line.split()
        if len(parts) >= 2 and parts[1] == keyword:
            return index
    raise ValueError(f"{keyword}: table not found")


def parse_hydrodyn_members(text: str) -> dict[str, Any]:
    """Return HydroDyn member coefficients, flooding and marine growth of a Morison model.

    Raises:
        ValueError: a table is missing, a count disagrees with its rows, or a
            member uses a coefficient model other than the simple table (1).
    """
    lines = text.splitlines()
    joints = _table(lines, "NJoints", 4, 2)
    sections = _table(lines, "NPropSetsCyl", 3, 2)
    axial = _table(lines, "NAxCoef", 4, 2)
    for index, line in enumerate(lines):
        if "SIMPLE CYLINDRICAL-MEMBER HYDRODYNAMIC COEFFICIENTS" in line:
            header, values = lines[index + 1].split(), lines[index + 3].split()
            break
    else:
        raise ValueError("SIMPLE CYLINDRICAL-MEMBER HYDRODYNAMIC COEFFICIENTS: table not found")
    if tuple(header) != _SIMPLE_HEADER or len(values) != len(_SIMPLE):
        raise ValueError("simple cylindrical coefficients: unexpected columns")
    start = _count_line(lines, "NMembers")
    member_header = lines[start + 1].split()
    column = {name: member_header.index(name) for name in
              ("MemberID", "MJointID1", "MJointID2", "MCoefMod")}
    members = []
    for row in _table(lines, "NMembers", max(column.values()) + 1, 2):
        if row[column["MCoefMod"]] != "1":
            raise ValueError(f"member {row[0]}: MCoefMod {row[column['MCoefMod']]} "
                             "(depth- or member-based coefficients) is not read")
        members.append({"id": int(row[column["MemberID"]]),
                        "joint_1": int(row[column["MJointID1"]]),
                        "joint_2": int(row[column["MJointID2"]]),
                        "coefficient_model": "simple"})
    filled = []
    for i, row in enumerate(_hydro_rows(lines, "NFillGroups")):
        count = int(row[0])
        if len(row) != count + 3:
            raise ValueError(f"fill group {i + 1}: FillNumM {count} disagrees with its list")
        filled.append({"members": [int(v) for v in row[1:count + 1]],
                       "free_surface_z_m": float(row[count + 1]),
                       "fill_density_kg_m3": float(row[count + 2])})
    growth = _hydro_rows(lines, "NMGDepths")
    if any(len(row) < 3 for row in growth):
        raise ValueError("NMGDepths: expected depth, thickness and density")
    return {
        "joints": [{"id": int(r[0]), "x_m": float(r[1]), "y_m": float(r[2]),
                    "z_m": float(r[3])} for r in joints],
        "cross_sections": [{"id": int(r[0]), "outer_diameter_m": float(r[1]),
                            "wall_thickness_m": float(r[2])} for r in sections],
        "simple_coefficients": dict(zip(_SIMPLE, (float(v) for v in values))),
        "axial_coefficients": [{"id": int(r[0]), "cd": float(r[1]), "ca": float(r[2]),
                                "cp": float(r[3])} for r in axial],
        "members": members,
        "filled_members": filled,
        "marine_growth": [{"z_m": float(r[0]), "thickness_m": float(r[1]), "density_kg_m3": float(r[2])}
                          for r in growth],
    }


def _hydro_rows(lines: list[str], keyword: str) -> list[list[str]]:
    """Read the fill or growth section up to the next HydroDyn section divider."""
    start = _count_line(lines, keyword)
    count = int(lines[start].split()[0])
    rows = []
    for line in lines[start + 3:]:  # skip count, column names and units
        if line.lstrip().startswith("---"):
            break
        if line.strip():
            rows.append(line.split())
    if len(rows) != count:
        raise ValueError(f"{keyword}: expected {count} rows, found {len(rows)}")
    return rows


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
        entry = {**row, "citation": citation,
                 "water_depth_citation": citations[row["water_depth_citation_id"]]}
        if "hydrodynamics" in row:
            hydro = row["hydrodynamics"]
            if hydro["citation_id"] not in citations:
                raise CatalogueValidationError("unresolved row citation")
            used.add(hydro["citation_id"])
            _citation_address(citations[hydro["citation_id"]]["url"])
            _check_hydrodynamics(row)
            entry["hydrodynamics"] = {**hydro, "citation": citations[hydro["citation_id"]]}
        for block in ("tower", "platform_mass"):
            if block in row:
                key = row[block]["citation_id"]
                if key not in citations:
                    raise CatalogueValidationError(f"unresolved {block} citation")
                used.add(key)
                _citation_address(citations[key]["url"])
                entry[block] = {**row[block], "citation": citations[key]}
        if "tower" in row:
            _check_tower(row)
        result.append(entry)
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def _check_tower(row: dict[str, Any]) -> None:
    tower = row["tower"]
    interface = set(row["interface_joints"])
    top = max(joint["z_m"] for joint in row["joints"] if joint["id"] in interface)
    if tower["base_z_m"] != top:
        raise CatalogueValidationError(f"{row['id']}: tower base does not meet the interface joints")
    if tower["top_z_m"] <= tower["base_z_m"]:
        raise CatalogueValidationError(f"{row['id']}: tower top must be above its base")
    fractions = [station["height_fraction"] for station in tower["stations"]]
    if fractions[0] != 0.0 or fractions[-1] != 1.0:
        raise CatalogueValidationError(f"{row['id']}: tower stations must run from 0 to 1")
    if any(b <= a for a, b in zip(fractions, fractions[1:])):
        raise CatalogueValidationError(f"{row['id']}: tower stations must increase")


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


def _check_hydrodynamics(row: dict[str, Any]) -> None:
    row_id, hydro = row["id"], row["hydrodynamics"]
    frame = {m["id"]: {m["joint_1"], m["joint_2"]} for m in row["members"]}
    ids = _ids(hydro["members"], "hydrodynamic member", row_id)
    for member in hydro["members"]:
        if frame.get(member["id"]) != {member["joint_1"], member["joint_2"]}:
            raise CatalogueValidationError(
                f"{row_id}: hydrodynamic member {member['id']} does not join the same "
                "joints as the frame member")
    for group in hydro["filled_members"]:
        if not set(group["members"]) <= ids:
            raise CatalogueValidationError(f"{row_id}: filled member not in the model")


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
    summary = {"member_lengths_m": lengths, "total_member_length_m": sum(lengths),
               "mass_kg": sum(by_section.values()),
               "mass_by_cross_section_kg": dict(sorted(by_section.items()))}
    if "hydrodynamics" not in frame:
        summary["marine_growth_mass_kg"] = "not established"
        summary["flooded_mass_kg"] = "not established"
        return summary
    hydro = frame["hydrodynamics"]
    members = {m["id"]: m for m in frame["members"]}
    growth = sorted((g["z_m"], g["thickness_m"], g["density_kg_m3"])
                    for g in hydro["marine_growth"])
    fill = {member_id: group for group in hydro["filled_members"]
            for member_id in group["members"]}
    growth_mass = flooded_mass = 0.0
    for hydro_member in hydro["members"]:
        member = members[hydro_member["id"]]
        a, b = points[member["joint_1"]], points[member["joint_2"]]
        section = sections[member["section_1"]]
        diameter, wall = section["outer_diameter_m"], section["wall_thickness_m"]
        growth_mass += _growth_mass(a, b, diameter, growth)
        group = fill.get(hydro_member["id"])
        if group is not None:
            flooded_mass += (group["fill_density_kg_m3"] * math.pi * (diameter - 2 * wall) ** 2 / 4
                             * _length_below(a, b, group["free_surface_z_m"]))
    summary["marine_growth_mass_kg"] = growth_mass
    summary["flooded_mass_kg"] = flooded_mass
    return summary


def _length_below(a: tuple, b: tuple, level: float) -> float:
    """Member length from its lower joint up to ``level`` (HydroDyn fill rule)."""
    length = math.dist(a, b)
    low, high = sorted((a[2], b[2]))
    if low >= level:
        return 0.0
    if high <= level:
        return length
    return length * (level - low) / (high - low)


def _growth_mass(a: tuple, b: tuple, diameter: float,
                 table: list[tuple[float, float, float]]) -> float:
    """Marine-growth mass on one member: integral of rho pi (D t + t^2) along its length.

    Thickness and density are linear in z within each table interval, so the
    integrand is cubic in the member coordinate and two-point Gauss-Legendre
    quadrature over each interval is exact.
    """
    if len(table) < 2:
        return 0.0
    length = math.dist(a, b)

    def line_mass(z: float) -> float:
        for (z0, t0, r0), (z1, t1, r1) in zip(table, table[1:]):
            if z0 <= z <= z1 and z1 > z0:
                f = (z - z0) / (z1 - z0)
                t, rho = t0 + f * (t1 - t0), r0 + f * (r1 - r0)
                return rho * math.pi * (diameter * t + t * t)
        return 0.0

    za, zb = a[2], b[2]
    if za == zb:
        return length * line_mass(za) if table[0][0] <= za <= table[-1][0] else 0.0
    total = 0.0
    for (z0, _, _), (z1, _, _) in zip(table, table[1:]):
        # Parameter range of the member (0 at a, 1 at b) inside this interval.
        s0, s1 = sorted(((z0 - za) / (zb - za), (z1 - za) / (zb - za)))
        s0, s1 = max(s0, 0.0), min(s1, 1.0)
        if s1 <= s0:
            continue
        half, mid = (s1 - s0) / 2, (s1 + s0) / 2
        for node in (-1 / math.sqrt(3), 1 / math.sqrt(3)):
            s = mid + half * node
            total += half * length * line_mass(za + s * (zb - za))
    return total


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
        tower = tower_properties(row) if "tower" in row else "not established"
        platform = ({k: v for k, v in row["platform_mass"].items() if k != "citation"}
                    if "platform_mass" in row else "not established")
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
                                 "frame_mass_kg": summary["mass_kg"],
                                 "marine_growth_mass_kg": summary["marine_growth_mass_kg"],
                                 "flooded_mass_kg": summary["flooded_mass_kg"],
                                 "tower": tower,
                                 "platform_mass": platform},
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
                    "hydrodynamics": ({k: v for k, v in row["hydrodynamics"].items()
                                       if k != "citation"}
                                      if "hydrodynamics" in row else "not established"),
                    "gaps": row["gaps"],
                })
    return cases
