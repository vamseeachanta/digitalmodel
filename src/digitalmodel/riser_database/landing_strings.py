"""Landing strings: cited catalogue, neutral case specs and static runner (#7294).

The catalogue in ``data/landing_strings/`` holds landing and completion/workover
strings read from public examples, one citation per row. The first row is the
"Drill String" line of the public OrcaFlex example B01 "Drilling riser"
(Orcina, OrcaFlex 11.5e): a 1035 m homogeneous string of line type "Drill
Pipe" hanging inside the marine riser. Every number equals the example value
times its unit factor (``SOURCE_FIELDS``); a test reads the converted copy in
``docs/domains/orcaflex/examples/modular/B01/`` back so the two cannot drift.

``base_case_spec`` writes a row as a solver-neutral case spec
(``digitalmodel.parametrics.case_spec``). The row records no payload: in the
example the string continues below the BOP connection as "Drill String Below
BOP" (465 m of Drill Pipe) to the 3D buoy "DHA" (10 te, 1 m3), and the row holds
only the 1035 m line above it. The example gives no overpull, surface pressure,
tool joints, steel grade, EDP/LRP or surface tree (``gaps``). Payload, overpull,
surface pressure and gravity are therefore caller inputs with a named source. ``run_case`` solves a spec with the static axial ledger of
``digitalmodel.drilling_riser.landing_string`` (hydrostatic fluids, effective
payload). ``expand_matrix`` varies payload, overpull and annulus fluid density.

Joint-by-joint stack-ups with tool joints, grade and tensile yields from
public data sheets are in ``landing_string_joints``. Not established by this
module: open-water C/WO riser rows and EDP/LRP and surface-tree masses.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)
from digitalmodel.drilling_riser.landing_string import (
    LandingStringCase,
    Payload,
    Quantity,
    StringSection,
    analyse_landing_string,
)
from digitalmodel.parametrics.case_spec import CaseSpecError, full_factorial, validate_case_spec
from digitalmodel.riser_database.drilling_riser_stackups import _read_include, _walk

DATABASE = "landing_strings"
ROOT = Path(__file__).resolve().parents[3]
DATABASE_DIR = ROOT / "data" / DATABASE

TE = 1000.0  # kg per te
KPA = 1000.0  # Pa per kPa

_LT = "05_line_types.yml"
_LINES = "07_lines.yml"
_SECTIONS = "LineType, Length, TargetSegmentLength"

# Catalogue field -> (include file, key path, unit factor); ("Name", v) selects
# the list item with that name. The example uses m, te, kN and kPa.
SOURCE_FIELDS: dict[str, tuple[str, tuple[Any, ...], float]] = {
    "outer_diameter_m": (_LT, ("LineTypes", ("Name", "Drill Pipe"), "OD"), 1.0),
    "inner_diameter_m": (_LT, ("LineTypes", ("Name", "Drill Pipe"), "ID"), 1.0),
    "steel_density_kg_m3": (_LT, ("LineTypes", ("Name", "Drill Pipe"), "MaterialDensity"), TE),
    "youngs_modulus_pa": (_LT, ("LineTypes", ("Name", "Drill Pipe"), "E"), KPA),
    "string_length_m": (_LINES, ("Lines", ("Name", "Drill String"), _SECTIONS, 0, 1), 1.0),
    "inside_fluid_density_kg_m3": (_LINES, ("Lines", ("Name", "Drill String"), "ContentsDensity"), TE),
    "outside_fluid_density_kg_m3": (_LINES, ("Lines", ("Name", "Riser"), "ContentsDensity"), TE),
    "water_depth_m": ("03_environment.yml", ("Environment", "WaterDepth"), 1.0),
    "seawater_density_kg_m3": ("03_environment.yml", ("Environment", "Density"), TE),
}


def source_value(row: dict[str, Any], field: str) -> float:
    """Return the example value for a ``SOURCE_FIELDS`` entry, in catalogue units."""
    include, path, factor = SOURCE_FIELDS[field]
    return float(_walk(_read_include(ROOT / row["source_dir"], include), path)) * factor


def load_landing_strings(directory: str | Path = DATABASE_DIR) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation``.

    Raises:
        CatalogueValidationError: files, schema, citations or geometry fail.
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
        Draft202012Validator(schema).validate(data)
        Draft202012Validator({"$ref": "#/$defs/sources", "$defs": schema["$defs"]}).validate(sources)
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
    rows = []
    for row in data["records"]:
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        if row["citation_id"] not in citations:
            raise CatalogueValidationError("unresolved row citation")
        used.add(row["citation_id"])
        citation = citations[row["citation_id"]]
        _citation_address(citation["url"])
        if (citation["source_class"] == "synthetic_fixture") != (row["status"] == "synthetic"):
            raise CatalogueValidationError("synthetic row and citation status disagree")
        if row["status"] == "synthetic":
            raise CatalogueValidationError("synthetic rows are not accepted")
        if row["inner_diameter_m"] >= row["outer_diameter_m"]:
            raise CatalogueValidationError("inner diameter must be below outer diameter")
        rows.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return rows


def landing_string_row(row_id: str, directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Return one validated row by id."""
    for row in load_landing_strings(directory):
        if row["id"] == row_id:
            return row
    raise KeyError(row_id)


def _caller(value: Any, name: str, *, positive: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    if value < 0 or (positive and value == 0):
        raise ValueError(f"{name} must be {'> 0' if positive else '>= 0'}")
    return float(value)


def base_case_spec(row_id: str, *, payload_n: float, overpull_n: float,
                   surface_pressure_pa: float, gravity_m_s2: float, source: str,
                   directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Write one row as a neutral case spec; the four load inputs are the caller's.

    ``payload_n`` is an effective force (weight in fluid of hanger and
    completion, tool-interface end-pressure terms included). ``source`` names
    where the caller's numbers come from; it is required.
    """
    if not isinstance(source, str) or not source.strip():
        raise ValueError("source of the caller inputs is required")
    loads = {"payload_n": _caller(payload_n, "payload_n"),
             "overpull_n": _caller(overpull_n, "overpull_n"),
             "surface_pressure_pa": _caller(surface_pressure_pa, "surface_pressure_pa")}
    gravity = _caller(gravity_m_s2, "gravity_m_s2", positive=True)
    row = landing_string_row(row_id, directory)
    c = row["citation"]
    spec = {
        "case_id": f"landing-string-{row['id']}",
        "basis": {"status": "cited",
                  "statement": f"data/{DATABASE} row {row['id']}: {c['publisher']}, {c['title']}; "
                               f"{c['page']}. Load inputs: {source.strip()}"},
        "structure": {
            "string_type": "landing string",
            "configuration": row["configuration"],
            "line_name": row["line_name"],
            "string_length_m": row["string_length_m"],
            "inside_fluid_density_kg_per_m3": row["inside_fluid_density_kg_m3"],
            "outside_fluid_density_kg_per_m3": row["outside_fluid_density_kg_m3"],
            "gaps": dict(row["gaps"]),
        },
        "line_types": [{
            "name": f"{row['id']}-{row['line_type'].lower().replace(' ', '-')}",
            "outer_diameter_m": row["outer_diameter_m"],
            "inner_diameter_m": row["inner_diameter_m"],
            "steel_density_kg_per_m3": row["steel_density_kg_m3"],
            "youngs_modulus_pa": row["youngs_modulus_pa"],
        }],
        "environment": {"water_depth_m": row["water_depth_m"],
                        "seawater_density_kg_per_m3": row["seawater_density_kg_m3"],
                        "gravity_m_per_s2": gravity},
        "soil": {"type": "not established", "status": "the string hangs from the hook; no soil model"},
        "load_case": {"type": "static_hang_off", "name": "hook load", **loads,
                      "load_source": source.strip()},
        "analysis": {"note": "static axial ledger, hydrostatic fluids; "
                             "digitalmodel.drilling_riser.landing_string"},
    }
    validate_case_spec(spec)
    return spec


def run_case(spec: dict[str, Any]) -> dict[str, float]:
    """Solve one neutral landing-string spec; return hook load, stretch and end stresses."""
    validate_case_spec(spec)
    if not spec["line_types"]:
        raise CaseSpecError("line_types requires a landing-string section")
    line, structure, load = spec["line_types"][0], spec["structure"], spec["load_case"]
    cited, assumed = spec["basis"]["statement"], load["load_source"]

    def q(value: float, unit: str, status: str = "cited", src: str = cited) -> Quantity:
        return Quantity(value, unit, status, src)

    od, bore = line["outer_diameter_m"], line["inner_diameter_m"]
    section = StringSection(structure["line_name"], q(od, "m"), q((od - bore) / 2, "m"),
                            q(structure["string_length_m"], "m"),
                            q(line["steel_density_kg_per_m3"], "kg/m3"),
                            q(line["youngs_modulus_pa"], "Pa"))
    outside = structure["outside_fluid_density_kg_per_m3"]
    varied = "structure.outside_fluid_density_kg_per_m3" in spec.get("parameters", {})
    case = LandingStringCase(
        (section,), Payload(q(load["payload_n"], "N", "assumed", assumed), "effective"),
        q(structure["inside_fluid_density_kg_per_m3"], "kg/m3"),
        q(outside, "kg/m3", "assumed", assumed) if varied else q(outside, "kg/m3"),
        q(load["surface_pressure_pa"], "Pa", "assumed", assumed),
        q(load["overpull_n"], "N", "assumed", assumed),
        q(spec["environment"]["gravity_m_per_s2"], "m/s2", "assumed", assumed),
    )
    result = analyse_landing_string(case)
    s = result.sections[0]
    return {"hook_load_n": result.hook_load_n, "axial_stretch_m": result.axial_stretch_m,
            "axial_stress_top_pa": s.axial_stress_top_pa,
            "axial_stress_bottom_pa": s.axial_stress_bottom_pa}


def expand_matrix(row_id: str, *, payloads_n: list[float], overpulls_n: list[float],
                  outside_fluid_densities_kg_m3: list[float], surface_pressure_pa: float,
                  gravity_m_s2: float, source: str,
                  directory: str | Path = DATABASE_DIR) -> list[dict[str, Any]]:
    """Payload x overpull x annulus fluid density, last axis fastest."""
    for name, values in (("payloads_n", payloads_n), ("overpulls_n", overpulls_n),
                         ("outside_fluid_densities_kg_m3", outside_fluid_densities_kg_m3)):
        if not isinstance(values, (list, tuple)) or not values:
            raise ValueError(f"{name} must be a nonempty numeric sequence")
        for value in values:
            _caller(value, name, positive=name.startswith("outside"))
    base = base_case_spec(row_id, payload_n=payloads_n[0], overpull_n=overpulls_n[0],
                          surface_pressure_pa=surface_pressure_pa, gravity_m_s2=gravity_m_s2,
                          source=source, directory=directory)
    return full_factorial(base, {"load_case.payload_n": list(payloads_n),
                                 "load_case.overpull_n": list(overpulls_n),
                                 "structure.outside_fluid_density_kg_per_m3":
                                     list(outside_fluid_densities_kg_m3)})
