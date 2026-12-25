"""Floating wind reference platforms: cited catalogue, neutral case specs, OrcaFlex bridge.

The catalogue in ``data/floating_wind_platforms/`` holds public reference
designs (IEA 15 MW on VolturnUS-S, Allen et al. 2020, NREL/TP-5000-76773;
NREL 5 MW on OC4-DeepCwind, Robertson et al. 2014, NREL/TP-5000-60601;
NREL 5 MW on the OC3-Hywind spar, the ITI Energy barge and the MIT/NREL TLP,
read from the OpenFAST r-test model inputs) with one citation per row. Every value equals the sourced entry of the row's
``basis_file`` (``BASIS_FIELDS``); a test keeps the two from drifting.

``expand_cases`` turns rows x sea states x headings into solver-neutral case
specs. ``to_modular_spec`` writes one into a ``ProjectInputSpec`` dictionary
through the existing rigid FOWT builders (``iea15_orcaflex_spec``,
``oc4_orcaflex_spec``); a row with ``builder`` null (OC3-Hywind, ITI barge,
MIT/NREL TLP) expands to neutral cases only and ``to_modular_spec`` refuses it. Nothing is run in a
licensed solver.

Limits: the default sea states are the two Allen et al. (2020) Table 12 rows
(DLC 1.1 operating, DLC 6.1 parked extreme) of the VolturnUS-S site; applied
to OC4 they are a parametric input, not that design's site data. Wind, waves
and the given heading are collinear. Seabed soil is not established. OC4
operating thrust comes from a table derived from the ROSCO NREL 5 MW Cp and Ct
surfaces (``docs/domains/orcaflex/wind/nrel5mw-rotor/``); no independent
comparator for it is established. A cross-code check against HAWCStab2 steady
data (``hawc2_crosscheck.yml`` there) gives +0.7 % to +1.9 % at 7-11 m/s and
-4.1 % at 25 m/s.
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

DATABASE = "floating_wind_platforms"
ROOT = Path(__file__).resolve().parents[3]

# Catalogue field -> path of the sourced entry in the row's basis_file.
BASIS_FIELDS: dict[str, tuple[str, ...]] = {
    "water_depth_m": ("environment", "water_depth"),
    "system_mass_kg": ("published", "system_mass"),
    "displacement_m3": ("published", "displacement"),
    "mooring.line_count": ("mooring", "line_count"),
    "mooring.nominal_diameter_m": ("mooring", "nominal_diameter"),
    "mooring.mass_per_length_kg_m": ("mooring", "mass_per_length"),
    "mooring.axial_stiffness_n": ("mooring", "axial_stiffness"),
    "mooring.minimum_breaking_load_n": ("mooring", "minimum_breaking_load"),
    "mooring.unstretched_length_m": ("mooring", "unstretched_length"),
    "mooring.pretension_n": ("mooring", "published_pretension"),
}

_TABLE_12 = "Allen et al. (2020), NREL/TP-5000-76773, Table 12, printed page 27"
DEFAULT_SEA_STATES: list[dict[str, Any]] = [
    {"name": "dlc1p1_operating", "hs_m": 1.84, "tp_s": 7.44, "gamma": 1.0,
     "wind_speed_m_s": 12.0, "rotor": "operating", "source": f"{_TABLE_12}, DLC 1.1"},
    {"name": "dlc6p1_parked", "hs_m": 10.7, "tp_s": 14.2, "gamma": 2.75,
     "wind_speed_m_s": 47.5, "rotor": "parked", "source": f"{_TABLE_12}, DLC 6.1"},
]


def load_platforms(directory: str | Path, *,
                   allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation``.

    Raises:
        CatalogueValidationError: files, schema, units or citations fail.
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
        result.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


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


def _tag(value: float) -> str:
    return f"{value:g}".replace(".", "p")


def _basis(row: dict[str, Any]) -> tuple[dict, dict]:
    if row["builder"] is None:
        path = ROOT / row["basis_file"]
        return yaml.safe_load(path.read_text(encoding="utf-8")), {}
    if row["builder"] == "iea15":
        from digitalmodel.floating_wind.iea15_orcaflex_spec import load_sources
        return load_sources(ROOT / Path(row["basis_file"]).parent)
    from digitalmodel.floating_wind.oc4_orcaflex_spec import load_rotor_performance, load_sources
    basis, data = load_sources(ROOT / Path(row["basis_file"]).parent)
    # The OC4 hydrodynamic data carry no rotor table; the NREL 5 MW table is derived (#7307).
    return basis, {**data, **load_rotor_performance()}


def expand_cases(rows: list[dict[str, Any]], *, sea_states: list[dict[str, Any]],
                 headings_deg: Iterable[float]) -> list[dict[str, Any]]:
    """Expand rows x sea states x collinear headings into neutral case specs."""
    headings = _headings(headings_deg)
    if not sea_states:
        raise ValueError("sea_states must not be empty")
    cases = []
    for row in rows:
        _, data = _basis(row)
        has_thrust_table = "rotor_performance" in data
        derived_table = has_thrust_table and str(
            data["rotor_performance"].get("source", "")).startswith("derived")
        for state in sea_states:
            for heading in headings:
                if state["rotor"] == "parked":
                    thrust: Any = "parked: no rotor thrust"
                elif has_thrust_table and derived_table:
                    thrust = ("steady thrust interpolated from the derived rotor performance "
                              "table (no independent comparator)")
                elif has_thrust_table:
                    thrust = "steady thrust interpolated from the rotor performance table"
                elif row["builder"] is None:
                    thrust = "not established: no rotor performance table for this row"
                else:
                    folder = Path(row["basis_file"]).parent.name
                    thrust = (f"not established: no rotor performance table in "
                              f"{folder}/generator_data.yml")
                cases.append({
                    "case_id": f"{row['id']}_{state['name']}_h{_tag(heading)}",
                    "geometry": {"type": "floating_wind_platform",
                                 "platform_type": row["platform_type"],
                                 "turbine": row["turbine"],
                                 "displacement_m3": row["displacement_m3"],
                                 "system_mass_kg": row["system_mass_kg"]},
                    "materials": {"mooring_line": dict(row["mooring"])},
                    "environment": {
                        "water_depth_m": row["water_depth_m"],
                        "waves": {"type": "jonswap", "hs_m": state["hs_m"],
                                  "tp_s": state["tp_s"], "gamma": state["gamma"],
                                  "heading_deg": heading},
                        "wind": {"speed_m_s": state["wind_speed_m_s"], "heading_deg": heading},
                        "current": "not included",
                        "sea_state_source": state["source"],
                    },
                    "soil": {"status": "not established",
                             "note": "seabed soil is not part of the reference designs"},
                    "load_case": {"type": state["rotor"], "sea_state": state["name"],
                                  "rotor_thrust": thrust},
                    "method": {"representation": "rigid six-degree-of-freedom hull",
                               "builder": row["builder"]},
                    "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                                "report": row["citation"]["catalogue_number"],
                                "basis_file": row["basis_file"]},
                })
    return cases


def to_modular_spec(case: dict[str, Any]) -> dict[str, Any]:
    """Write a neutral case as a ``ProjectInputSpec`` dictionary (OrcaFlex units)."""
    from digitalmodel.floating_wind.iea15_orcaflex_spec import _sea_state, build_spec, thrust_at
    from digitalmodel.floating_wind.oc4_orcaflex_spec import build_oc4_spec

    builder = case["method"]["builder"]
    if builder is None:
        raise ValueError(f"{case['sources']['row_id']}: no OrcaFlex builder for this platform yet")
    basis, data = _basis({"builder": builder, "basis_file": case["sources"]["basis_file"]})
    waves, wind = case["environment"]["waves"], case["environment"]["wind"]
    kwargs: dict[str, Any] = {"name": case["case_id"], "stages": [100, 3600]}
    if case["load_case"]["type"] == "operating" and "rotor_performance" in data:
        kwargs["thrust_kN"] = thrust_at(data, wind["speed_m_s"]) / 1000.0
        kwargs["wind_speed"] = wind["speed_m_s"]
    build = build_spec if builder == "iea15" else build_oc4_spec
    spec = build(basis, data, **kwargs)
    spec["environment"].update(_sea_state(waves["hs_m"], waves["tp_s"], waves["gamma"],
                                          waves["heading_deg"]))
    spec["environment"]["wind"] = {"speed": wind["speed_m_s"], "direction": wind["heading_deg"]}
    return spec
