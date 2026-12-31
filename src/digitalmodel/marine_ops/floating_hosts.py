"""Floating hosts (#7304): cited particulars catalogue and solver-neutral case specs.

The catalogue in ``data/floating_hosts/`` holds public particulars of named
floating hosts (FPSO, FDPSO, FSRU, drillship, semi-submersible). Each value
equals the cited entry of the row's ``vessel_record`` in
``data/vessels/processed/particulars.csv``; a test keeps the two from
drifting. Every row lists its sources in ``sources.yml``.

``expand_cases`` turns rows x water depths x sea states into neutral case
specs (geometry, materials, environment, soil, load case). No modular-generator
builder for a floating host from particulars exists, so nothing is written for
OrcaFlex and nothing is run in a licensed solver.

``reread.json`` records the source revision, locator and printed value of
every held value of each Wikipedia row (re-read 2026-12-26); the loader refuses
a held value without one or one that differs.

Limits: fairlead and hang-off positions, hull-library meshes and RAO sets are
not established for any row. Spar and TLP hosts are not established (see
``coverage_gaps`` in ``data.json``). Water depth and sea states are
parametric inputs from the caller, not site data of the named host.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any, Iterable

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)

DATABASE = "floating_hosts"
DIMENSIONS = ("loa_m", "beam_m", "depth_m", "draft_m", "displacement_t")
#: Source units accepted for each field of the re-read, checked before the
#: conversion: ``m`` and ``t`` both convert with factor 1, so a length recorded
#: in tonnes would otherwise pass when the number matches.
SOURCE_UNITS = {"loa_m": ("m",), "beam_m": ("m",), "depth_m": ("m",), "draft_m": ("m",),
                "displacement_t": ("t", "LT")}
_ALWAYS_GAPS = ("fairlead_positions", "hang_off_positions", "hull_library_id", "rao_set")


def load_hosts(directory: str | Path) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citations`` list.

    Raises:
        CatalogueValidationError: files, schema, citations or gap lists fail.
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
        reread = json.loads((directory / "reread.json").read_text(encoding="utf-8"),
                            object_pairs_hook=_unique_pairs)
        _finite(data)
        _finite(reread)
        Draft202012Validator(schema).validate(data)
        Draft202012Validator({"$ref": "#/$defs/sources", "$defs": schema["$defs"]}).validate(sources)
        Draft202012Validator({"$ref": "#/$defs/reread", "$defs": schema["$defs"]}).validate(reread)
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
        missing = [key for key in row["citation_ids"] if key not in citations]
        if missing:
            raise CatalogueValidationError(f"{row['id']}: unresolved citation")
        used.update(row["citation_ids"])
        expected = {name for name in DIMENSIONS if row["principal_dimensions"][name] is None}
        expected.update(name for name in _ALWAYS_GAPS if row[name] is None)
        if set(row["gaps"]) != expected:
            raise CatalogueValidationError(f"{row['id']}: gaps do not list exactly the null fields")
        result.append({**row, "citations": [citations[key] for key in row["citation_ids"]],
                       "reread": _check_reread(row, reread)})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    if set(reread["rows"]) | set(reread["not_reread"]) != seen or (
            set(reread["rows"]) & set(reread["not_reread"])):
        raise CatalogueValidationError("re-read must list every row once, as read or not read")
    return result


def _check_reread(row: dict[str, Any], reread: dict[str, Any]) -> dict[str, Any] | None:
    """Return the row's re-read record after checking it against the held values.

    Each held (non-null) dimension needs a located source value of the same
    quantity (status ``matches``, not ``other quantity``), in a unit of
    its kind (``SOURCE_UNITS``) that, converted
    to SI with ``unit_factors_to_si``, equals the held value to 1e-5 relative
    (the long-ton displacement is held as the rounded tonne value).
    """
    entry = reread["rows"].get(row["id"])
    if entry is None:
        return None
    if entry["citation_id"] not in row["citation_ids"]:
        raise CatalogueValidationError(f"{row['id']}: re-read cites a source the row does not")
    dims = row["principal_dimensions"]
    held = {name for name in DIMENSIONS if dims[name] is not None}
    if set(entry["values"]) != held:
        raise CatalogueValidationError(f"{row['id']}: re-read must locate exactly the held values")
    if set(entry["in_source_not_held"]) & held:
        raise CatalogueValidationError(f"{row['id']}: re-read lists a held value as not held")
    factors = reread["unit_factors_to_si"]
    for name, value in entry["values"].items():
        if value["source_unit"] not in SOURCE_UNITS[name]:
            raise CatalogueValidationError(
                f"{row['id']}: re-read {name} source_unit {value['source_unit']!r} is not one of "
                f"{SOURCE_UNITS[name]}")
        if value["status"] == "other quantity":
            raise CatalogueValidationError(
                f"{row['id']}: re-read {name} is another quantity in the source; it cannot be held")
        si = value["source_value"] * factors[value["source_unit"]]
        if not math.isclose(si, dims[name], rel_tol=1e-5):
            raise CatalogueValidationError(f"{row['id']}: re-read {name} differs from the held value")
    return entry


def _positive(values: Iterable[float], name: str) -> list[float]:
    values = list(values)
    if not values:
        raise ValueError(f"{name} must not be empty")
    for value in values:
        if (isinstance(value, bool) or not isinstance(value, (int, float))
                or not math.isfinite(value) or value <= 0):
            raise ValueError(f"{name} must be finite and positive")
    if len(set(values)) != len(values):
        raise ValueError(f"{name} must be unique")
    return [float(value) for value in values]


def _sea_states(states: list[dict[str, Any]]) -> list[dict[str, Any]]:
    if not states:
        raise ValueError("sea_states must not be empty")
    names = set()
    for state in states:
        if not isinstance(state.get("source"), str) or not state["source"].strip():
            raise ValueError("every sea state needs a named source")
        _positive([state["hs_m"], state["tp_s"], state["gamma"]], "hs_m, tp_s and gamma")
        names.add(state["name"])
    if len(names) != len(states):
        raise ValueError("sea state names must be unique")
    return states


def _tag(value: float) -> str:
    return repr(value).removesuffix(".0").replace(".", "p")


def expand_cases(rows: list[dict[str, Any]], *, water_depths_m: Iterable[float],
                 sea_states: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Expand rows x water depths x sea states into solver-neutral case specs.

    Raises:
        ValueError: empty or non-positive depths, a sea state without a source,
            or a water depth not greater than the row's draft.
    """
    depths = _positive(water_depths_m, "water_depths_m")
    states = _sea_states(sea_states)
    cases = []
    for row in rows:
        dims = row["principal_dimensions"]
        for depth in depths:
            if dims["draft_m"] is not None and depth <= dims["draft_m"]:
                raise ValueError(f"{row['id']}: water depth {depth:g} m does not exceed the "
                                 f"draft {dims['draft_m']:g} m")
            for state in states:
                cases.append({
                    "case_id": f"{row['id']}_wd{_tag(depth)}_{state['name']}",
                    "geometry": {"type": "floating_host", "host_type": row["host_type"],
                                 **dims,
                                 "fairlead_positions": "not established",
                                 "hang_off_positions": "not established",
                                 "hull_library_id": row["hull_library_id"] or "not established",
                                 "rao_set": row["rao_set"] or "not established"},
                    "materials": {"status": "not part of the host particulars"},
                    "environment": {
                        "water_depth_m": depth,
                        "water_depth_basis": "parametric input, not the host's site",
                        "waves": {"type": "jonswap", "hs_m": state["hs_m"], "tp_s": state["tp_s"],
                                  "gamma": state["gamma"]},
                        "sea_state_source": state["source"],
                        "wind": "not included",
                        "current": "not included",
                    },
                    "soil": {"status": "not established"},
                    "load_case": {"type": "host in waves", "sea_state": state["name"]},
                    "sources": {"row_id": row["id"], "vessel_record": row["vessel_record"],
                                "citation_ids": list(row["citation_ids"])},
                })
    if len({case["case_id"] for case in cases}) != len(cases):
        raise ValueError("duplicate case identifier")
    return cases
