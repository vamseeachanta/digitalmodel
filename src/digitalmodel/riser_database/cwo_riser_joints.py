"""Open-water completion/workover (C/WO) riser joint catalogue (#7294).

Rows are cited joint data from free public vendor documents, held in the
document's own units under ``data/cwo_riser_joints``. Values a document does
not give (wall, grade, capacities, weight in water, EDP/LRP and surface-tree
data) are listed per row under ``gaps`` as "not established".
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.common import validate
from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)

DATABASE = "cwo_riser_joints"
ROOT = Path(__file__).resolve().parents[3]
DATABASE_DIR = ROOT / "data" / DATABASE

IN = 0.0254  # m per in
FT = 0.3048  # m per ft
LB = 0.45359237  # kg per lb
PSI = 6894.757293168361  # Pa per psi (lbf/in2)


def load_joints(directory: str | Path = DATABASE_DIR) -> list[dict[str, Any]]:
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
        if not row["drift_in"] < row["pipe_od_in"] < row["box_od_in"]:
            raise CatalogueValidationError("need drift < pipe OD < box OD")
        if row["temperature_min_c"] >= row["temperature_max_c"]:
            raise CatalogueValidationError("temperature range is empty")
        rows.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return rows


def joint_row(row_id: str, directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Return one validated row by id."""
    for row in load_joints(directory):
        if row["id"] == row_id:
            return row
    raise KeyError(row_id)


def si_joint(row: dict[str, Any]) -> dict[str, float]:
    """Return a row's joint values in SI units.

    Accepted domain: every numeric field is a finite real scalar > 0 (checked
    with ``validate.positive``; booleans, NaN, None, complex and text are
    refused), and drift < pipe OD < box OD, strictly; values within a
    relative 1e-9 of each other count as equal and are refused. Mass per metre and joint
    mass are approximate because the source prints an approximate weight.

    Raises:
        ValueError: a field is missing, outside its domain or out of order.
    """
    def positive(key: str) -> float:
        if key not in row:
            raise ValueError(f"{key} is missing")
        try:
            return validate.positive(key, row[key])
        except TypeError as exc:
            raise ValueError(str(exc)) from None

    pipe, box, drift = positive("pipe_od_in"), positive("box_od_in"), positive("drift_in")
    if drift > pipe or math.isclose(drift, pipe, rel_tol=1e-9):
        raise ValueError("drift_in must be below pipe_od_in")
    if pipe > box or math.isclose(pipe, box, rel_tol=1e-9):
        raise ValueError("box_od_in must exceed pipe_od_in")
    mass = positive("weight_lb_ft_approx") * LB / FT
    length = positive("effective_joint_length_m")
    return {
        "pipe_od_m": pipe * IN,
        "box_od_m": box * IN,
        "drift_m": drift * IN,
        "mass_kg_m_approx": mass,
        "effective_joint_length_m": length,
        "joint_mass_kg_approx": mass * length,
        "pressure_rating_pa": positive("pressure_rating_psi") * PSI,
    }
