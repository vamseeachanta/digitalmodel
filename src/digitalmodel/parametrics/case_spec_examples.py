"""Curated solver-neutral case spec examples (#7287).

``data/case_spec_examples/data.json`` holds case specs of
``parametrics.case_spec`` that are ready to expand and write. Every numeric
value of a case is either cited in ``value_sources`` (dotted path to a source
of ``sources.yml`` and a locator) or listed in ``example_inputs`` as an
illustrative choice, never both. The loader refuses a value with neither, a
path that holds no number, an unknown source, and a case that its solver's
writer refuses (``to_moordyn_input`` for MoorDyn, ``to_modular_spec`` for
OrcaFlex, so the generator's own field checks apply). The examples supply no design values.
"""

from __future__ import annotations

import copy
import json
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Mapping

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

from .case_spec import CaseSpecError, validate_case_spec

DATA_DIR = Path(__file__).resolve().parents[3] / "data" / "case_spec_examples"


class CaseSpecExampleError(ValueError):
    """Invalid case spec example dataset."""


@dataclass(frozen=True)
class CaseSpecExample:
    id: str
    description: str
    case: Mapping[str, Any]
    value_sources: Mapping[str, Mapping[str, Any]]
    example_inputs: tuple[str, ...]


def _numeric_leaves(node: Any, prefix: str = "") -> set[str]:
    if isinstance(node, bool):
        return set()
    if isinstance(node, (int, float)):
        return {prefix}
    items = (node.items() if isinstance(node, dict)
             else enumerate(node) if isinstance(node, list) else ())
    out: set[str] = set()
    for key, value in items:
        out |= _numeric_leaves(value, f"{prefix}.{key}" if prefix else str(key))
    return out


def _check_writer(case: dict[str, Any], where: str) -> None:
    solver = (case.get("analysis") or {}).get("solver")
    try:
        validate_case_spec(case)
        if solver == "moordyn":
            from .case_spec_moordyn import to_moordyn_input
            to_moordyn_input(case)
        elif solver == "orcaflex":
            from .case_spec_orcaflex import to_modular_spec
            to_modular_spec(case)
    except (CaseSpecError, ValueError) as exc:
        raise CaseSpecExampleError(f"{where}: {exc}") from None


def load_case_spec_examples(directory: str | Path = DATA_DIR) -> dict[str, CaseSpecExample]:
    """Validate the dataset and return the examples by id, in file order."""
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
        sources = (yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
                   or {}).get("sources") or {}
        Draft202012Validator(schema).validate(data)
    except ValidationError as exc:
        where = ".".join(str(p) for p in exc.absolute_path) or "document"
        raise CaseSpecExampleError(f"{where}: {exc.validator} validation failed") from None
    except (OSError, ValueError, yaml.YAMLError, AttributeError):
        raise CaseSpecExampleError("cannot read the case spec example files") from None
    examples: dict[str, CaseSpecExample] = {}
    for entry in data["examples"]:
        eid = entry["id"]
        if eid in examples:
            raise CaseSpecExampleError(f"duplicate example id {eid}")
        case = entry["case"]
        leaves = _numeric_leaves(case)
        cited = set(entry["value_sources"])
        inputs = set(entry["example_inputs"])
        for path in sorted(cited & inputs):
            raise CaseSpecExampleError(f"{eid}: {path} is both cited and an example input")
        for path in sorted((cited | inputs) - leaves):
            raise CaseSpecExampleError(f"{eid}: {path} is not a numeric value of the case")
        for path in sorted(leaves - cited - inputs):
            raise CaseSpecExampleError(f"{eid}: {path} has no source and is not an example input")
        resolved = {}
        for path, ref in entry["value_sources"].items():
            if ref["source_id"] not in sources:
                raise CaseSpecExampleError(
                    f"{eid}: {path}: source {ref['source_id']} is not in sources.yml")
            resolved[path] = {**ref, "source": dict(sources[ref["source_id"]])}
        _check_writer(case, eid)
        examples[eid] = CaseSpecExample(eid, entry["description"], case, resolved,
                                        tuple(entry["example_inputs"]))
    return examples


def example_case(example_id: str, directory: str | Path = DATA_DIR) -> dict[str, Any]:
    """A copy of one example's case spec, ready for the expanders."""
    examples = load_case_spec_examples(directory)
    if example_id not in examples:
        raise CaseSpecExampleError(f"unknown example {example_id!r}")
    return copy.deepcopy(dict(examples[example_id].case))
