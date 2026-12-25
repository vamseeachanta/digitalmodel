# ABOUTME: Solver-neutral case spec schema with full-factorial and seeded Latin hypercube expanders.
# ABOUTME: Specs carry structure, line types, environment, soil, load case and analysis settings (#7287).
"""Solver-neutral case spec and parametric matrix expanders.

A case spec is a mapping with eight sections (``CASE_SPEC_SCHEMA``):
``case_id``, ``basis`` (status and statement of where the values come from),
``structure``, ``line_types``, ``environment``, ``soil``, ``load_case`` and
``analysis``. The schema fixes the sections, not their contents: each solver
writer states what it reads.

``full_factorial`` and ``latin_hypercube`` vary values at dotted paths
(``environment.wave.hs_m``, ``line_types.0.outer_diameter_m``) of a base spec.
Each case gets a deterministic ``case_id`` and a ``parameters`` record of the
values set. The Latin hypercube puts exactly one sample in each of
``n_samples`` equal strata per parameter (McKay, Beckman and Conover (1979),
Technometrics 21(2), 239-245), using ``numpy.random.default_rng(seed)``.

No values are supplied here: every number comes from the caller's base spec
and ranges. ``case_spec_orcaflex`` bridges riser and mooring cases to
``solvers/orcaflex/modular_generator`` specs (#7287).
"""

from __future__ import annotations

import copy
import hashlib
import itertools
import json
import math
from pathlib import Path
from typing import Any

import numpy as np
import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

SECTIONS = ("structure", "environment", "soil", "load_case", "analysis")

CASE_SPEC_SCHEMA: dict[str, Any] = {
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "title": "Solver-neutral analysis case spec",
    "type": "object",
    "required": ["case_id", "basis", "structure", "line_types", "environment", "soil",
                 "load_case", "analysis"],
    "properties": {
        "case_id": {"type": "string", "pattern": r"^[A-Za-z0-9][A-Za-z0-9._-]*$"},
        "basis": {
            "type": "object",
            "required": ["status", "statement"],
            "properties": {
                "status": {"enum": ["cited", "synthetic", "project"]},
                "statement": {"type": "string", "minLength": 1, "pattern": r"\S"},
            },
        },
        "line_types": {"type": "array", "items": {"type": "object"}},
        "parameters": {"type": "object"},
        **{name: {"type": "object"} for name in SECTIONS},
    },
}
_PROTECTED = {"case_id", "parameters", "basis"}


class CaseSpecError(ValueError):
    """Invalid case spec, path or expansion range."""


def validate_case_spec(spec: Any) -> None:
    """Raise CaseSpecError unless ``spec`` has the eight sections of the schema."""
    try:
        Draft202012Validator(CASE_SPEC_SCHEMA).validate(spec)
    except ValidationError as exc:
        location = ".".join(str(part) for part in exc.absolute_path) or "spec"
        raise CaseSpecError(f"{location}: {exc.message}") from None


def _parts(path: str) -> list[str]:
    if not isinstance(path, str) or not path or path.split(".")[0] in _PROTECTED:
        raise CaseSpecError(f"path {path!r} cannot be varied")
    return path.split(".")


def _set(spec: dict[str, Any], path: str, value: Any) -> None:
    node: Any = spec
    parts = _parts(path)
    for index, part in enumerate(parts):
        last = index == len(parts) - 1
        if isinstance(node, list):
            if not part.isdigit() or int(part) >= len(node):
                raise CaseSpecError(f"path {path!r}: no list item {part!r}")
            key: Any = int(part)
        elif isinstance(node, dict):
            if part not in node:
                raise CaseSpecError(f"path {path!r}: no key {part!r} in the base spec")
            key = part
        else:
            raise CaseSpecError(f"path {path!r}: {part!r} is below a value")
        if last:
            node[key] = value
        else:
            node = node[key]


def _case_id(base_id: str, parameters: dict[str, Any]) -> str:
    digest = hashlib.sha256(json.dumps(parameters, sort_keys=True).encode()).hexdigest()[:10]
    return f"{base_id}-{digest}"


def _make(base: dict[str, Any], parameters: dict[str, Any]) -> dict[str, Any]:
    spec = copy.deepcopy(base)
    for path, value in parameters.items():
        _set(spec, path, value)
    spec["parameters"] = dict(parameters)
    spec["case_id"] = _case_id(base["case_id"], parameters)
    validate_case_spec(spec)
    return spec


def full_factorial(base: dict[str, Any], axes: dict[str, list[Any]]) -> list[dict[str, Any]]:
    """Every combination of the axis values, in axis order (last axis fastest)."""
    validate_case_spec(base)
    if not axes:
        raise CaseSpecError("axes must not be empty")
    for path, values in axes.items():
        _parts(path)
        if not isinstance(values, (list, tuple)) or not values:
            raise CaseSpecError(f"axis {path!r} needs at least one value")
    paths = list(axes)
    cases = [_make(base, dict(zip(paths, combo)))
             for combo in itertools.product(*(axes[p] for p in paths))]
    if len({c["case_id"] for c in cases}) != len(cases):
        raise CaseSpecError("repeated axis values give duplicate cases")
    return cases


def latin_hypercube(
    base: dict[str, Any], ranges: dict[str, tuple[float, float]], *, n_samples: int, seed: int,
) -> list[dict[str, Any]]:
    """``n_samples`` cases, one per stratum of each uniform range, reproducible by ``seed``."""
    validate_case_spec(base)
    if isinstance(n_samples, bool) or not isinstance(n_samples, int) or n_samples < 1:
        raise CaseSpecError("n_samples must be a positive integer")
    if isinstance(seed, bool) or not isinstance(seed, int):
        raise CaseSpecError("seed must be an integer")
    if not ranges:
        raise CaseSpecError("ranges must not be empty")
    for path, bounds in ranges.items():
        _parts(path)
        low, high = bounds
        if not all(isinstance(v, (int, float)) and not isinstance(v, bool) and math.isfinite(v)
                   for v in (low, high)) or not low < high:
            raise CaseSpecError(f"range {path!r} must be finite with low < high")
    rng = np.random.default_rng(seed)
    columns = {}
    for path, (low, high) in ranges.items():
        strata = rng.permutation(n_samples)
        unit = (strata + rng.random(n_samples)) / n_samples
        columns[path] = [float(low + (high - low) * u) for u in unit]
    cases = []
    for index in range(n_samples):
        parameters = {path: columns[path][index] for path in ranges}
        spec = _make(base, parameters)
        spec["parameters"]["seed"] = seed
        spec["parameters"]["sample"] = index
        cases.append(spec)
    return cases


def dump_yaml(cases: list[dict[str, Any]], path: str | Path) -> Path:
    """Write the cases as one YAML document (a list) and return the path."""
    path = Path(path)
    path.write_text(yaml.safe_dump(cases, sort_keys=False), encoding="utf-8")
    return path
