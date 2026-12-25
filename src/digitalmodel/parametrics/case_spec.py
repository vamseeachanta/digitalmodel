# ABOUTME: Solver-neutral case spec schema with full-factorial and seeded Latin hypercube expanders.
# ABOUTME: Specs carry structure, line types, environment, soil, load case and analysis settings (#7287).
# ABOUTME: Joint-table cases and samples, and rank-correlated Latin hypercube (Iman-Conover).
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

Correlated inputs: ``joint_table_cases`` gives one case per occupied cell of
a discrete joint table (for example an Hs-Tp scatter diagram) with its
probability, ``joint_table_sample`` draws seeded cases from the same table, and
``correlated_latin_hypercube`` reorders each Latin hypercube column so the
samples carry a target rank correlation while every stratum keeps exactly one
sample (Iman and Conover (1982), Communications in Statistics - Simulation and
Computation 11(3), 311-334, section 3, van der Waerden scores).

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
from statistics import NormalDist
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
    _check_count_seed(n_samples, seed)
    _check_ranges(ranges)
    rng = np.random.default_rng(seed)
    columns = _lhs_columns(ranges, n_samples, rng)
    return _cases_from_columns(base, ranges, columns, n_samples, seed)


def _check_count_seed(n_samples: Any, seed: Any) -> None:
    if isinstance(n_samples, bool) or not isinstance(n_samples, int) or n_samples < 1:
        raise CaseSpecError("n_samples must be a positive integer")
    if isinstance(seed, bool) or not isinstance(seed, int):
        raise CaseSpecError("seed must be an integer")


def _finite(value: Any) -> bool:
    return isinstance(value, (int, float)) and not isinstance(value, bool) and math.isfinite(value)


def _check_ranges(ranges: dict[str, tuple[float, float]]) -> None:
    if not ranges:
        raise CaseSpecError("ranges must not be empty")
    for path, bounds in ranges.items():
        _parts(path)
        low, high = bounds
        if not (_finite(low) and _finite(high)) or not low < high:
            raise CaseSpecError(f"range {path!r} must be finite with low < high")


def _lhs_columns(ranges: dict[str, tuple[float, float]], n_samples: int,
                 rng: np.random.Generator) -> dict[str, list[float]]:
    columns = {}
    for path, (low, high) in ranges.items():
        strata = rng.permutation(n_samples)
        unit = (strata + rng.random(n_samples)) / n_samples
        columns[path] = [float(low + (high - low) * u) for u in unit]
    return columns


def _cases_from_columns(base: dict[str, Any], ranges: dict[str, Any],
                        columns: dict[str, list[float]], n_samples: int,
                        seed: int) -> list[dict[str, Any]]:
    cases = []
    for index in range(n_samples):
        parameters = {path: columns[path][index] for path in ranges}
        spec = _make(base, parameters)
        spec["parameters"]["seed"] = seed
        spec["parameters"]["sample"] = index
        cases.append(spec)
    return cases


def _check_correlation(correlation: Any, size: int) -> np.ndarray:
    try:
        matrix = np.asarray(correlation, dtype=float)
    except (TypeError, ValueError):
        raise CaseSpecError("correlation must be a square matrix of numbers") from None
    if matrix.shape != (size, size):
        raise CaseSpecError(f"correlation must be {size} x {size}, one row per range")
    if not np.all(np.isfinite(matrix)) or np.any(np.abs(matrix) > 1.0):
        raise CaseSpecError("correlation entries must be finite and within [-1, 1]")
    if not np.allclose(np.diag(matrix), 1.0) or not np.allclose(matrix, matrix.T):
        raise CaseSpecError("correlation must be symmetric with a unit diagonal")
    try:
        np.linalg.cholesky(matrix)
    except np.linalg.LinAlgError:
        raise CaseSpecError("correlation must be positive definite") from None
    return matrix


def correlated_latin_hypercube(
    base: dict[str, Any], ranges: dict[str, tuple[float, float]], *, correlation: Any,
    n_samples: int, seed: int,
) -> list[dict[str, Any]]:
    """Latin hypercube cases whose ranges carry the target rank ``correlation``.

    ``correlation`` is a symmetric positive-definite matrix with one row per
    range, in range order. The Iman-Conover (1982) method builds van der
    Waerden scores ``Phi^-1(i / (n + 1))`` in independent random orders,
    corrects their sample correlation ``E`` to the target ``C`` with
    ``T = S (Q^-1)^T P^T`` (``P``, ``Q`` the lower Cholesky factors of ``C``
    and ``E``), then orders each Latin hypercube column to the ranks of ``T``.
    Each value stays in its stratum; only the pairing changes.
    """
    validate_case_spec(base)
    _check_count_seed(n_samples, seed)
    _check_ranges(ranges)
    target = _check_correlation(correlation, len(ranges))
    if n_samples < len(ranges) + 1:
        raise CaseSpecError("n_samples must exceed the number of ranges")
    rng = np.random.default_rng(seed)
    columns = _lhs_columns(ranges, n_samples, rng)
    normal = NormalDist()
    scores = np.array([normal.inv_cdf(i / (n_samples + 1)) for i in range(1, n_samples + 1)])
    s = np.column_stack([rng.permutation(scores) for _ in ranges])
    try:
        q = np.linalg.cholesky(np.corrcoef(s, rowvar=False).reshape(len(ranges), len(ranges)))
    except np.linalg.LinAlgError:
        raise CaseSpecError("score correlation is singular; use more samples") from None
    t = s @ np.linalg.inv(q).T @ np.linalg.cholesky(target).T
    for j, path in enumerate(ranges):
        ordered = sorted(columns[path])
        ranks = np.argsort(np.argsort(t[:, j], kind="stable"), kind="stable")
        columns[path] = [ordered[r] for r in ranks]
    cases = _cases_from_columns(base, ranges, columns, n_samples, seed)
    matrix = target.tolist()
    for case in cases:
        case["parameters"]["correlation"] = copy.deepcopy(matrix)
    return cases


def _check_table(table: Any) -> tuple[list[str], list[tuple[list[Any], float]]]:
    if not isinstance(table, dict) or not isinstance(table.get("paths"), list):
        raise CaseSpecError("table needs 'paths' (a list) and 'cells'")
    paths = table["paths"]
    if not paths or len(set(paths)) != len(paths):
        raise CaseSpecError("table paths must be distinct and not empty")
    for path in paths:
        _parts(path)
    cells = table.get("cells")
    if not isinstance(cells, list) or not cells:
        raise CaseSpecError("table needs at least one cell")
    seen, occupied = set(), []
    for index, cell in enumerate(cells):
        values, weight = (cell.get("values"), cell.get("weight")) if isinstance(cell, dict) \
            else (None, None)
        if not isinstance(values, list) or len(values) != len(paths):
            raise CaseSpecError(f"cell {index}: needs one value per path ({len(paths)})")
        if not _finite(weight) or weight < 0:
            raise CaseSpecError(f"cell {index}: weight must be finite and not negative")
        key = json.dumps(values, sort_keys=True)
        if key in seen:
            raise CaseSpecError(f"cell {index}: repeats the values of an earlier cell")
        seen.add(key)
        if weight > 0:
            occupied.append((values, float(weight)))
    total = math.fsum(w for _, w in occupied)
    if total <= 0:
        raise CaseSpecError("table weights sum to zero")
    return paths, [(values, w / total) for values, w in occupied]


def joint_table_cases(base: dict[str, Any], table: dict[str, Any]) -> list[dict[str, Any]]:
    """One case per cell of positive weight, with ``parameters.probability``.

    ``table`` is ``{"paths": [...], "cells": [{"values": [...], "weight": w}]}``.
    Weights are occurrence counts or probabilities; they are divided by their
    sum. Cells of zero weight give no case. Cell order is kept.
    """
    validate_case_spec(base)
    paths, occupied = _check_table(table)
    cases = []
    for values, probability in occupied:
        spec = _make(base, dict(zip(paths, values)))
        spec["parameters"]["probability"] = probability
        cases.append(spec)
    return cases


def joint_table_sample(
    base: dict[str, Any], table: dict[str, Any], *, n_samples: int, seed: int,
) -> list[dict[str, Any]]:
    """``n_samples`` cases drawn from the table's cells with their probabilities.

    Draws use ``numpy.random.default_rng(seed).choice``; a cell can repeat, so
    each ``case_id`` includes the sample index.
    """
    validate_case_spec(base)
    _check_count_seed(n_samples, seed)
    paths, occupied = _check_table(table)
    rng = np.random.default_rng(seed)
    probabilities = np.array([p for _, p in occupied])
    picks = rng.choice(len(occupied), size=n_samples, p=probabilities / probabilities.sum())
    cases = []
    for index, pick in enumerate(picks):
        parameters = dict(zip(paths, occupied[pick][0]))
        spec = _make(base, parameters)
        spec["parameters"].update(probability=occupied[pick][1], seed=seed, sample=index)
        spec["case_id"] = _case_id(base["case_id"], {**parameters, "seed": seed, "sample": index})
        cases.append(spec)
    return cases


def dump_yaml(cases: list[dict[str, Any]], path: str | Path) -> Path:
    """Write the cases as one YAML document (a list) and return the path."""
    path = Path(path)
    path.write_text(yaml.safe_dump(cases, sort_keys=False), encoding="utf-8")
    return path
