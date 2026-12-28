# ABOUTME: Solver-neutral case spec schema with full-factorial and seeded Latin hypercube expanders.
# ABOUTME: Specs carry structure, line types, environment, soil, load case and analysis settings (#7287).
# ABOUTME: Joint-table cases and samples, and rank-correlated Latin hypercube (Iman-Conover).
# ABOUTME: Parametric Hs-Tp joint model (Weibull Hs, conditional log-normal Tp) as a sampler input.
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
Computation 11(3), 311-334; section and score choice assumed: the publisher's
text was not seen, and the code uses van der Waerden scores).

Parametric joint model: ``parametric_joint_sample`` draws Hs from a
3-parameter Weibull and Tp from a log-normal conditional on Hs, with
``mu(h) = a0 + a1 h**a2`` and ``sigma(h) = b0 + b1 exp(b2 h)`` for
``ln Tp`` (form attributed to Bitner-Gregersen and Haver (1991), Proceedings
of the First International Offshore and Polar Engineering Conference,
Edinburgh; assumed: the publisher's text was not seen, and no title or pages
are given because none could be confirmed). A Latin hypercube in probability space keeps one
sample per stratum of Hs and of Tp given Hs. The caller supplies every
coefficient from a fit to its own record; none is held here.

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
import re
from collections.abc import Mapping
from pathlib import Path
from statistics import NormalDist
from typing import Any

import numpy as np
import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

from digitalmodel.common import validate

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
# A list index is ASCII decimal without a leading zero: str.isdigit() also passes
# "01", "\u00b2" (int() then fails) and Arabic-Indic digits (#7347 after-merge read).
_LIST_INDEX = re.compile(r"0|[1-9][0-9]*")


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
            if not _LIST_INDEX.fullmatch(part) or int(part) >= len(node):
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
            # Detach this branch from any YAML aliases before descending.
            node[key] = copy.copy(node[key])
            node = node[key]


def _case_id(base_id: str, parameters: dict[str, Any]) -> str:
    digest = hashlib.sha256(json.dumps(parameters, sort_keys=True).encode()).hexdigest()[:10]
    return f"{base_id}-{digest}"


def _make(base: dict[str, Any], parameters: dict[str, Any]) -> dict[str, Any]:
    spec = copy.deepcopy(base)
    for path, value in parameters.items():
        parts = _parts(path)
        if any(".".join(parts[:i]) in parameters for i in range(1, len(parts))):
            raise CaseSpecError(f"overlapping variation paths at {path!r}")
        _set(spec, path, copy.deepcopy(value))
    spec["parameters"] = dict(parameters)
    spec["case_id"] = _case_id(base["case_id"], parameters)
    validate_case_spec(spec)
    return spec


def _plain_value(where: str, value: Any) -> Any:
    """Return ``value`` as plain Python data that JSON and ``yaml.safe_dump`` both write.

    Accepted: a finite real scalar (Python, NumPy or 0-d array, Decimal or
    Fraction; an integer type stays ``int``, any other becomes ``float``);
    text that is not empty, has no surrounding blanks or control characters and
    is not numeric; and lists, tuples (written as lists) and string-keyed
    mappings of these. Refused, with ``where`` in the message: booleans, None,
    NaN, infinities, complex, dates, times, time spans (``np.timedelta64`` is a
    NumPy integer, so the numeric check, not an isinstance test, refuses it),
    masked entries and any other object.
    """
    if isinstance(value, str):
        if (not value or value != value.strip() or not value.isprintable()
                or _numeric_text(value)):
            raise CaseSpecError(f"{where}: text {value!r} is empty, padded, not printable "
                                "or a number written as text")
        return str(value)
    if isinstance(value, Mapping):
        plain = {}
        for key, item in value.items():
            if not isinstance(key, str):
                raise CaseSpecError(f"{where}: mapping key {key!r} is not text")
            plain[_plain_value(where, key)] = _plain_value(f"{where}.{key}", item)
        return plain
    if isinstance(value, (list, tuple)):
        return [_plain_value(f"{where}.{i}", item) for i, item in enumerate(value)]
    try:
        number = validate.finite(where, value)
    except (TypeError, ValueError) as exc:
        raise CaseSpecError(f"{where}: {value!r} is not a finite real number, text or "
                            f"a list or mapping of them ({exc})") from None
    scalar = value[()] if isinstance(value, np.ndarray) else value
    return int(scalar) if isinstance(scalar, (int, np.integer)) else number


def _numeric_text(text: str) -> bool:
    try:
        float(text)
    except ValueError:
        return False
    return True


def _value_key(value):
    """Hash plain values using numeric equality, including nested coordinates."""
    if isinstance(value, list):
        return tuple(map(_value_key, value))
    if isinstance(value, dict):
        return frozenset((k, _value_key(v)) for k, v in value.items())
    return value


def full_factorial(base: dict[str, Any], axes: dict[str, list[Any]]) -> list[dict[str, Any]]:
    """Every combination of the axis values, in axis order (last axis fastest).

    ``base`` must pass ``validate_case_spec``; its section contents are the
    writers' to check, as for every expander here. ``axes`` is a mapping of
    dotted path to a non-empty list or tuple of values. Each value must be one
    ``_plain_value`` accepts: NumPy scalars (``list(np.arange(...))``) are
    set as Python ``int`` or ``float``, so a case hashes and writes to YAML as
    the same plain value would. A date, NaN, None or boolean is refused with
    the axis named.
    """
    validate_case_spec(base)
    if not isinstance(axes, Mapping):
        raise CaseSpecError(f"axes must be a mapping of path to values, got {axes!r}")
    if not axes:
        raise CaseSpecError("axes must not be empty")
    plain_axes = {}
    for path, values in axes.items():
        _parts(path)
        if not isinstance(values, (list, tuple)) or not values:
            raise CaseSpecError(f"axis {path!r} needs at least one value")
        plain_axes[path] = [_plain_value(f"axis {path!r} value {i}", v)
                            for i, v in enumerate(values)]
        if len(set(map(_value_key, plain_axes[path]))) != len(values):
            raise CaseSpecError("repeated axis values give duplicate cases")
    paths = list(plain_axes)
    cases = [_make(base, dict(zip(paths, combo)))
             for combo in itertools.product(*(plain_axes[p] for p in paths))]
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
    if isinstance(seed, bool) or not isinstance(seed, int) or seed < 0:
        raise CaseSpecError("seed must be an integer of at least zero")


def _finite(value: Any) -> bool:
    return isinstance(value, (int, float)) and not isinstance(value, bool) and math.isfinite(value)


def _check_ranges(ranges: dict[str, tuple[float, float]]) -> None:
    if not ranges:
        raise CaseSpecError("ranges must not be empty")
    for path, bounds in ranges.items():
        _parts(path)
        if not isinstance(bounds, (list, tuple)) or len(bounds) != 2:
            raise CaseSpecError(f"range {path!r} requires two bounds")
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


def _correlation_factor(matrix: np.ndarray) -> np.ndarray:
    # Cholesky alone can succeed on repeated rows after roundoff.
    if np.linalg.matrix_rank(matrix) < len(matrix):
        raise np.linalg.LinAlgError("singular correlation")
    return np.linalg.cholesky(matrix)


def _check_correlation(correlation: Any, size: int) -> tuple[np.ndarray, np.ndarray]:
    # finite_values refuses masked entries, also inside a list of masked rows.
    try:
        matrix = validate.finite_values("correlation", correlation)
    except ValueError:
        raise CaseSpecError(
            "correlation must be a square matrix of finite, unmasked numbers") from None
    if matrix.shape != (size, size):
        raise CaseSpecError(f"correlation must be {size} x {size}, one row per range")
    if not np.all(np.isfinite(matrix)) or np.any(np.abs(matrix) > 1.0):
        raise CaseSpecError("correlation entries must be finite and within [-1, 1]")
    if not np.allclose(np.diag(matrix), 1.0) or not np.allclose(matrix, matrix.T):
        raise CaseSpecError("correlation must be symmetric with a unit diagonal")
    try:
        return matrix, _correlation_factor(matrix)
    except np.linalg.LinAlgError:
        raise CaseSpecError("correlation must be positive definite") from None


def correlated_latin_hypercube(
    base: dict[str, Any], ranges: dict[str, tuple[float, float]], *, correlation: Any,
    n_samples: int, seed: int,
) -> list[dict[str, Any]]:
    """Latin hypercube cases whose ranges carry the target rank ``correlation``.

    ``correlation`` is a symmetric positive-definite matrix with one row per
    range, in range order. The Iman-Conover (1982) method, as coded here
    (the paper's score choice is assumed, not checked), builds van der
    Waerden scores ``Phi^-1(i / (n + 1))`` in independent random orders,
    corrects their sample correlation ``E`` to the target ``C`` with
    ``T = S (Q^-1)^T P^T`` (``P``, ``Q`` the lower Cholesky factors of ``C``
    and ``E``), then orders each Latin hypercube column to the ranks of ``T``.
    Each value stays in its stratum; only the pairing changes.
    """
    validate_case_spec(base)
    _check_count_seed(n_samples, seed)
    _check_ranges(ranges)
    target, p = _check_correlation(correlation, len(ranges))
    if n_samples < len(ranges) + 1:
        raise CaseSpecError("n_samples must exceed the number of ranges")
    rng = np.random.default_rng(seed)
    columns = _lhs_columns(ranges, n_samples, rng)
    normal = NormalDist()
    scores = np.array([normal.inv_cdf(i / (n_samples + 1)) for i in range(1, n_samples + 1)])
    # EnvStats simulateMvMatrix, step 5: redraw singular permutations.
    # Keep the LHS columns and the seeded generator, and bound the retries.
    for _ in range(64):
        s = np.column_stack([rng.permutation(scores) for _ in ranges])
        score_corr = np.atleast_2d(np.corrcoef(s, rowvar=False))
        try:
            q = _correlation_factor(score_corr)
            break
        except np.linalg.LinAlgError:
            continue
    else:
        raise CaseSpecError("score correlation is singular; use more samples")
    t = s @ np.linalg.inv(q).T @ p.T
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
    """Return the table's paths and its occupied cells with probabilities.

    Domain: ``paths`` is a non-empty list of distinct variable paths. Each cell
    holds one value per path and a weight. Every value must be one
    ``_plain_value`` accepts (as for ``full_factorial``): a finite real scalar,
    non-numeric text, or a list or mapping of these. NaN, None, booleans,
    numeric text, dates, times, time spans, complex and masked values are
    refused. A weight must be a finite real scalar of at least zero
    (``validate.non_negative``), so booleans and time spans are refused as
    well. Cells are compared with numbers as ``float``, so ``1`` and ``1.0``
    are one cell. Weights of any finite size give probabilities: when the sum
    overflows, the weights are first scaled by a power of two.
    """
    if not isinstance(table, dict) or not isinstance(table.get("paths"), list):
        raise CaseSpecError("table needs 'paths' (a list) and 'cells'")
    paths = table["paths"]
    for path in paths:
        _parts(path)
    if not paths or len(set(paths)) != len(paths):
        raise CaseSpecError("table paths must be distinct and not empty")
    cells = table.get("cells")
    if not isinstance(cells, list) or not cells:
        raise CaseSpecError("table needs at least one cell")
    seen, occupied = set(), []
    for index, cell in enumerate(cells):
        values, weight = (cell.get("values"), cell.get("weight")) if isinstance(cell, dict) \
            else (None, None)
        if not isinstance(values, list) or len(values) != len(paths):
            raise CaseSpecError(f"cell {index}: needs one value per path ({len(paths)})")
        values = [_plain_value(f"cell {index} value {k}", v) for k, v in enumerate(values)]
        try:
            weight = validate.non_negative(f"cell {index} weight", weight)
        except (TypeError, ValueError) as exc:
            raise CaseSpecError(f"cell {index} weight must be a finite real number "
                                f"of at least zero ({exc})") from None
        # Numeric equality, so [1, 6.0] and [1.0, 6.0] are the same cell.
        key = _value_key(values)
        if key in seen:
            raise CaseSpecError(f"cell {index}: repeats the values of an earlier cell")
        seen.add(key)
        if weight > 0:
            occupied.append((values, weight))
    if not occupied:
        raise CaseSpecError("table weights sum to zero")
    try:
        total = math.fsum(w for _, w in occupied)
    except OverflowError:
        # Only weights near the float limit (about 1.8e308) get here. The
        # power-of-two scale brings the largest below 1; it is exact for every
        # weight that stays at least 2**-1022 (a weight of at least 4 before).
        shift = -math.frexp(max(w for _, w in occupied))[1]
        occupied = [(values, math.ldexp(w, shift)) for values, w in occupied]
        total = math.fsum(w for _, w in occupied)
    return paths, [(values, w / total) for values, w in occupied]


def joint_table_cases(base: dict[str, Any], table: dict[str, Any]) -> list[dict[str, Any]]:
    """One case per cell of positive weight, with ``parameters.probability``.

    ``table`` is ``{"paths": [...], "cells": [{"values": [...], "weight": w}]}``.
    Weights are occurrence counts or probabilities; they are divided by their
    sum. Cells of zero weight give no case. Cell order is kept. The accepted
    values and weights are those of ``_check_table``: NaN, None, booleans,
    numeric text, dates, times, time spans, complex and masked entries are
    refused with a ``CaseSpecError``.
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
    each ``case_id`` includes the sample index. The table is checked as for
    ``joint_table_cases``; ``n_samples`` is a positive ``int`` and ``seed`` an
    ``int`` of at least zero (booleans and NumPy scalars are refused).
    """
    validate_case_spec(base)
    _check_count_seed(n_samples, seed)
    paths, occupied = _check_table(table)
    rng = np.random.default_rng(seed)
    probabilities = np.array([p for _, p in occupied])
    picks = rng.choice(len(occupied), size=n_samples, p=probabilities / probabilities.sum())
    cases = []
    for index, pick in enumerate(picks):
        parameters = dict(zip(paths, copy.deepcopy(occupied[pick][0])))
        spec = _make(base, parameters)
        spec["parameters"].update(probability=occupied[pick][1], seed=seed, sample=index)
        spec["case_id"] = _case_id(base["case_id"], {**parameters, "seed": seed, "sample": index})
        cases.append(spec)
    return cases


def _coefficients(name: str, values: Any) -> list[float]:
    if (not isinstance(values, (list, tuple)) or len(values) != 3
            or not all(_finite(v) for v in values)):
        raise CaseSpecError(f"tp_given_hs.{name} must be three finite numbers")
    return [float(v) for v in values]


def _check_joint_model(model: Any) -> tuple[str, str, dict[str, float], list[float], list[float]]:
    if not isinstance(model, dict):
        raise CaseSpecError("model must be a mapping with hs_path, tp_path, hs and tp_given_hs")
    hs_path, tp_path = model.get("hs_path"), model.get("tp_path")
    if not isinstance(hs_path, str) or not isinstance(tp_path, str):
        raise CaseSpecError("model needs hs_path and tp_path as dotted paths")
    _parts(hs_path)
    _parts(tp_path)
    if hs_path == tp_path:
        raise CaseSpecError("hs_path and tp_path must be distinct")
    if hs_path.startswith(tp_path + ".") or tp_path.startswith(hs_path + "."):
        raise CaseSpecError("hs_path and tp_path must not overlap")
    hs = model.get("hs")
    if not isinstance(hs, dict) or hs.get("distribution") != "weibull_3p":
        raise CaseSpecError("model.hs.distribution must be 'weibull_3p'")
    weibull = {}
    for key in ("scale", "shape", "location"):
        value = hs.get(key)
        if not _finite(value) or (key != "location" and value <= 0):
            raise CaseSpecError(f"hs.{key} must be finite" + ("" if key == "location"
                                                              else " and positive"))
        weibull[key] = float(value)
    if weibull["location"] < 0:
        raise CaseSpecError("hs.location must not be negative")
    if "lower_tail" in hs:
        weibull.update(_check_lower_tail(hs["lower_tail"], weibull))
    tp = model.get("tp_given_hs")
    if not isinstance(tp, dict) or tp.get("distribution") != "lognormal":
        raise CaseSpecError("model.tp_given_hs.distribution must be 'lognormal'")
    return (hs_path, tp_path, weibull, _coefficients("mu", tp.get("mu")),
            _coefficients("sigma", tp.get("sigma")))


def _weibull_hs(weibull: dict[str, float], u: float) -> float:
    return weibull["location"] + weibull["scale"] * (-math.log1p(-u)) ** (1.0 / weibull["shape"])


def _check_lower_tail(tail: Any, weibull: dict[str, float]) -> dict[str, float]:
    """Validate ``hs.lower_tail``: a log-normal tail joined to the Weibull at ``join_probability``.

    Below the join, ``Hs(u) = join_hs_m exp(sigma_ln (Phi^-1(u) - Phi^-1(p)))``.
    ``join_hs_m`` must equal the Weibull quantile at ``p`` (relative 1e-9), so
    the distribution function of Hs is continuous at the join.
    """
    if not isinstance(tail, dict) or tail.get("distribution") != "lognormal_joined":
        raise CaseSpecError("hs.lower_tail.distribution must be 'lognormal_joined'")
    p, eta, s = (tail.get(k) for k in ("join_probability", "join_hs_m", "sigma_ln"))
    if not _finite(p) or not 0.0 < p < 1.0:
        raise CaseSpecError("hs.lower_tail.join_probability must lie inside (0, 1)")
    if not _finite(s) or s <= 0:
        raise CaseSpecError("hs.lower_tail.sigma_ln must be finite and positive")
    expected = _weibull_hs(weibull, float(p))
    if not _finite(eta) or not math.isclose(float(eta), expected, rel_tol=1e-9) or expected <= 0:
        raise CaseSpecError(f"hs.lower_tail.join_hs_m must equal the Weibull quantile "
                            f"{expected:g} at join_probability {p:g}")
    return {"join_probability": float(p), "join_hs_m": float(eta), "sigma_ln": float(s)}


def _joint_quantile(weibull: dict[str, float], mu: list[float], sigma: list[float],
                    u_hs: float, u_tp: float) -> tuple[float, float]:
    if "join_probability" in weibull and u_hs < weibull["join_probability"]:
        nd = NormalDist()
        hs = weibull["join_hs_m"] * math.exp(
            weibull["sigma_ln"] * (nd.inv_cdf(u_hs) - nd.inv_cdf(weibull["join_probability"])))
    else:
        hs = _weibull_hs(weibull, u_hs)
    try:
        mean = mu[0] + mu[1] * hs ** mu[2]
        spread = sigma[0] + sigma[1] * math.exp(sigma[2] * hs)
    except (ZeroDivisionError, OverflowError):
        raise CaseSpecError(f"tp_given_hs coefficients are not finite at Hs {hs:g}") from None
    if not (math.isfinite(mean) and math.isfinite(spread)) or spread <= 0:
        raise CaseSpecError(f"tp_given_hs gives sigma {spread:g} at Hs {hs:g}; "
                            "sigma must be finite and positive over the sampled Hs")
    return hs, math.exp(mean + spread * NormalDist().inv_cdf(u_tp))


def hs_tp_conditional_quantile(model: dict[str, Any], u_hs: float,
                               u_tp: float) -> tuple[float, float]:
    """(Hs, Tp) at non-exceedance probability ``u_hs`` of Hs and ``u_tp`` of Tp given Hs.

    ``Hs = location + scale (-ln(1 - u_hs))**(1/shape)``, or, with an optional
    ``hs.lower_tail`` and ``u_hs`` below its ``join_probability`` p,
    ``Hs = join_hs_m exp(sigma_ln (Phi^-1(u_hs) - Phi^-1(p)))``;
    ``Tp = exp(mu(Hs) + sigma(Hs) Phi^-1(u_tp))``. Both probabilities must lie
    in the open interval (0, 1). Units are those of the caller's coefficients.
    """
    _, _, weibull, mu, sigma = _check_joint_model(model)
    for u in (u_hs, u_tp):
        if not _finite(u) or not 0.0 < u < 1.0:
            raise CaseSpecError("probabilities must be finite and inside (0, 1)")
    return _joint_quantile(weibull, mu, sigma, float(u_hs), float(u_tp))


def parametric_joint_sample(
    base: dict[str, Any], model: dict[str, Any], *, n_samples: int, seed: int,
) -> list[dict[str, Any]]:
    """``n_samples`` cases from a parametric Hs-Tp model, one per probability stratum.

    ``model`` is ``{"hs_path", "tp_path", "hs": {"distribution": "weibull_3p",
    "scale", "shape", "location"}, "tp_given_hs": {"distribution": "lognormal",
    "mu": [a0, a1, a2], "sigma": [b0, b1, b2]}}``. A seeded Latin hypercube
    over (u_hs, u_tp) is mapped through ``hs_tp_conditional_quantile``, so each
    of the ``n_samples`` strata of the Hs distribution and of the conditional Tp
    distribution holds one case. The model is recorded in
    ``parameters.joint_model``.
    """
    validate_case_spec(base)
    _check_count_seed(n_samples, seed)
    hs_path, tp_path, weibull, mu, sigma = _check_joint_model(model)
    # Keep the caller's metadata, but store YAML-safe Python coefficients.
    recorded = copy.deepcopy(model)
    for key, value in weibull.items():
        if key in ("scale", "shape", "location"):
            recorded["hs"][key] = value
        else:
            recorded["hs"]["lower_tail"][key] = value
    recorded["tp_given_hs"].update(mu=mu, sigma=sigma)
    rng = np.random.default_rng(seed)
    columns = _lhs_columns({"u_hs": (0.0, 1.0), "u_tp": (0.0, 1.0)}, n_samples, rng)
    cases = []
    for index, (u_hs, u_tp) in enumerate(zip(columns["u_hs"], columns["u_tp"])):
        # rng.random() lies in [0, 1); a zero draw in stratum 0 is moved inside (0, 1).
        u_hs, u_tp = (0.5 / (n_samples * 1e6) if u == 0 else u for u in (u_hs, u_tp))
        hs, tp = _joint_quantile(weibull, mu, sigma, u_hs, u_tp)
        spec = _make(base, {hs_path: hs, tp_path: tp})
        spec["parameters"].update(seed=seed, sample=index, joint_model=copy.deepcopy(recorded))
        cases.append(spec)
    return cases


def dump_yaml(cases: list[dict[str, Any]], path: str | Path) -> Path:
    """Write the cases as one YAML document (a list) and return the path."""
    path = Path(path)
    path.write_text(yaml.safe_dump(cases, sort_keys=False), encoding="utf-8")
    return path
