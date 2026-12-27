"""Run a YAML uncertainty study end to end (#1427).

The study front door (:class:`~digitalmodel.uncertainty.config.UncertaintyStudy`)
names priors, a design, an evaluator and the outputs. This module resolves the
evaluator, samples the design, runs every sample and returns the run matrix
with its percentile, tornado and Spearman summaries.

Built-in evaluators wrap existing digitalmodel calculations; any other callable
is reached by ``dotted_path`` (``package.module:function``). Constants are
fixed inputs merged into every sample; they are not uncertain and do not
appear in the run matrix.
"""

from __future__ import annotations

import importlib
import operator
from collections.abc import Callable, Mapping
from dataclasses import dataclass

import pandas as pd

from digitalmodel.uncertainty.analytics import (
    percentile_summary,
    spearman_ranks,
    tornado,
)
from digitalmodel.uncertainty.config import UncertaintyStudy
from digitalmodel.uncertainty.doe import sample_lhs, sample_random
from digitalmodel.uncertainty.evaluator import run_matrix

EvaluatorFn = Callable[[dict[str, float]], Mapping[str, float]]


def arps_decline_evaluator(sample: dict[str, float]) -> dict[str, float]:
    """Arps (1945) rate and cumulative volume at ``days``.

    Inputs: ``qi`` initial rate, ``decline`` nominal initial decline (1/day),
    ``b`` hyperbolic exponent in [0, 1] and ``days`` elapsed time, in the
    caller's consistent units. Outputs ``cumulative`` (rate units x days) and
    ``rate`` at ``days``. Calculation: :mod:`digitalmodel.marine_ops.arps`.
    """
    from digitalmodel.marine_ops.arps import arps_cumulative, arps_rate

    qi, decline, b, days = (float(sample[k]) for k in ("qi", "decline", "b", "days"))
    if not 0.0 <= b <= 1.0:
        raise ValueError(f"b must lie in [0, 1], got {b}")
    if decline < 0.0 or days < 0.0:
        raise ValueError("decline and days must be non-negative")
    return {
        "cumulative": arps_cumulative(qi, decline, b, days),
        "rate": arps_rate(qi, decline, b, days),
    }


BUILTIN_EVALUATORS: dict[str, EvaluatorFn] = {
    "arps_decline": arps_decline_evaluator,
}

_OPERATORS = {"<=": operator.le, "<": operator.lt, ">=": operator.ge, ">": operator.gt}


def resolve_evaluator(study: UncertaintyStudy) -> EvaluatorFn:
    """Return the study's evaluator callable from ``builtin`` or ``dotted_path``."""
    cfg = study.evaluator
    if cfg.builtin is not None:
        try:
            return BUILTIN_EVALUATORS[cfg.builtin]
        except KeyError:
            raise ValueError(
                f"unknown builtin evaluator {cfg.builtin!r}; "
                f"available: {sorted(BUILTIN_EVALUATORS)}"
            ) from None
    path = cfg.dotted_path
    module_name, sep, attr = path.partition(":")
    if not sep:
        module_name, _, attr = path.rpartition(".")
    if not module_name or not attr:
        raise ValueError(f"dotted_path {path!r} must be 'package.module:function'")
    target = getattr(importlib.import_module(module_name), attr)
    if not callable(target) and not hasattr(target, "run"):
        raise TypeError(f"dotted_path {path!r} is not callable")
    return target


@dataclass(frozen=True)
class StudyResult:
    """Run matrix plus the summaries of the primary output."""

    runs: pd.DataFrame
    percentiles: dict[str, float]
    tornado: pd.DataFrame
    spearman: pd.DataFrame
    screening_fraction: float | None


def _output_column(runs: pd.DataFrame, inputs: list[str], name: str, role: str) -> str:
    """Return ``name`` as an evaluator output present on every row.

    A prior name is an input, never an output: ``run_matrix`` stores a
    same-named evaluator result as ``output_<name>``, so the bare name is
    refused as ambiguous and the caller must name ``output_<name>``.
    """
    if name in inputs:
        hint = (
            f"; the evaluator's own value is column 'output_{name}'"
            if f"output_{name}" in runs.columns
            else ""
        )
        raise ValueError(f"{role} {name!r} names a sampled input, not an evaluator output{hint}")
    if name not in runs.columns:
        raise KeyError(f"{role} {name!r} not returned by the evaluator")
    missing = int(runs[name].isna().sum())
    if missing:
        raise ValueError(f"{role} {name!r} is missing on {missing} of {len(runs)} rows")
    return name


def _check_output_keys(
    outputs: Mapping[str, float], inputs: list[str], sources: dict[str, str]
) -> None:
    """Refuse output keys that share a run-matrix column.

    ``run_matrix`` stores an output named like a prior as ``output_<name>``,
    so ``qi`` and ``output_qi`` would land in one column and the later key
    would win. Each column shall also come from the same evaluator key on
    every row; ``sources`` maps column to key across the samples.
    """
    seen: dict[str, str] = {}
    for key in outputs:
        column = f"output_{key}" if key in inputs else key
        if column in inputs:
            # Priors qi and output_qi: key qi lands on input output_qi.
            raise ValueError(
                f"evaluator output {key!r} maps to column {column!r}, which is "
                f"a sampled input; rename the output"
            )
        if column in seen:
            raise ValueError(
                f"evaluator outputs {seen[column]!r} and {key!r} both map to "
                f"column {column!r}; rename one of them"
            )
        seen[column] = key
        first = sources.setdefault(column, key)
        if first != key:
            raise ValueError(
                f"column {column!r} comes from evaluator key {first!r} on one row "
                f"and {key!r} on another; return one key on every row"
            )


def run_study(study: UncertaintyStudy) -> StudyResult:
    """Sample, evaluate and summarise one study.

    ``screening_fraction`` is the share of samples whose screening metric
    satisfies the configured comparison, or None without a screening rule.
    It is a sample statistic, not an acceptance verdict.
    """
    sampler = sample_lhs if study.doe.method == "lhs" else sample_random
    samples = sampler(study.priors, study.doe.n_samples, study.doe.seed)
    constants = dict(study.evaluator.constants)
    clash = sorted(set(constants) & set(samples.columns))
    if clash:
        raise ValueError(f"constants repeat prior names: {clash}")
    evaluator = resolve_evaluator(study)
    inputs = list(samples.columns)
    sources: dict[str, str] = {}

    def call(sample: dict[str, float]) -> Mapping[str, float]:
        merged = {**constants, **sample}
        if hasattr(evaluator, "run"):
            outputs = evaluator.run(merged)
        else:
            outputs = evaluator(merged)
        if isinstance(outputs, Mapping):
            _check_output_keys(outputs, inputs, sources)
        return outputs

    runs = run_matrix(call, samples)
    primary = _output_column(runs, inputs, study.outputs.primary, "primary output")
    screening = study.outputs.screening
    fraction = None
    if screening is not None:
        metric = _output_column(runs, inputs, screening.metric, "screening metric")
        # A low-precision column can round the threshold to a passing value.
        values = runs[metric].astype("float64", copy=False)
        passed = _OPERATORS[screening.operator](values, screening.threshold)
        fraction = float(passed.mean())
    return StudyResult(
        runs=runs,
        percentiles=percentile_summary(runs, primary),
        tornado=tornado(runs, inputs, primary),
        spearman=spearman_ranks(runs, inputs, primary),
        screening_fraction=fraction,
    )
