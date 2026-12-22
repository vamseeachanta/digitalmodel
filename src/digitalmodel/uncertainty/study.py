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

    def call(sample: dict[str, float]) -> Mapping[str, float]:
        merged = {**constants, **sample}
        if hasattr(evaluator, "run"):
            return evaluator.run(merged)
        return evaluator(merged)

    runs = run_matrix(call, samples)
    primary = study.outputs.primary
    if primary not in runs.columns:
        raise KeyError(f"primary output {primary!r} not returned by the evaluator")
    inputs = list(samples.columns)
    screening = study.outputs.screening
    fraction = None
    if screening is not None:
        if screening.metric not in runs.columns:
            raise KeyError(f"screening metric {screening.metric!r} not in the run matrix")
        passed = _OPERATORS[screening.operator](runs[screening.metric], screening.threshold)
        fraction = float(passed.mean())
    return StudyResult(
        runs=runs,
        percentiles=percentile_summary(runs, primary),
        tornado=tornado(runs, inputs, primary),
        spearman=spearman_ranks(runs, inputs, primary),
        screening_fraction=fraction,
    )
