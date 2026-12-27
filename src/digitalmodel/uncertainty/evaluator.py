from __future__ import annotations

import math
from collections.abc import Callable, Mapping
from numbers import Real
from typing import Protocol

import pandas as pd


class Evaluator(Protocol):
    def run(self, sample: dict[str, float]) -> dict[str, float]:
        """Evaluate one uncertainty sample and return scalar outputs."""


def _call_evaluator(
    evaluator: Evaluator | Callable[[dict[str, float]], Mapping[str, float]],
    sample: dict[str, float],
) -> Mapping[str, float]:
    if hasattr(evaluator, "run"):
        return evaluator.run(sample)
    return evaluator(sample)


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


def run_matrix(
    evaluator: Evaluator | Callable[[dict[str, float]], Mapping[str, float]],
    samples: pd.DataFrame,
) -> pd.DataFrame:
    """Run an evaluator over a sample matrix and return inputs plus outputs.

    Output columns that collide with input names are prefixed with ``output_``.
    Evaluator exceptions abort the batch and name the row index that failed.
    """
    rows: list[dict[str, float]] = []
    if not samples.columns.is_unique:
        raise ValueError("duplicate sample columns")
    input_columns = list(samples.columns)
    sources: dict[str, str] = {}
    for row_index, row in samples.iterrows():
        sample = row.to_dict()
        for name, value in sample.items():
            if isinstance(value, bool) or not isinstance(value, Real) or not math.isfinite(value):
                raise ValueError(f"sample {name!r} at row {row_index} must be a finite scalar")
        try:
            outputs = _call_evaluator(evaluator, sample.copy())
            if isinstance(outputs, Mapping):
                _check_output_keys(outputs, input_columns, sources)
        except Exception as exc:
            raise RuntimeError(f"Evaluator failed at row {row_index}: {exc}") from exc
        if not isinstance(outputs, Mapping):
            raise TypeError(f"Evaluator row {row_index} did not return a mapping")
        combined = dict(sample)
        for key, value in outputs.items():
            # bool is a Real subclass; a pass/fail flag is not a scalar result.
            if (isinstance(value, bool) or not isinstance(value, Real)
                    or not math.isfinite(float(value))):
                raise ValueError(
                    f"Evaluator output {key!r} at row {row_index} must be a finite scalar"
                )
            output_key = f"output_{key}" if key in input_columns else key
            combined[output_key] = value
        rows.append(combined)
    return pd.DataFrame(rows)
