"""One definition of the OrcaFlex rainflow histogram bins (#4349).

``rain_flow: {bins: n, range: [start, end]}`` means n equal-width bins over
[start, end], the reading ``np.histogram(..., bins=n, range=(start, end))``
uses. Per-run histograms, detailed histograms and cumulative histograms all
take their edges from here, so the row labels match the counts.
"""

import math
import numbers
from collections.abc import Mapping, Sequence
from typing import Any

import numpy as np
from numpy.typing import ArrayLike, NDArray


class RainflowError(ValueError):
    """Invalid rain_flow settings or half cycles outside the histogram range.

    Post-processing callers re-raise it, so a bad histogram stops the run
    instead of dropping that file's half cycles (#4436).
    """


def rainflow_bin_edges(rain_flow: Mapping[str, Any]) -> NDArray[np.floating[Any]]:
    """Return the n + 1 bin edges for a ``rain_flow`` settings block."""
    count = rain_flow.get("bins")
    if isinstance(count, bool) or not isinstance(count, numbers.Integral) or count < 1:
        raise RainflowError(f"rain_flow bins must be a positive integer bin count, got {count!r}")
    span: Sequence[float] | None = rain_flow.get("range")
    if span is None or len(span) != 2:
        raise RainflowError(f"rain_flow range must be [start, end], got {span!r}")
    start, end = span
    if not all(isinstance(v, numbers.Real) and not isinstance(v, bool) and math.isfinite(v) for v in span) or end <= start:
        raise RainflowError(f"rain_flow range must be finite with end > start, got {span!r}")
    return np.linspace(start, end, int(count) + 1)


def rainflow_settings(cfg: Mapping[str, Any]) -> Mapping[str, Any]:
    """Return the one ``rain_flow`` block a configuration declares.

    Per-run histograms read ``default.Analysis.rain_flow`` and cumulative
    histograms read ``default.rain_flow``. Either location is accepted. When
    both are present they must describe the same bins: the same count and
    the same range compared as floats (a tuple or a list, an int or a float),
    and the same ``BinLabels`` when both give labels. The bin-start and bin-end
    column names from either block are returned as a list in that order.
    """
    default = cfg["default"]
    analysis = default.get("Analysis") or {}
    nested = _normalise_bin_labels(analysis.get("rain_flow"))
    top = _normalise_bin_labels(default.get("rain_flow"))
    if nested is None:
        if top is None:
            raise RainflowError("rain_flow settings are missing: declare default.rain_flow")
        return top
    if top is None:
        return nested
    nested_labels = nested.get("BinLabels")
    top_labels = top.get("BinLabels")
    if _bins_key(nested) != _bins_key(top) or (
        nested_labels is not None and top_labels is not None and nested_labels != top_labels
    ):
        raise RainflowError(
            "rain_flow settings differ between default.Analysis.rain_flow "
            f"{dict(nested)} and default.rain_flow {dict(top)}; declare one block")
    merged = {**dict(top), **dict(nested)}
    if nested_labels is None and top_labels is not None:
        merged["BinLabels"] = top_labels
    return merged


def _normalise_bin_labels(block: Mapping[str, Any] | None) -> Mapping[str, Any] | None:
    """Validate the two column names without changing the supplied block."""
    if block is None or block.get("BinLabels") is None:
        return block
    labels = block["BinLabels"]
    if not isinstance(labels, (list, tuple)) or len(labels) != 2:
        raise RainflowError(
            "rain_flow BinLabels must be a list or tuple of two column names (start, end)"
        )
    for label in labels:
        try:
            hash(label)
        except TypeError as exc:
            raise RainflowError("rain_flow BinLabels column names must be hashable") from exc
    return {**block, "BinLabels": list(labels)}


def _bins_key(rain_flow: Mapping[str, Any]) -> tuple[int, float, float]:
    """The fields that define the bins: count and range as floats."""
    edges = rainflow_bin_edges(rain_flow)  # validates both fields first
    return len(edges) - 1, float(edges[0]), float(edges[-1])


def rainflow_bin_starts(rain_flow: Mapping[str, Any]) -> list[int] | list[float]:
    """Bin starts for the cumulative sheet's "bins" column.

    Integral starts are returned as int, the dtype the column had when it was
    built with range() before #4436; fractional starts stay float.
    """
    starts = rainflow_bin_edges(rain_flow)[:-1]
    if all(float(start).is_integer() for start in starts):
        return [int(start) for start in starts]
    return [float(start) for start in starts]


def rainflow_histogram(
    half_cycles: ArrayLike, rain_flow: Mapping[str, Any]
) -> NDArray[np.intp]:
    """Count rainflow half cycles in the ``rain_flow`` bins.

    ``np.histogram(range=...)`` silently drops values outside the range, which
    loses the largest half cycles. Any half cycle outside [start, end] raises.
    """
    edges = rainflow_bin_edges(rain_flow)
    values = np.asarray(half_cycles, dtype=float).ravel()
    if not np.isfinite(values).all():
        raise RainflowError("rain_flow half cycles must be finite")
    outside = int(((values < edges[0]) | (values > edges[-1])).sum())
    if outside:
        raise RainflowError(
            f"{outside} rain_flow half cycle(s) outside range [{edges[0]}, {edges[-1]}]; "
            f"largest {values.max()}; widen rain_flow range")
    counts, _ = np.histogram(values, bins=edges)
    return counts
