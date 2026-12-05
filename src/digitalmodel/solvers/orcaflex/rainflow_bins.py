"""One definition of the OrcaFlex rainflow histogram bins (#4349).

``rain_flow: {bins: n, range: [start, end]}`` means n equal-width bins over
[start, end], the reading ``np.histogram(..., bins=n, range=(start, end))``
uses. Per-run histograms, detailed histograms and cumulative histograms all
take their edges from here, so the row labels match the counts.
"""

import math
import numbers

import numpy as np


def rainflow_bin_edges(rain_flow):
    """Return the n + 1 bin edges for a ``rain_flow`` settings block."""
    count = rain_flow.get("bins")
    if isinstance(count, bool) or not isinstance(count, numbers.Integral) or count < 1:
        raise ValueError(f"rain_flow bins must be a positive integer bin count, got {count!r}")
    span = rain_flow.get("range")
    if span is None or len(span) != 2:
        raise ValueError(f"rain_flow range must be [start, end], got {span!r}")
    start, end = span
    if not all(isinstance(v, numbers.Real) and not isinstance(v, bool) and math.isfinite(v) for v in span) or end <= start:
        raise ValueError(f"rain_flow range must be finite with end > start, got {span!r}")
    return np.linspace(start, end, int(count) + 1)
