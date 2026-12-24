"""One comparison for every code check that sits exactly at its limit."""

import math

import numpy as np

#: Relative tolerance of the comparison. It covers floating-point rounding only;
#: it is not an engineering margin.
LIMIT_REL_TOL: float = 1e-9


def within_limit(value: float, limit: float) -> bool:
    """True when ``value`` is at most ``limit``, with equality judged to 1e-9 relative.

    A demand equal to its capacity can give a utilisation of 1.0000000000000002;
    that passes, 1.000001 does not. For a minimum requirement pass the requirement
    first: ``within_limit(required, provided)``. Where equality itself is outside
    the limit, use ``not within_limit(limit, value)`` for strictly below.
    NaN is never within a limit. Reported numbers are not changed.
    """
    return bool(value <= limit or math.isclose(value, limit, rel_tol=LIMIT_REL_TOL, abs_tol=0.0))


#: Relative tolerance of :func:`ceil_count`. Binary rounding of a ratio built
#: from a handful of products and quotients is a few parts in 1e16; 1e-12
#: covers it with margin and stays far below a fraction of one item even at
#: counts in the millions (1e-6 of an anode at a ratio of 1e6).
COUNT_REL_TOL: float = 1e-12


def ceil_count(ratio: float) -> int:
    """Smallest whole number that covers ``ratio``, ignoring binary rounding.

    ``math.ceil`` turns a ratio of exactly 511 that binary arithmetic gives as
    511.00000000000006 into 512; this returns 511. A ratio more than
    :data:`COUNT_REL_TOL` (relative) above a whole number still rounds up, so
    the result ``n`` always satisfies ``within_limit(ratio, n)``. NaN and
    infinite ratios raise ``ValueError``.
    """
    x = float(ratio)
    if not math.isfinite(x):
        raise ValueError(f"ratio must be finite, got {ratio!r}")
    n = math.ceil(x)
    if n >= 1 and x - (n - 1) <= COUNT_REL_TOL * abs(x):
        return n - 1
    return n


def within_limit_each(values, limits) -> np.ndarray:
    """:func:`within_limit` for every element of an array, with broadcasting."""
    values, limits = np.asarray(values, dtype=float), np.asarray(limits, dtype=float)
    with np.errstate(invalid="ignore"):  # inf - inf; math.isclose is False there too
        close = np.abs(values - limits) <= LIMIT_REL_TOL * np.maximum(np.abs(values), np.abs(limits))
    return (values <= limits) | (close & np.isfinite(values) & np.isfinite(limits))


def display_round(value: float, digits: int, limit: float, max_digits: int = 12) -> float:
    """Round ``value`` for a report so that it never reads as ``limit`` unless it is.

    Verdicts compare full values (:func:`within_limit`); rounding is for display only.
    A utilisation of 1.00004 rounded to 2 digits reads 1.0 beside its FAIL, so this
    adds digits until the shown value differs from the limit, up to ``max_digits``
    (#5414). A value within :data:`LIMIT_REL_TOL` of the limit is shown as the limit.
    """
    value = float(value)
    shown = round(value, digits)
    if not math.isfinite(value) or shown != limit or value == limit:
        return shown
    if math.isclose(value, limit, rel_tol=LIMIT_REL_TOL, abs_tol=0.0):
        return float(limit)
    for n in range(digits + 1, max_digits + 1):
        shown = round(value, n)
        if shown != limit:
            return shown
    return value
