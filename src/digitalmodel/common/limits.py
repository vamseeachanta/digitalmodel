"""One comparison for every code check that sits exactly at its limit."""

import math

import numpy as np

from digitalmodel.common.validate import real

#: Relative tolerance of the comparison. It covers floating-point rounding only;
#: it is not an engineering margin.
LIMIT_REL_TOL: float = 1e-9


def within_limit(value: float, limit: float) -> bool:
    """True when ``value`` is at most ``limit``, with equality judged to 1e-9 relative.

    A demand equal to its capacity can give a utilisation of 1.0000000000000002;
    that passes, 1.000001 does not. For a minimum requirement pass the requirement
    first: ``within_limit(required, provided)``. Where equality itself is outside
    the limit, use ``strictly_below(value, limit)``.
    NaN is never within a limit. Reported numbers are not changed.
    """
    value, limit = float(value), float(limit)
    return bool(value <= limit or math.isclose(value, limit, rel_tol=LIMIT_REL_TOL, abs_tol=0.0))


def strictly_below(value: float, limit: float) -> bool:
    """Compare real scalars, excluding equality and differences within roundoff.

    Nonfinite readings fail the check. Non-real inputs, including booleans,
    raise TypeError.
    """
    value, limit = real("value", value), real("limit", limit)
    return math.isfinite(value) and math.isfinite(limit) and not within_limit(limit, value)


def within_limit_each(values, limits) -> np.ndarray:
    """:func:`within_limit` for every element of an array, with broadcasting."""
    from digitalmodel.common.validate import real_values

    values, limits = real_values("values", values), real_values("limits", limits)
    with np.errstate(invalid="ignore"):  # inf - inf; math.isclose is False there too
        close = np.abs(values - limits) <= LIMIT_REL_TOL * np.maximum(np.abs(values), np.abs(limits))
    return (values <= limits) | (close & np.isfinite(values) & np.isfinite(limits))


def display_round(value: float, digits: int, limit: float, max_digits: int = 12) -> float:
    """Round ``value`` for a report so that it never reads as ``limit`` unless it is.

    Verdicts compare full values (:func:`within_limit`); rounding is for display only.
    A utilisation of 1.00004 rounded to 2 digits reads 1.0 beside its FAIL, so this
    adds digits until the shown value stays on the same side of the limit, up to ``max_digits``
    (#5414). A value within :data:`LIMIT_REL_TOL` of the limit is shown as the limit.
    """
    value, limit = float(value), float(limit)
    if not math.isfinite(value) or not math.isfinite(limit):
        return round(value, digits)
    if math.isclose(value, limit, rel_tol=LIMIT_REL_TOL):
        return limit
    for n in range(digits, max(digits, max_digits) + 1):
        shown = round(value, n)
        if (value < limit and shown < limit) or (value > limit and shown > limit):
            return shown
    return value
