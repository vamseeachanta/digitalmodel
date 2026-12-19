"""One comparison for every code check that sits exactly at its limit."""

import math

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
