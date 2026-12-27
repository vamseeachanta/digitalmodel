"""Scalar checks and decimal limit handling for the migrated screens.

The assetutilities v0.2.1 dependency predates these helpers. Preserve the
argument names, exceptions and threshold decisions of assetutilities #341.
"""

from __future__ import annotations

import math
import numbers
import sys
from fractions import Fraction


def _number(name: str, value: object) -> float:
    """Return ``value`` as a float, or raise when it is missing or not finite."""
    if value is None:
        raise ValueError(f"{name} is missing (got None)")
    # np.timedelta64 subclasses np.signedinteger, so it passes numbers.Real;
    # float() would read a duration as its tick count. Refuse it as validate.py does.
    # A timedelta exists only if NumPy is already imported, so NumPy is not imported here.
    numpy = sys.modules.get("numpy")
    if isinstance(value, bool) or not isinstance(value, numbers.Real) \
            or (numpy is not None and isinstance(value, numpy.timedelta64)):
        raise ValueError(f"{name} must be a number, got {value!r}")
    number = float(value)
    if not math.isfinite(number):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return number


def require_finite(name: str, value: object) -> float:
    """Any finite number."""
    return _number(name, value)


def require_positive(name: str, value: object) -> float:
    """A finite number above zero."""
    number = _number(name, value)
    if not number > 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return number


def require_non_negative(name: str, value: object) -> float:
    """A finite number of zero or more."""
    number = _number(name, value)
    if not number >= 0.0:
        raise ValueError(f"{name} must be non-negative, got {value!r}")
    return number


def require_in_range(
    name: str,
    value: object,
    low: float,
    high: float,
    *,
    high_inclusive: bool = True,
) -> float:
    """A finite number in [low, high], or [low, high) when ``high_inclusive`` is False."""
    number = _number(name, value)
    above_high = number > high if high_inclusive else number >= high
    if number < low or above_high:
        bracket = "]" if high_inclusive else ")"
        raise ValueError(
            f"{name} must be in [{low:g}, {high:g}{bracket}, got {value!r}"
        )
    return number


def decimal_fraction(value: float) -> Fraction:
    """Use the round-trip decimal input, e.g. 0.1 as 1/10, without a tolerance."""
    return Fraction(str(value))


def at_limit(value: Fraction, limit: float = 1.0, *other_limits: float) -> float:
    """Keep an unequal result distinguishable if it would display as the limit.

    Use the nearest float on the correct side only when the ordinary float
    conversion would erase the difference. Exact equality stays equality.
    """
    result = float(value)
    if result in (limit, *other_limits):
        threshold = decimal_fraction(result)
        if value != threshold:
            return math.nextafter(result, math.inf if value > threshold else -math.inf)
    return result


def damage_sum(fractions: list[float]) -> float:
    """Accumulate Miner fractions independent of bin order.

    Retain an excess smaller than half a float step above unity. Do not
    downgrade a failure at unity based on already divided fractions.
    """
    total = math.fsum(fractions)
    if total == 1.0 and sum(map(decimal_fraction, fractions)) > 1:
        return math.nextafter(1.0, math.inf)
    return total


def limit_text(limit: float) -> str:
    """The shortest text of ``limit`` that reads back as the same float.

    ``f"{limit:g}"`` when it round-trips (1.0 gives "1"), else ``repr`` (0.9999999
    stays "0.9999999", where ``:g`` would print "1").
    """
    text = f"{limit:g}"
    return text if float(text) == limit else repr(limit)


def compared_texts(value: float, limit: float, sig: int = 4) -> tuple[str, str]:
    """Texts of ``value`` and ``limit`` for a note that compares them.

    The value is rounded to ``sig`` significant digits unless the rounding would
    move it onto, or across, the limit as printed: then it is printed in full
    (``repr``), so the printed pair keeps the order of the two floats and a note
    never reads "UC 1 > 1" for a UC of 1.00004 (#7511 after-merge read).
    Domain: finite floats; the caller checks them.
    """
    lim = limit_text(limit)
    text = f"{value:.{sig}g}"
    shown = float(text)
    if (shown > limit) != (value > limit) or (shown < limit) != (value < limit):
        text = repr(value)
    return text, lim
