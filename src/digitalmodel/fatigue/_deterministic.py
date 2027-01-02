"""CPU-independent power for the fatigue engine.

``np.power`` dispatches to processor-specific vector kernels, and the scalar
libm ``pow`` behind ``math.pow`` and ``float ** float`` selects a per-CPU
implementation. Their last bits can differ between machines, so committed
outputs that embed unrounded fatigue results did not reproduce between CI
runners. This module evaluates powers with integer arithmetic only: exact
rational arithmetic for integer exponents and the ``decimal`` module (libmpdec)
otherwise.

Rounding. Integer exponents are exact and rounded once to the nearest float.
Other results are computed in decimal at 40 significant digits, then at 80, 160
and 320 digits while the decimal value lies so close to a binary64 rounding
boundary (a midpoint between adjacent floats) that the float it rounds to is
not settled by the decimal precision; each attempt allows the decimal result
an error of 10**5 units in its last digit. The settled result is the correctly
rounded float. A value still unsettled at 320 digits lies within about 10**-314
of its magnitude from the midpoint between two adjacent finite floats; it is
taken to be that midpoint exactly, and the midpoint is rounded half to even,
the IEEE rule. Exact midpoints occur: ``deterministic_power(208065.0 ** 2,
1.5)`` is 208065**3, and scaling the base by 2**-400 (normal result) or using
``deterministic_power(1549.0 ** 2 * 2.0 ** -430, 2.5)`` (subnormal result)
gives others. The decimal approximation itself is not used for that rounding,
because it can lie on either side of the midpoint.

The decimal arithmetic runs in a private local context: the caller's decimal
context, including a trapped ``FloatOperation``, has no effect on the result.
"""

from __future__ import annotations

import math
from decimal import (Context, Decimal, Inexact, InvalidOperation, MAX_EMAX, MIN_EMIN,
                     localcontext)
from fractions import Fraction

from digitalmodel.common.validate import real

# Decimal precisions tried in turn; see the module docstring.
_PRECISIONS = (40, 80, 160, 320)
# Error allowed on each decimal result, as a power of ten in units of its last digit.
_GUARD_DIGITS = 5
# Integer exponents up to this magnitude are evaluated exactly.
_MAX_EXACT_EXPONENT = 64


def _context(precision: int) -> Context:
    # A fresh context traps InvalidOperation only; FloatOperation is not trapped.
    return Context(prec=precision, Emax=MAX_EMAX, Emin=MIN_EMIN, traps=[InvalidOperation])


def _rounded_once(evaluate) -> float:
    """Nearest float to the value that ``evaluate(context)`` approximates."""
    for precision in _PRECISIONS:
        with localcontext(_context(precision)) as context:
            value = evaluate(context)
            if not context.flags[Inexact] or not value.is_finite() or value.is_zero():
                return float(value)
            guard = Decimal(1).scaleb(value.adjusted() - precision + 1 + _GUARD_DIGITS)
            wide = _context(precision + 2)
            low = float(wide.subtract(value, guard))
            high = float(wide.add(value, guard))
            if low == high:
                return float(value)
    if math.isfinite(low) and math.isfinite(high) and math.nextafter(low, math.inf) == high:
        # Unsettled at the highest precision: the value is the midpoint of
        # low and high. Fraction to float rounds that midpoint half to even.
        return float((Fraction(low) + Fraction(high)) / 2)
    return float(value)


def deterministic_power(base: float, exponent: float) -> float:
    """``base ** exponent`` for finite ``base >= 0`` and finite ``exponent``.

    The result is independent of CPU and libm and is correctly rounded (see the
    module docstring for an exact midpoint). Like IEEE ``pow``, overflow gives
    ``inf``, underflow gives ``0.0`` or a subnormal, and zero raised to a
    negative exponent gives ``inf``.
    """
    base = real("base", base)
    exponent = real("exponent", exponent)
    if not (math.isfinite(base) and math.isfinite(exponent)) or base < 0:
        raise ValueError("deterministic_power requires finite base >= 0 and finite exponent")
    if exponent.is_integer() and abs(exponent) <= _MAX_EXACT_EXPONENT:
        try:
            return float(Fraction(base) ** int(exponent))
        except ZeroDivisionError:
            return math.inf
        except OverflowError:
            return math.inf
    if base == 0.0:
        return 0.0 if exponent > 0 else math.inf
    return _rounded_once(lambda context: context.power(Decimal.from_float(base),
                                                       Decimal.from_float(exponent)))


def deterministic_log10(value: float) -> float:
    """Correctly rounded base-10 logarithm of a finite positive float, independent of libm."""
    value = real("value", value)
    if not math.isfinite(value) or value <= 0:
        raise ValueError("deterministic_log10 requires a finite positive value")
    return _rounded_once(lambda context: context.log10(Decimal.from_float(value)))
