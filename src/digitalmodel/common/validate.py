"""Check scalar domains after conversion to float. Convert units once and keep SI internally."""

import re
from decimal import Decimal
from fractions import Fraction
from math import copysign, isfinite, isnan
from numbers import Rational, Real

import numpy as np


def _describe(value: object) -> str:
    try:
        return repr(value)
    except ValueError:
        # Python limits decimal formatting of large integers, even in containers.
        if isinstance(value, int):
            return hex(value)
        return f"<{type(value).__name__}>"


def _real_scalar(name: str, value: object) -> object:
    """Return the Python or NumPy real scalar in ``value``, unwrapping a 0-d array."""
    scalar = value
    if isinstance(value, np.ndarray) and value.ndim == 0 and value.dtype.kind in "iuf":
        scalar = value[()]
    if isinstance(scalar, np.generic):
        numeric = scalar.dtype.kind in "iuf"
    else:
        numeric = isinstance(scalar, (Real, Decimal)) and not isinstance(scalar, bool)
    if not numeric:
        raise TypeError(f"{name} must be a real scalar, got {_describe(value)}")
    return scalar


def real(name: str, value: object) -> float:
    """Convert a Python or NumPy real scalar, including a zero-dimensional numeric array."""
    scalar = _real_scalar(name, value)
    try:
        return float(scalar)
    except (OverflowError, ValueError) as exc:
        raise ValueError(f"{name} must fit in a float, got {_describe(value)}") from exc


# A Decimal is expanded only down to the 10**-20000 place: 10**|exponent| has no
# size bound (Decimal("1e-999999999999999999") would need a 3.3e18-bit integer).
# The limit is below the least subnormal of every NumPy float, IEEE quad
# 2**-16494 ≈ 6.5e-4966 (16494 decimal places), so it refuses no float value.
_DECIMAL_PLACES_LIMIT = 20_000


def _decimal_fraction(name: str, value: object, scalar: Decimal) -> Fraction:
    """Return the exact value of a finite Decimal with at most 20000 decimal places."""
    if not scalar.is_finite():
        raise ValueError(f"{name} must be finite, got {_describe(value)}")
    if scalar.is_zero():
        return Fraction(0)
    sign, digits, exponent = scalar.as_tuple()
    # Trailing zeros of the coefficient are not decimal places of the value:
    # Decimal("1." + "0" * 20001) is exactly 1. The scan is linear in the digits.
    trailing = len(digits) - len(bytes(digits).rstrip(b"\0"))
    places = -(exponent + trailing)
    if places > _DECIMAL_PLACES_LIMIT:
        raise ValueError(
            f"{name} must have at most {_DECIMAL_PLACES_LIMIT} decimal places, "
            f"got a Decimal with {places}")
    # adjusted() is the power of ten of the leading digit; above +20000 the value
    # is at least 10**20001, larger than every NumPy float (quad max ≈ 1.2e4932).
    if scalar.adjusted() > _DECIMAL_PLACES_LIMIT:
        raise ValueError(f"{name} must fit in a float, got {_describe(value)}")
    # Convert the coefficient without its trailing zeros: the conversion is
    # quadratic in the digit count, and what is left has at most
    # 20000 + 1 + 20000 = 40001 digits (leading power <= 20000, places <= 20000).
    stripped = Decimal((sign, digits[:len(digits) - trailing], exponent + trailing))
    return Fraction(stripped)


def exact(name: str, value: object) -> Fraction:
    """Return the exact rational value of a finite real scalar, before any rounding.

    ``real`` rounds to binary64: 2**53 + 3 becomes 2**53 + 4 and
    Decimal("1.0000000000000001") becomes 1.0. Compare limits and subtract
    nearly equal operands on this value, then round the result once.

    Accepted domain: int, float, Fraction, Decimal, NumPy integer and float
    scalars and 0-d arrays of integer or floating dtype. Refused: NaN
    and infinities (ValueError); a nonzero Decimal with more than 20000
    decimal places once trailing zeros are dropped, or with a leading digit
    above the 10**20000 place (ValueError: its exact value would need an
    unbounded integer, and no float needs it); booleans, NumPy booleans,
    None, strings, complex, datetime and timedelta values and arrays that
    are not 0-d (TypeError). Outside the domain, another ``numbers.Real``
    type is taken at its float value, which is not exact.
    """
    scalar = _real_scalar(name, value)
    if isinstance(scalar, np.integer):
        return Fraction(int(scalar))
    if isinstance(scalar, np.floating):
        if not np.isfinite(scalar):
            raise ValueError(f"{name} must be finite, got {_describe(value)}")
        return Fraction(*scalar.as_integer_ratio())
    if isinstance(scalar, Decimal):
        return _decimal_fraction(name, value, scalar)
    if isinstance(scalar, Rational):
        # Fraction can retain NumPy integers. Widen both parts before
        # subtraction so cross products cannot wrap at the dtype limit.
        return Fraction(int(scalar.numerator), int(scalar.denominator))
    try:
        return Fraction(scalar)
    except (OverflowError, ValueError) as exc:  # NaN or an infinity
        raise ValueError(f"{name} must be finite, got {_describe(value)}") from exc
    except TypeError:
        # A Real that is not int, float, Decimal or Rational: use its float value.
        number = finite(name, scalar)
        return Fraction(number)


def finite(name: str, value: object) -> float:
    """Return a finite real scalar."""
    number = real(name, value)
    if not isfinite(number):
        raise ValueError(f"{name} must be finite, got {_describe(value)}")
    return number


def positive(name: str, value: object) -> float:
    """Return a finite real scalar greater than zero."""
    number = finite(name, value)
    if number <= 0:
        raise ValueError(f"{name} must be finite and positive, got {_describe(value)}")
    return number


def non_negative(name: str, value: object) -> float:
    """Return a finite real scalar greater than or equal to zero."""
    number = finite(name, value)
    if number < 0:
        raise ValueError(f"{name} must be finite and nonnegative, got {_describe(value)}")
    return number


def in_range(
    name: str, value: object, low: object, high: object, *,
    low_inclusive: bool = True, high_inclusive: bool = True,
) -> float:
    """Return a finite scalar within the specified finite interval."""
    number = finite(name, value)
    lower = finite(f"{name} low", low)
    upper = finite(f"{name} high", high)
    for flag, inclusive in (("low_inclusive", low_inclusive), ("high_inclusive", high_inclusive)):
        if not isinstance(inclusive, (bool, np.bool_)):
            raise TypeError(f"{name} {flag} must be boolean, got {_describe(inclusive)}")
    above_low = number >= lower if low_inclusive else number > lower
    below_high = number <= upper if high_inclusive else number < upper
    if not (above_low and below_high):
        left = "[" if low_inclusive else "("
        right = "]" if high_inclusive else ")"
        raise ValueError(f"{name} must be in {left}{lower}, {upper}{right}, got {_describe(value)}")
    return number


# Pint's string_preprocessor rewrites "sq X", "square X", "cubic X", "X squared"
# and "X cubed" with no word boundary on the keyword's outer side, so "ksq m"
# becomes km**2 and "m squared2" m**22. A keyword that touches a word
# character (Unicode \w, so the micro prefixes "µ" and "μ" count) on that side
# is rejected (pint 0.25.3 util._subs_re_list). The inner side keeps Pint's
# ASCII identifier, which is what its substitution matches. Pint applies the
# postfix "squared" and "cubed" rules first, so a name ending in a keyword
# followed by a whole-word postfix ("rmsq squared" is rmsq**2) is not glued.
# A postfix keyword continued by "." and a word character is glued too: Pint
# reads "m squared.5" as m**2.5 and "m squared.e5" as m**200000.
# After a prefix keyword, the same continuation follows the operand ("sq m.5").
# An adjacent exponent binds to the keyword's power: "sq m^-1" is m**(2**-1).
_KEYWORD_CONTINUATION = r"(?:\.\w|\.?(?:\*\*|\^|[⁰¹²³⁴⁵⁶⁷⁸⁹⁻]))"
_GLUED_AREA_VOLUME_KEYWORD = re.compile(
    rf"\w(?:sq|square|cubic)\s+(?!(?:squared|cubed)(?!\w|{_KEYWORD_CONTINUATION}))[_A-Za-z]"
    rf"|(?:sq|square|cubic)\s+[_A-Za-z][_A-Za-z0-9]*{_KEYWORD_CONTINUATION}"
    # Anchored at the start of the name's [_A-Za-z0-9] run so each name is
    # scanned once; an unanchored start rescans every suffix (quadratic).
    r"|(?<![_A-Za-z0-9])[0-9]*[_A-Za-z][_A-Za-z0-9]*\s+(?:squared|cubed)"
    rf"(?:\w|{_KEYWORD_CONTINUATION})"
)
_UNIT_OPERATORS = frozenset({"*", "/", "**", "^", "(", ")", "-", "+"})
_UNIT_LAYOUT_TOKENS = frozenset({"NEWLINE", "NL", "INDENT", "DEDENT", "ENDMARKER"})
# Bound the input to Pint's quadratic string preprocessor.
_MAX_UNIT_LENGTH = 1000


def _whole_unit_expression(unit: str) -> bool:
    """True when every token of ``unit`` is a name, number or unit operator.

    Pint tokenizes a unit string with Python's tokenizer and discards a comment
    and some stray tokens, so a partial parse is not reported. A string with a
    comment, string literal, separator or other token fails here instead.

    Two raw-string checks run before Pint's ``string_preprocessor``. A comma
    fails, because the preprocessor deletes commas and so joins the
    neighbouring tokens into another unit ("m,s" is millisecond and "N,m" is
    number_meter). An area or volume keyword ("sq", "square", "cubic",
    "squared", "cubed") glued to a word character on its outer side fails,
    because Pint's substitution would merge it into another unit ("ksq m" is
    km**2). The string is then passed through the preprocessor, which maps
    "°", "·", superscripts and "^" as Pint does before parsing. Python 3.11 tokenizes "°", "·" and "⁻" as ERRORTOKEN and
    3.12 accepts them inside names, so tokenizing the raw string would give a
    version-dependent result. Every name must also be a Python identifier:
    3.12 would otherwise read "m×s" as one name.
    """
    import io
    import tokenize

    from pint.util import string_preprocessor

    # Pint's registry preprocessors run first and register "%" and "‰" as
    # spaced names (pint 0.25.3 facets/plain/registry.py:261-264).
    unit = unit.replace("\N{PER MILLE SIGN}", " permille ").replace("%", " percent ")
    if "," in unit:
        return False
    # Pint's first keyword-stage substitution turns "°" into "degree"
    # (pint 0.25.3 util.py:900), so the guard reads the string as Pint's
    # keyword rules will see it: "msq °" is msq degree, millidegree**2.
    if _GLUED_AREA_VOLUME_KEYWORD.search(unit.replace("\N{DEGREE SIGN}", "degree")):
        return False
    try:
        tokens = list(tokenize.generate_tokens(io.StringIO(string_preprocessor(unit)).readline))
    except (tokenize.TokenError, SyntaxError):
        return False
    for token in tokens:
        kind = tokenize.tok_name[token.type]
        if kind == "NAME" and token.string.isidentifier():
            continue
        if kind == "NUMBER" or kind in _UNIT_LAYOUT_TOKENS:
            continue
        if kind == "OP" and token.string in _UNIT_OPERATORS:
            continue
        return False
    return True


def quantity(name: str, value: object, unit: str) -> float:
    """Return a finite magnitude in the named unit from the shared Pint registry.

    A bare scalar already has the declared unit. A shared-registry quantity is
    converted to that unit. Keep angular and cyclic frequency conversions explicit:
    Pint treats radians as dimensionless, so a dimensionality check alone loses 2*pi.
    """
    if not isinstance(unit, str):
        raise TypeError(f"{name} unit must be a string, got {_describe(unit)}")
    if len(unit) > _MAX_UNIT_LENGTH:
        raise ValueError(f"{name} unit string is longer than {_MAX_UNIT_LENGTH} characters")

    import pint

    from digitalmodel.units import Q_, ureg

    if not unit.strip():
        raise ValueError(f"{name} requires an explicit unit, got {unit!r}")
    if not _whole_unit_expression(unit):
        # Pint's parser drops comments and some trailing tokens: "m# / s" is metre.
        raise ValueError(f"{name} requires a whole unit expression, got {unit!r}")
    try:
        target = ureg.Unit(unit)
    except Exception as exc:
        # Pint's unit parser also uses Python tokenizer and arithmetic errors.
        raise ValueError(f"{name} requires a registered unit, got {unit!r}") from exc
    if not isinstance(value, pint.Quantity):
        return finite(name, value)
    if not isinstance(value, Q_):
        raise ValueError(f"{name} requires a shared-registry quantity, got {_describe(value)}")

    # Check the magnitude's type, and its finiteness on the exact value, then
    # scale the original value and check the result: a float conversion first
    # loses Decimal("1e-324") km and overflows Decimal("1e309") cm (1e307 m).
    scalar = _real_scalar(name, value.magnitude)
    if isinstance(scalar, Decimal):
        exact_finite = scalar.is_finite()
    elif isinstance(scalar, (float, np.floating)):
        exact_finite = bool(np.isfinite(scalar))
    else:
        exact_finite = True  # int, Fraction and NumPy integers
    if not exact_finite:
        raise ValueError(f"{name} must be finite, got {_describe(value.magnitude)}")
    # NumPy scalars and 0-d arrays convert in their own dtype under NumPy 2
    # (NEP 50): float16(100) km overflows in m. Convert those in float64, but
    # keep a wider extended-precision float; keep exact Python types (int,
    # Fraction, Decimal) on the exact path.
    wide = False
    if isinstance(scalar, np.generic):
        wide = scalar.dtype.kind == "f" and scalar.dtype.itemsize > 8
        source = scalar if wide else float(scalar)
    else:
        source = scalar
    try:
        if ureg.get_base_units(value.units)[1] != ureg.get_base_units(target)[1]:
            raise ValueError("different base units")
        if wide and value._is_multiplicative and Q_(1, target)._is_multiplicative:
            # Scale a wide float exactly and round once: a 64-bit-significand
            # product rounded again to binary64 can move by 1 ulp or overflow.
            factor = Q_(1, value.units).to(target).magnitude
            converted = Fraction(*scalar.as_integer_ratio()) * Fraction(factor)
            if not converted:  # a Fraction has no negative zero
                converted = copysign(0.0, float(scalar) * factor)
        else:
            try:
                converted = Q_(source, value.units).to(target).magnitude
            except TypeError:
                # Exact magnitude types that do not mix with offset units.
                converted = Q_(float(source), value.units).to(target).magnitude
        number = float(converted)
    except ArithmeticError as exc:
        # The input is finite, so an overflow is in the magnitude, not the unit.
        raise ValueError(f"{name} must fit in a float, got {_describe(value)}") from exc
    except (pint.PintError, ValueError) as exc:
        raise ValueError(f"{name} requires units convertible to {unit!r}, got {_describe(value)}") from exc
    if not isfinite(number):
        if isnan(number) or not scalar:
            # A finite input overflows only to an infinity, and never from zero:
            # a domain error, such as the logarithm of a nonpositive power.
            raise ValueError(f"{name} must be finite, got {_describe(converted)}")
        raise ValueError(f"{name} must fit in a float, got {_describe(value)}")
    return number


def non_negative_values(name: str, values: object) -> np.ndarray:
    """Return a float array whose entries are all finite and at least zero.

    Accepts what ``finite_values`` accepts and refuses an entry below zero.
    """
    numbers = finite_values(name, values)
    bad = numbers < 0.0
    if bad.any():
        raise ValueError(
            f"{name} must be finite and non-negative, got {numbers[bad].flat[0]!r}"
        )
    return numbers


def _hidden_sequence_cell(item: object) -> bool:
    """Return True for a list cell whose float cast would hide what it is."""
    if isinstance(item, (bool, np.bool_, np.timedelta64, np.datetime64)):
        return True
    if isinstance(item, np.ndarray):
        # A 0-d array survives as one object cell; a masked one hides a value.
        return item.dtype.kind in "bmM" or bool(np.ma.getmask(item).any())
    return False


# np.str_ and np.bytes_ subclass str and bytes.
_HIDDEN_OBJECT_CELLS = (
    np.ndarray, np.void, bool, np.bool_, np.timedelta64, np.datetime64,
    str, bytes, bytearray, memoryview,
)


def _check_array_inputs(values: object) -> None:
    """NumPy can discard units and masks even during dtype inference."""
    if hasattr(values, "units"):
        raise TypeError("convert quantities to the required units first")
    if np.ma.isMaskedArray(values) and np.ma.getmask(values).any():
        raise TypeError("masked entry")
    if isinstance(values, (list, tuple)):
        for item in values:
            _check_array_inputs(item)


def finite_values(name: str, values: object) -> np.ndarray:
    """Return a float array whose entries are all finite; negatives are allowed.

    Complex input is refused before the float cast, which would otherwise
    drop the imaginary part, and with it any NaN or infinity held there.
    An object array hides a complex element from the dtype check, so its
    elements are checked one by one. A cell that is itself an array would
    hide its own contents the same way, so such a cell is refused. A
    structured (record) array also hides a complex field from the dtype
    check, so structured arrays and record cells are refused too.

    Booleans are refused, as the scalar checks refuse them: a boolean
    dtype, or a ``bool``/``np.bool_`` element of an object array or of a
    sequence (``[1.0, False]`` would otherwise cast to a float array). A
    ``numpy.ma`` array with any masked entry is refused, because the cast
    drops the mask and reads the hidden value; one with no masked entry
    is accepted and returned as a plain array. In a list or tuple, a 0-d
    array cell is refused only when it is boolean, a time value or masked;
    a numeric one, such as ``[np.array(1.0), np.array(2.0)]``, is accepted.

    Only integer, unsigned integer, float and object dtypes are accepted.
    A ``timedelta64`` or ``datetime64`` array would cast to tick counts,
    and NaT to about -9.2e18, a large finite number, so time dtypes are
    refused, as are bytes and text dtypes. An object array is checked for
    ``np.timedelta64`` and ``np.datetime64`` cells as well, because
    ``np.timedelta64`` subclasses ``np.signedinteger`` and so passes
    ``numbers.Real``. A text or bytes cell (``str``, ``bytes``,
    ``bytearray``, ``memoryview`` and their NumPy forms) of an object array
    or Series is refused too, as a text dtype is: the float cast would
    parse ``"1"`` as 1.0 (#8419).
    """
    try:
        numbers = real_values(name, values)
    except ValueError as exc:
        raise ValueError(f"{name} must be finite numbers") from exc
    bad = ~np.isfinite(numbers)
    if bad.any():
        raise ValueError(f"{name} must be finite, got {numbers[bad].flat[0]!r}")
    return numbers


def real_values(name: str, values: object) -> np.ndarray:
    """As finite_values, but preserve NaN and infinity for elementwise comparisons."""
    try:
        _check_array_inputs(values)
        if np.iscomplexobj(values):
            raise TypeError("complex input")
        array = np.asarray(values)
        if array.dtype.fields is not None:
            raise TypeError("structured (record) array")
        if array.dtype.kind == "b":
            raise TypeError("boolean array")
        # np.timedelta64 subclasses np.signedinteger, so it passes numbers.Real.
        # float() parses a text or bytes cell that spells a number (#8419).
        if array.dtype == object and any(
            isinstance(item, _HIDDEN_OBJECT_CELLS) or hasattr(item, "units") or np.iscomplexobj(item)
            for item in array.flat
        ):
            raise TypeError("array, record, boolean, time, text, bytes or complex element")
        # A list or tuple that mixes booleans or time values with numbers casts
        # to a numeric dtype, so read its elements as objects to find them.
        # Anything with its own dtype (an ndarray, a Series) already shows a
        # boolean or time dtype above or below, and needs no object copy. A
        # complex cell already makes the list's own dtype complex, so a numeric
        # 0-d array cell is accepted here; it hides nothing (#6694 read).
        if array.dtype != object and not hasattr(values, "dtype") and any(
            _hidden_sequence_cell(item) for item in np.asarray(values, dtype=object).flat
        ):
            raise TypeError("boolean, time or masked element")
        # Only integer, unsigned, float and object dtypes hold real numbers. A
        # time dtype casts to tick counts (NaT to about -9.2e18, a finite
        # number), and a bytes or text dtype is not a number at all.
        if array.dtype.kind not in "iufO":
            raise TypeError(f"{array.dtype} array")
        return np.asarray(array, dtype=float)
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(f"{name} must be real numbers without units or missing entries") from exc
