"""Scalar, interval and explicit-unit contracts at numeric API boundaries."""

import math
from decimal import Decimal, Inexact, localcontext
from fractions import Fraction

import numpy as np
import pandas as pd
import pint
import pytest
from hypothesis import example, given, strategies as st

from digitalmodel.common.validate import (
    exact, finite, finite_values, in_range, non_negative, non_negative_values, positive, quantity,
    real,
)
from digitalmodel.units import Q_

finite_floats = st.floats(allow_nan=False, allow_infinity=False)


@given(st.one_of(finite_floats, st.integers(-(2**63), 2**63 - 1)))
@example(1e308)
@example(5e-324)
@example(2**53 + 1)
@example(-0.0)
def test_numeric_predicates(value):
    for scalar in (value, np.asarray(value)[()], np.asarray(value)):
        for validate, allowed in ((real, True), (finite, True),
                                  (positive, value > 0), (non_negative, value >= 0)):
            if allowed:
                result = validate("load", scalar)
                assert type(result) is float
                assert result == float(value)
            else:
                with pytest.raises(ValueError, match="load"):
                    validate("load", scalar)


@given(st.one_of(st.booleans(), st.text(), st.binary(), st.none(), st.complex_numbers()))
def test_non_real_types_are_never_coerced(value):
    for scalar in (value, np.asarray(value)):
        with pytest.raises(TypeError, match="load"):
            real("load", scalar)


@pytest.mark.parametrize("value", [
    np.bool_(True), np.timedelta64(1, "s"), np.array(2, dtype=object),
    np.array([]), np.array([1]), np.array([[1, 2]]), np.ma.masked,
])
def test_only_real_scalar_dtypes_and_shapes(value):
    with pytest.raises(TypeError, match="load"):
        real("load", value)


@given(st.sampled_from([float("nan"), math.inf, -math.inf]))
def test_real_preserves_nonfinite_and_all_constraints_reject_it(value):
    for scalar in (value, np.float32(value), np.array(value)):
        result = real("load", scalar)
        assert math.isnan(result) if math.isnan(value) else result == value
        for validate in (finite, positive, non_negative,
                         lambda n, v: in_range(n, v, 0, 1),
                         lambda n, v: quantity(n, v, "N")):
            with pytest.raises(ValueError, match="load") as error:
                validate("load", scalar)
            assert str(value) in str(error.value)


@given(value=finite_floats, low=finite_floats, high=finite_floats,
       left=st.booleans(), right=st.booleans())
@example(value=0, low=0, high=0, left=True, right=True)
@example(value=1, low=0, high=1, left=True, right=False)
def test_interval_membership(value, low, high, left, right):
    inside = (low <= value if left else low < value) and (value <= high if right else value < high)
    if inside:
        assert in_range("offset", value, low, high, low_inclusive=left, high_inclusive=right) == value
    else:
        with pytest.raises(ValueError, match="offset"):
            in_range("offset", value, low, high, low_inclusive=left, high_inclusive=right)


@pytest.mark.parametrize(("low", "high", "error"), [
    (float("nan"), 2, ValueError), (0, math.inf, ValueError), ("0", 1, TypeError),
])
def test_bounds_also_name_the_argument(low, high, error):
    with pytest.raises(error, match="offset"):
        in_range("offset", 1, low, high)


def test_unrepresentable_integer():
    for value in (10**400, 10**5000):
        with pytest.raises(ValueError, match="load"):
            real("load", value)


@pytest.mark.parametrize("scalar", [
    Decimal("1.5"), Fraction(3, 2), np.float16(1.5), np.longdouble(1.5),
    np.uint64(2**64 - 1), np.array(7, dtype=np.int16),
])
def test_real_numeric_types_preserve_float_conversion(scalar):
    assert real("load", scalar) == float(scalar)


def test_quantity_converts_with_shared_registry():
    assert quantity("line_mass", Q_(np.array(1.5), "tonne/m"), "kg/m") == 1500
    assert quantity("density", Q_(1, "pcf"), "lb/ft**3") == 1
    assert quantity("length", np.float32(2), "m") == 2
    assert quantity("frequency", Q_(1, "kHz"), "Hz") == 1000


@pytest.mark.parametrize(("value", "unit", "error"), [
    (Q_(1, "s"), "m", ValueError), (Q_(1, "Hz"), "rad/s", ValueError),
    (Q_(1, "rpm"), "kHz", ValueError), (Q_(np.array(True), "kg/m"), "tonne/m", TypeError),
    (Q_(np.array([2]), "m"), "cm", TypeError), (Q_(1e308, "km"), "m", ValueError),
    (pint.UnitRegistry().Quantity(1, "m"), "m", ValueError),
    (1, "", ValueError), (1, "not_a_registered_unit", ValueError),
    (1, "kg/(", ValueError), (2, None, TypeError),
    (Q_(1, "m"), "km**500", ValueError),
])
def test_quantity_errors_identify_the_boundary(value, unit, error):
    with pytest.raises(error, match="boundary"):
        quantity("boundary", value, unit)


def test_quantity_accepts_a_1000_character_unit():
    assert quantity("length", 2, "m".ljust(1000)) == 2.0


def test_quantity_rejects_a_1001_character_unit_before_parsing(monkeypatch):
    monkeypatch.setattr("digitalmodel.common.validate._whole_unit_expression", pytest.fail)
    with pytest.raises(ValueError) as error:
        quantity("span", 2, "m".ljust(1001))
    assert str(error.value) == "span unit string is longer than 1000 characters"


def test_interval_flags_are_boolean():
    with pytest.raises(TypeError, match="offset.*low_inclusive"):
        in_range("offset", 0, 0, 1, low_inclusive="false")


def test_error_formatting_handles_large_integer_arguments():
    huge = 10**5000
    with pytest.raises(TypeError, match="load"):
        quantity("load", 1, huge)
    with pytest.raises(TypeError, match="load"):
        in_range("load", 1, 0, 1, low_inclusive=huge)
    with pytest.raises(ValueError, match="load"):
        positive("load", Fraction(-1, huge))


def test_quantity_scales_before_float_conversion():
    # 1e-324 km = 1e-321 m, a subnormal double; converting to float first
    # gives 0.0 km and then 0.0 m.
    from decimal import Decimal

    from digitalmodel.units import Q_

    value = Q_(Decimal("1e-324"), "km")
    assert quantity("length", value, "m") == float(Decimal("1e-321"))
    assert quantity("length", value, "m") > 0.0


# Finiteness is checked on the exact magnitude and representability on the
# scaled result: Decimal("1e309") cm does not fit a double, but 1e307 m does.
@pytest.mark.parametrize("value", [Q_(Decimal("1e309"), "cm"), Q_(Fraction(10**309), "cm")],
                         ids=["decimal", "fraction"])
def test_exact_magnitude_beyond_float_range_scales_into_it(value):
    assert quantity("length", value, "m") == 1e307


@pytest.mark.parametrize("value", [
    Q_(Decimal("Infinity"), "m"), Q_(Decimal("-Infinity"), "km"), Q_(Decimal("NaN"), "m"),
    Q_(Decimal("1e400"), "cm"), Q_(10**400, "m"), Q_(1e308, "km"), Q_(math.inf, "m"),
], ids=["decimal-inf", "decimal-minus-inf", "decimal-nan", "decimal-result-overflow",
        "int-overflow", "float-result-overflow", "float-inf"])
def test_nonfinite_input_or_unrepresentable_result_is_rejected(value):
    with pytest.raises(ValueError, match="length"):
        quantity("length", value, "m")


@pytest.mark.skipif(
    np.finfo(np.longdouble).smallest_subnormal >= np.finfo(np.float64).smallest_subnormal,
    reason="long double is binary64 on this platform")
def test_extended_precision_magnitude_scales_before_float_conversion():
    # 1e-324 is below the binary64 range but within an extended long double.
    assert quantity("length", Q_(np.longdouble("1e-324"), "km"), "m") == float(Decimal("1e-321"))


def _round_to_64_bit_significand(exact: Fraction) -> Fraction:
    """Round a positive value to 64 significant bits, ties to even."""
    exponent = exact.numerator.bit_length() - exact.denominator.bit_length()
    if Fraction(2) ** exponent > exact:
        exponent -= 1
    scale = Fraction(2) ** (63 - exponent)
    whole, remainder = divmod(exact.numerator * scale.numerator, exact.denominator * scale.denominator)
    twice = 2 * remainder
    if twice > exact.denominator * scale.denominator or (
            twice == exact.denominator * scale.denominator and whole % 2):
        whole += 1
    return whole / scale


class _ExtendedFloat(np.longdouble):
    """An x86-64 Linux long double (64-bit significand) emulated on a binary64 host.

    The dtype reports a 16-byte float, so quantity() takes its wide-float
    branch (dtype.itemsize > 8). as_integer_ratio() returns the exact
    64-bit-significand value, multiplication rounds the exact product to 64
    significant bits, and float() rounds that again to binary64, as hardware
    extended precision does.
    """

    dtype = type("ExtendedDtype", (), {"kind": "f", "itemsize": 16})()

    def __new__(cls, exact):
        try:
            binary64 = float(exact)
        except OverflowError:  # an extended value above the binary64 range
            binary64 = math.inf if exact > 0 else -math.inf
        self = super().__new__(cls, binary64)
        self._exact = Fraction(exact)
        return self

    def as_integer_ratio(self):
        return self._exact.as_integer_ratio()

    def __mul__(self, other):
        return _ExtendedFloat(_round_to_64_bit_significand(self._exact * Fraction(other)))

    __rmul__ = __mul__


# A wide float is scaled exactly and rounded to binary64 once (#4517 review
# P2). Rounding the product to 64 bits and then to 53 moves 61.6690027826993 ft
# by 1 ulp and overflows a long double near the float maximum in nautical
# miles. A binary64-representable magnitude gives the float64 result bit for bit.
@pytest.mark.parametrize(("magnitude", "unit", "expected"), [
    (Fraction(61.6690027826993), "ft", "0x1.2cbf5521f3491p+4"),
    (_round_to_64_bit_significand(Fraction(Decimal("9.70676638694554971876e304"))), "nmi",
     "0x1.fffffffffffffp+1023"),
    (_round_to_64_bit_significand(Fraction(Decimal("1e-324"))), "km", "0x0.00000000000cap-1022"),
], ids=["ft-one-ulp", "nmi-near-float-max", "km-below-binary64-range"])
def test_extended_precision_magnitude_is_rounded_once(magnitude, unit, expected):
    assert quantity("length", Q_(_ExtendedFloat(magnitude), unit), "m").hex() == expected


# The exact scaling of a wide float keeps the sign of zero: a Fraction has no
# negative zero (#4517 delta review P2).
@pytest.mark.parametrize(("magnitude", "unit", "expected"), [
    (-0.0, "m", "-0x0.0p+0"), (-0.0, "km", "-0x0.0p+0"), (0.0, "km", "0x0.0p+0"),
], ids=["negative-m", "negative-km", "positive-km"])
def test_extended_precision_zero_keeps_its_sign(magnitude, unit, expected):
    assert quantity("length", Q_(_ExtendedFloat(magnitude), unit), "m").hex() == expected


# A logarithm of a nonpositive power is not a float-range error: the message
# names the non-finite result (#4517 delta review P3).
@pytest.mark.filterwarnings("ignore:.*encountered in log:RuntimeWarning")
@pytest.mark.parametrize(("magnitude", "result"), [(-1.0, "nan"), (0.0, "-inf")], ids=["negative", "zero"])
def test_logarithm_domain_error_names_the_result(magnitude, result):
    with pytest.raises(ValueError, match=f"^power must be finite, got {result}$"):
        quantity("power", Q_(magnitude, "W"), "dBm")


# Arithmetic overflow of a finite input is a magnitude error that names the
# input, not a unit error or a message about the converted value (#4517
# review P3).
@pytest.mark.parametrize(("value", "unit"), [
    (Q_(10**309, "cm"), "m"), (Q_(Decimal("1e999999"), "km"), "m"), (Q_(Decimal("1e309"), "degC"), "K"),
], ids=["int-cm", "decimal-km", "decimal-degC"])
def test_overflow_reports_the_input_magnitude(value, unit):
    with pytest.raises(ValueError, match="^length must fit in a float, got ") as error:
        quantity("length", value, unit)
    assert str(error.value).endswith(repr(value))


# Accepted finite float inputs keep their result bit for bit (values from a
# separate Pint registry).
@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(0.1, "ft"), "m", "0x1.f36262cba732dp-6"),
    (Q_(1.5, "tonne/m"), "kg/m", "0x1.7700000000000p+10"),
    (Q_(20.0, "degC"), "K", "0x1.2526666666666p+8"),
    (Q_(5e-324, "km"), "m", "0x0.00000000003e8p-1022"),
    (Q_(1e305, "km"), "m", "0x1.1ccf385ebc8a0p+1023"),
    (Q_(2.5, "mile/h"), "m/s", "0x1.1e1b089a02752p+0"),
    (Q_(np.float32(0.1), "km"), "m", "0x1.9000006400000p+6"),
])
def test_finite_float_conversions_are_bit_for_bit_unchanged(value, unit, expected):
    assert quantity("length", value, unit).hex() == expected


@pytest.mark.parametrize(("value", "unit", "expected"), [
    # float16 holds 100 exactly, but 100000 overflows its range (max 65504).
    (Q_(np.float16(100), "km"), "m", 100000.0),
    # 20 + 273.15 in float16 rounds to 293.25.
    (Q_(np.float16(20), "degC"), "K", 293.15),
    # 0.3048 in float16 rounds to 0.3046875.
    (Q_(np.float16(1), "ft"), "m", 0.3048),
    # 1e39 overflows float32 (max about 3.4e38).
    (Q_(np.float32(1e36), "km"), "m", float(np.float32(1e36)) * 1000),
    (Q_(np.array(np.float16(100)), "km"), "m", 100000.0),
    (Q_(20, "degC"), "K", 293.15),
])
def test_numpy_magnitudes_convert_in_float64(value, unit, expected):
    assert quantity("length", value, unit) == pytest.approx(expected, rel=1e-12)


# Pint's unit parser drops a comment and some trailing tokens, so "m# / s"
# parses as metre alone. The whole declared unit must parse (#4394 P2).
# Pint deletes commas before parsing, so a comma joins its neighbours into
# another unit: "m,s" is millisecond, "N,m" number_meter, "m**2,3" m**23 (#4461).
@pytest.mark.parametrize("unit", ["m# / s", "m # / s", "m / s # x", "m\\ s", "m 's'", "m×s", "m ÷ s",
                                  "m / s,", "m,s", "N,m", "m**2,3", "k,m", "m,in"])
def test_unit_must_parse_whole(unit):
    with pytest.raises(ValueError, match="boundary"):
        quantity("boundary", 1, unit)


@pytest.mark.parametrize(("value", "unit", "expected"), [
    (1, "m / s", 1.0), (Q_(1, "km/h"), "m / s", 1 / 3.6), (Q_(2, "kN*m"), "N * m", 2000.0),
    (Q_(1, "1/cm**2"), "m**-2", 1e4), (Q_(1, "m^2"), "(m*m)", 1.0), (Q_(1, "Hz"), "1/s", 1.0),
])
def test_whole_unit_expressions_still_convert(value, unit, expected):
    assert quantity("boundary", value, unit) == pytest.approx(expected, rel=1e-12)


# Non-ASCII forms Pint's preprocessor maps (#4394 P3). Python 3.11 tokenizes
# "°", "·" and "⁻" as ERRORTOKEN and 3.12 does not; the check tokenizes after
# Pint's own string_preprocessor, so the result is the same on both.
@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(300, "K"), "°C", 26.85), (Q_(2, "kN*m"), "N·m", 2000.0),
    (Q_(1, "1/cm"), "m⁻¹", 100.0), (Q_(1, "cm**2"), "m²", 1e-4),
])
def test_pint_preprocessed_forms_are_accepted_on_every_version(value, unit, expected):
    assert quantity("boundary", value, unit) == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(1, "m/s"), "km/h", 3.6), (Q_(1, "N*m"), "kN*m", 1e-3),
    (Q_(1, "1/m**2"), "1/cm**2", 1e-4), (Q_(1, "cm**2"), "m^2", 1e-4),
    (Q_(1, "kHz"), "Hz", 1000.0), (Q_(0.5, "dimensionless"), "percent", 50.0),
    (Q_(300, "K"), "degC", 26.85),
])
def test_common_units_are_accepted_as_targets(value, unit, expected):
    assert quantity("boundary", value, unit) == pytest.approx(expected, rel=1e-12)
    assert quantity("boundary", 2, unit) == 2.0  # a bare scalar already has the target unit


# The shared registry's default preprocessor rewrites "%" as " percent ", so
# ureg.Unit("%") is percent; the whole-expression check must not reject it.
@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(0.5, "dimensionless"), "%", 50.0), (Q_(80, "percent"), "%", 80.0),
    (Q_(2, "kN/percent"), "N/%", 2000.0),
])
def test_percent_sign_is_a_whole_unit(value, unit, expected):
    assert quantity("boundary", value, unit) == pytest.approx(expected, rel=1e-12)
    assert quantity("boundary", 2, unit) == 2.0


# Pint's registry preprocessors map "%" to percent and "‰" to permille before
# parsing, so these registered symbols are whole unit expressions (#4521 review P2).
@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(0.5, "dimensionless"), "%", 50.0), (Q_(0.5, "dimensionless"), "‰", 500.0),
    (Q_(1, "kN/percent"), "kN/%", 1.0), (Q_(1, "percent**2"), "sq %", 1.0),
])
def test_percent_and_permille_symbols_are_accepted(value, unit, expected):
    assert quantity("boundary", value, unit) == pytest.approx(expected, rel=1e-12)


# Pint's "sq", "square" and "cubic" rules have no leading word boundary and its
# "squared" and "cubed" rules no trailing one, so a keyword that touches a
# letter or digit on its outer side changes the unit: "ksq m" is km**2,
# "msquare m" mm**2, "m squared2" m**22 (#4461 review P3).
@pytest.mark.parametrize("unit", ["ksq m", "msquare m", "kcubic m", "m squared2", "m cubed3",
                                  "2sq m", "m  squared2"])
def test_area_volume_keyword_must_stand_alone(unit):
    with pytest.raises(ValueError, match="boundary"):
        quantity("boundary", 1, unit)


@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(1, "cm**2"), "sq m", 1e-4), (Q_(1, "cm**2"), "square m", 1e-4),
    (Q_(1, "cm**3"), "cubic m", 1e-6), (Q_(1, "cm**2"), "m squared", 1e-4),
    (Q_(1, "cm**3"), "m cubed", 1e-6), (Q_(1, "cm**2"), "m  squared", 1e-4),
    (Q_(1, "cm**2"), "sq  m", 1e-4), (Q_(1, "cm**2"), "(sq m)", 1e-4),
    (Q_(1, "cm**3/s"), "m cubed / s", 1e-6),
])
def test_standalone_area_volume_keywords_still_convert(value, unit, expected):
    assert quantity("boundary", value, unit) == pytest.approx(expected, rel=1e-12)


# The outer side is any word character, not only ASCII: Pint's micro prefix
# accepts "µ" (U+00B5) and "μ" (U+03BC), so "µsq m" read as square micrometres
# and "m squaredµ" as m**2 * micron (#4474 review).
@pytest.mark.parametrize("unit", ["µsq m", "μsq m", "µsquare m", "μcubic m",
                                  "m squaredµ", "m²sq m"],
                         ids=["micro-sign-sq", "mu-sq", "micro-sign-square", "mu-cubic",
                              "squared-micro", "superscript-sq"])
def test_area_volume_keyword_glued_to_unicode_word_character(unit):
    with pytest.raises(ValueError, match="boundary"):
        quantity("boundary", 1, unit)


@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(1, "mm**2"), "µm squared", 1e6), (Q_(1, "mm**3"), "μm cubed", 1e9),
    (Q_(1, "kN*m**2"), "N·sq m", 1000.0),
], ids=["micro-sign-squared", "mu-cubed", "middle-dot-sq"])
def test_unicode_neighbours_outside_the_keyword_still_convert(value, unit, expected):
    assert quantity("boundary", value, unit) == pytest.approx(expected, rel=1e-12)


# A registered unit whose name ends in "sq", "square" or "cubic" may take a
# postfix "squared" or "cubed": Pint applies those rules first, so
# "rmsq squared" is rmsq**2. The leading-keyword guard must not read the "sq"
# at the end of that name as a glued prefix (#4482 Codex review 7437167590).
# No built-in Pint unit name ends in these keywords, so one is defined here,
# once, in the shared registry.
@pytest.fixture
def unit_ending_in_keyword():
    from digitalmodel.units import ureg

    for definition in ("rmsq = meter", "rmsquare = meter", "rmcubic = meter"):
        name = definition.split(" = ")[0]
        if name not in ureg:
            ureg.define(definition)


@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(1, "m**2"), "rmsq squared", 1.0), (Q_(1, "m**3"), "rmsq cubed", 1.0),
    (Q_(1, "m**2"), "rmsquare squared", 1.0), (Q_(1, "m**3"), "rmcubic cubed", 1.0),
    (Q_(1, "m**2/s"), "rmsq squared / s", 1.0),
])
def test_postfix_keyword_after_a_unit_ending_in_a_keyword(unit_ending_in_keyword, value, unit, expected):
    assert quantity("area", value, unit) == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("unit", ["ksq m", "rmsq squaredx", "rmsq m"])
def test_glued_keyword_still_rejected_next_to_a_postfix_case(unit_ending_in_keyword, unit):
    with pytest.raises(ValueError, match="boundary"):
        quantity("boundary", 1, unit)


# Pint rewrites "°" to "degree" before its keyword rules, so a glued keyword
# can sit next to "°" in the raw string: "° squared2" is degree**22, "msq °"
# millidegree**2 and "°sq s" degree**2 (#4505 review P3).
@pytest.mark.parametrize("unit", ["° squared2", "msq °", "°sq s"],
                         ids=["degree-squared2", "msq-degree", "degree-glued-sq"])
def test_glued_keyword_next_to_a_degree_sign_is_rejected(unit):
    with pytest.raises(ValueError, match="boundary"):
        quantity("boundary", 1, unit)


@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(300, "K"), "°C", 26.85), (Q_(300, "K"), "degC", 26.85),
    (Q_(1, "degree**2"), "° squared", 1.0), (Q_(1, "degree**2"), "sq °", 1.0),
    (Q_(1, "degree/s"), "°/s", 1.0),
], ids=["degree-C-sign", "degC", "degree-squared", "sq-degree", "degree-per-s"])
def test_degree_sign_units_still_convert(value, unit, expected):
    assert quantity("boundary", value, unit) == pytest.approx(expected, rel=1e-12)


# A postfix keyword continued by "." and a word character is a decimal or
# exponent continuation: Pint reads "m squared.5" as m**2.5 and
# "m squared.e5" as m**200000, and with a unit ending in "sq" the postfix
# exemption let "rmsq squared.5" through as rmsq**2.5 (#4505 Codex review
# 7438719014).
@pytest.mark.parametrize("unit", ["rmsq squared.5", "rmsq cubed.5", "m squared.5", "m cubed.5",
                                  "m squared.e5", "m cubed.0", "sq m.5", "cubic m.5",
                                  "square m.e5", "sq m.E1"])
def test_keyword_with_a_decimal_continuation_is_rejected(unit_ending_in_keyword, unit):
    with pytest.raises(ValueError, match="boundary requires a whole unit expression"):
        quantity("boundary", 1, unit)


@pytest.mark.parametrize("unit", [
    "m squared^-1", "m squared**-1", "m squared⁻¹", "m squared.⁻¹", "m squared**0.5",
    "sq m^-1", "sq m⁻¹", "sq m.^-1", "sq m²", "square m**2", "cubic m.**2",
    "m cubed²", "rmsq squared.^-1",
])
def test_keyword_with_an_exponent_continuation_is_rejected(unit_ending_in_keyword, unit):
    with pytest.raises(ValueError, match="boundary requires a whole unit expression"):
        quantity("boundary", 1, unit)


@pytest.mark.parametrize(("value", "unit", "expected"), [
    (Q_(1, "m**2/s"), "rmsq squared / s", 1.0), (Q_(1, "m**2/s"), "m squared/s", 1.0),
    (Q_(1, "m**2*s"), "m squared*s", 1.0), (Q_(1, "cm**2"), "m squared.", 1e-4),
    (Q_(1, "cm**2"), "sq m.", 1e-4), (Q_(1, "1/m**2"), "(sq m)^-1", 1.0),
    (Q_(1, "m**4"), "(m squared)**2", 1.0), (Q_(1, "cm**2"), "m**2", 1e-4),
])
def test_keyword_next_to_an_operator_or_trailing_dot_still_converts(unit_ending_in_keyword, value, unit, expected):
    assert quantity("boundary", value, unit) == pytest.approx(expected, rel=1e-12)


# The postfix-keyword guard scanned every suffix of a long name, so its cost
# grew with the square of the length on an untrusted unit string. The guard
# is timed alone: Pint 0.25.3's own string_preprocessor is also quadratic.
def test_long_identifier_keyword_guard_runs_in_linear_time():
    import time

    from digitalmodel.common.validate import _GLUED_AREA_VOLUME_KEYWORD

    start = time.perf_counter()
    # 40,000 characters: the quadratic scan takes about 9 s, the linear one under 0.01 s.
    assert _GLUED_AREA_VOLUME_KEYWORD.search("a" * 40_000) is None
    assert time.perf_counter() - start < 2.0


# Issue #6674: the array validators refuse booleans and masked entries.
_ARRAY_VALIDATORS = pytest.mark.parametrize("check", [finite_values, non_negative_values])


@_ARRAY_VALIDATORS
@pytest.mark.parametrize("values", [
    [True, False],
    np.array([True, False]),
    np.array([1.0, np.bool_(True)], dtype=object),
    [1.0, False],
    pd.Series([True, False]),
], ids=["bool-list", "bool-array", "np-bool-object", "mixed-list", "bool-series"])
def test_array_validators_refuse_booleans(check, values):
    with pytest.raises(ValueError, match="x must be"):
        check("x", values)


@_ARRAY_VALIDATORS
@pytest.mark.parametrize("values", [
    np.ma.array([1.0, 2.0], mask=[False, True]),
    np.ma.masked,
    [1.0, np.ma.masked],
    [np.ma.array([0.0, 0.0]), np.ma.array([1.0, 2.0], mask=[False, True])],
    (np.ma.array([1.0, 2.0], mask=[True, False]),),
], ids=["masked-entry", "masked-constant", "masked-constant-in-list",
        "masked-row-in-list", "masked-row-in-tuple"])
@pytest.mark.filterwarnings("ignore:Warning. converting a masked element")
def test_array_validators_refuse_a_masked_entry(check, values):
    # The mask hides a valid-looking 2.0; reading it would treat missing data as real.
    with pytest.raises(ValueError, match="x must be"):
        check("x", values)


@_ARRAY_VALIDATORS
@pytest.mark.parametrize("mask", [np.ma.nomask, [False, False]], ids=["nomask", "all-false"])
def test_array_validators_accept_a_masked_array_without_masked_entries(check, mask):
    result = check("x", np.ma.array([1.0, 2.0], mask=mask))
    assert type(result) is np.ndarray
    np.testing.assert_array_equal(result, [1.0, 2.0])


@_ARRAY_VALIDATORS
def test_array_validators_accept_unmasked_rows(check):
    rows = [np.ma.array([0.0, 0.0]), np.ma.array([1.0, 2.0], mask=[False, False])]
    np.testing.assert_array_equal(check("x", rows), [[0.0, 0.0], [1.0, 2.0]])


@_ARRAY_VALIDATORS
@pytest.mark.parametrize("values", [
    [1.0, 1 + 0j],
    np.array([1.0, 1j], dtype=object),
    np.zeros(2, dtype=[("a", "f8")]),
    np.array([1.0, np.array([2.0])], dtype=object),
    [1.0, math.nan],
    ["a"],
    None,
], ids=["complex", "complex-object", "structured", "array-cell", "nan", "text", "none"])
def test_array_validators_refuse_hidden_or_malformed_values(check, values):
    with pytest.raises(ValueError, match="x must be"):
        check("x", values)


@_ARRAY_VALIDATORS
@pytest.mark.parametrize("values", [
    np.array([0, 3], dtype=np.int32),
    [np.int64(0), np.float32(2.5)],
    np.uint8(4),
], ids=["int32-array", "numpy-scalars", "uint8-scalar"])
def test_array_validators_accept_numpy_numbers(check, values):
    result = check("x", values)
    np.testing.assert_array_equal(result, np.asarray(values, dtype=float))
    assert result.dtype == np.float64


def test_non_negative_values_refuses_negatives_but_finite_values_allows_them():
    np.testing.assert_array_equal(finite_values("x", [-1.0, 0.0]), [-1.0, 0.0])
    with pytest.raises(ValueError, match="x must be finite and non-negative, got -1.0"):
        non_negative_values("x", [-1.0, 0.0])
    np.testing.assert_array_equal(non_negative_values("x", [-0.0, 2]), [0.0, 2.0])


# Issue #6674 fix round: a time, complex, bytes or text dtype is not a real number.
# timedelta64 and datetime64 cast to tick counts, and NaT to about -9.2e18.
@_ARRAY_VALIDATORS
@pytest.mark.parametrize("values", [
    np.array([1, 2], dtype="timedelta64[s]"),
    np.array(["2026-01-01", "2026-01-02"], dtype="datetime64[D]"),
    np.array([np.timedelta64("NaT", "s")]),
    np.array([1.0, np.timedelta64(5, "s")], dtype=object),
    np.array([1.0, np.datetime64("2026-01-01")], dtype=object),
    np.array([1.0 + 0j, 2.0 + 0j]),
    np.array([b"1.5"]),
    np.array(["1.5"]),
    pd.Series(pd.to_timedelta([1, 2], unit="s")),
], ids=["timedelta64", "datetime64", "nat", "timedelta64-object", "datetime64-object",
        "complex-array", "bytes-array", "str-array", "timedelta-series"])
def test_array_validators_refuse_non_real_dtypes(check, values):
    with pytest.raises(ValueError, match="x must be finite numbers"):
        check("x", values)


@_ARRAY_VALIDATORS
def test_array_validators_still_accept_a_plain_int32_array(check):
    result = check("x", np.array([0, 7], dtype=np.int32))
    np.testing.assert_array_equal(result, [0.0, 7.0])
    assert result.dtype == np.float64


# #6694 after-merge read: a list of numeric 0-d arrays holds plain numbers and
# hides nothing; #6694 refused it as an "array cell". Booleans, time values and
# masked 0-d cells in a list are still refused.
@_ARRAY_VALIDATORS
@pytest.mark.parametrize(("values", "expected"), [
    ([np.array(1.0), np.array(2.0)], [1.0, 2.0]),
    ([np.array(1), np.array(2)], [1.0, 2.0]),
    ((np.array(0.0), np.array(3.5)), [0.0, 3.5]),
    ([np.array(np.int32(4)), np.array(np.uint8(5)), np.array(np.int64(6))], [4.0, 5.0, 6.0]),
    ([np.array(1.0), 2.0, np.float32(0.5)], [1.0, 2.0, 0.5]),
    ([np.array(7.0)], [7.0]),
], ids=["float-0d", "int-0d", "tuple-0d", "numpy-int-0d", "mixed-0d", "single-0d"])
def test_array_validators_accept_a_list_of_numeric_0d_arrays(check, values, expected):
    result = check("x", values)
    assert type(result) is np.ndarray and result.dtype == np.float64
    np.testing.assert_array_equal(result, expected)


@_ARRAY_VALIDATORS
@pytest.mark.parametrize("values", [
    [1.0, np.array(True)],
    [np.array(False), 2.0],
    [1.0, np.array(np.timedelta64(5, "s"))],
    [1.0, np.ma.array(2.0, mask=True)],
    [np.array(1.0), np.array(math.nan)],
    [np.array(1.0), np.array(math.inf)],
], ids=["bool-0d-last", "bool-0d-first", "timedelta-0d", "masked-0d", "nan-0d", "inf-0d"])
@pytest.mark.filterwarnings("ignore:Warning. converting a masked element")
def test_array_validators_still_refuse_hidden_0d_cells_in_a_list(check, values):
    with pytest.raises(ValueError, match="x must be"):
        check("x", values)


def test_non_negative_values_refuses_a_negative_0d_cell_in_a_list():
    with pytest.raises(ValueError, match="x must be finite and non-negative, got -1.0"):
        non_negative_values("x", [np.array(2.0), np.array(-1.0)])
    np.testing.assert_array_equal(finite_values("x", [np.array(2.0), np.array(-1.0)]), [2.0, -1.0])


@_ARRAY_VALIDATORS
def test_array_validators_check_a_float_series_without_a_per_cell_loop(check):
    import time

    # #6694 copied every Series to objects and looped in Python: 1e6 floats
    # took about 1.6 s. The dtype already shows booleans and time values.
    series = pd.Series(np.arange(1_000_000, dtype=float))
    start = time.perf_counter()
    result = check("x", series)
    assert time.perf_counter() - start < 0.5
    assert result[-1] == 999_999.0


@_ARRAY_VALIDATORS
@pytest.mark.parametrize("values", [
    pd.Series([1.0, math.nan]),
    pd.Series([True, False]),
    pd.Series([1.0, None], dtype="Float64"),
    pd.Series([True, None], dtype="boolean"),
    pd.DataFrame({"a": [1.0, 2.0], "b": [True, False]}),
    pd.Series(pd.to_timedelta([1, 2], unit="s")),
    pd.DataFrame({"count": [math.nan, math.nan]})["count"],
], ids=["nan", "bool", "float64-na", "boolean-na", "frame-bool-col", "timedelta", "all-missing"])
def test_array_validators_still_refuse_bad_series(check, values):
    with pytest.raises(ValueError, match="x must be"):
        check("x", values)


# Issue #8419: an object array or Series cast its text and bytes cells with
# float(), so "1" passed as 1.0 while a str dtype or a list of text was refused.
@_ARRAY_VALIDATORS
@pytest.mark.parametrize("values", [
    pd.Series(["1"] * 4),
    np.array(["1", "2"], dtype=object),
    np.array([1.0, "2"], dtype=object),
    np.array([b"1.5"], dtype=object),
    np.array([1.0, bytearray(b"2")], dtype=object),
    np.array([np.str_("3"), 4.0], dtype=object),
    np.array([np.bytes_(b"5")], dtype=object),
    pd.Series([1.0, "2"]),
    pd.Series(["1", "2"], dtype="string"),
    pd.DataFrame({"a": [1.0, 2.0], "b": ["3", "4"]})["b"],
    np.array([["1", 2.0], [3.0, 4.0]], dtype=object),
    np.array([" nan "], dtype=object),
], ids=["text-series", "text-object", "mixed-object", "bytes-object", "bytearray-last",
        "np-str-first", "np-bytes", "mixed-series", "string-dtype", "frame-text-col",
        "2d-first-cell", "nan-text"])
def test_array_validators_refuse_text_and_bytes_cells(check, values):
    with pytest.raises(ValueError, match="x must be finite numbers"):
        check("x", values)


@_ARRAY_VALIDATORS
@pytest.mark.parametrize(("values", "expected"), [
    (np.array([1, 2.5, np.int32(3)], dtype=object), [1.0, 2.5, 3.0]),
    (pd.Series([Decimal("0.1"), Fraction(1, 4)]), [0.1, 0.25]),
    (np.array([np.uint8(0)], dtype=object), [0.0]),
], ids=["numeric-object", "decimal-fraction-series", "single-uint8"])
def test_array_validators_still_accept_numeric_object_cells(check, values, expected):
    result = check("x", values)
    assert type(result) is np.ndarray and result.dtype == np.float64
    np.testing.assert_array_equal(result, expected)


@pytest.mark.parametrize(("value", "expected"), (
    (2**53 + 3, Fraction(2**53 + 3)),
    (np.int64(2**53 + 3), Fraction(2**53 + 3)),
    (np.uint64(2**64 - 1), Fraction(2**64 - 1)),
    (np.array(np.int32(-7)), Fraction(-7)),
    (Decimal("1.0000000000000001"), Fraction(10**16 + 1, 10**16)),
    (0.1, Fraction(3602879701896397, 2**55)),
    (np.float32(0.5), Fraction(1, 2)),
    (np.longdouble(1) + np.longdouble(2) ** -60, Fraction(2**60 + 1, 2**60)
     if np.finfo(np.longdouble).nmant >= 60 else Fraction(1)),
))
def test_exact_keeps_value_before_float_rounding(value, expected):
    assert exact("x", value) == expected


@given(st.one_of(finite_floats, st.integers(-(2**63), 2**63 - 1)))
def test_exact_rounds_back_to_real(value):
    assert float(exact("x", value)) == real("x", value)


@pytest.mark.parametrize("bad", (float("nan"), np.float64("inf"), np.longdouble("nan"),
                                 Decimal("NaN"), Decimal("-Infinity")))
def test_exact_rejects_nonfinite(bad):
    with pytest.raises(ValueError):
        exact("x", bad)


@pytest.mark.parametrize("bad", (True, np.bool_(False), "1", None, np.array([1.0])))
def test_exact_rejects_nonscalars(bad):
    with pytest.raises(TypeError):
        exact("x", bad)


# Second reader r2, CHANGES 2 and r3, CHANGES 1: a Decimal is expanded only to
# 20000 decimal places; past that it is refused at once, not approximated.
@pytest.mark.parametrize("text", ("1e-20001", "-1e-10000000", "7" * 30_000 + "e-999999",
                                  "1e-999999999999999999", "0." + "9" * 25_000),
                         ids=["1e-20001", "-1e-10000000", "30000-sevens-e-999999",
                              "1e-999999999999999999", "25000-nines"])
def test_exact_refuses_decimals_past_20000_places(text):
    with pytest.raises(ValueError, match="at most 20000 decimal places"):
        exact("x", Decimal(text))


def test_exact_refuses_huge_positive_decimal_exponents():
    with pytest.raises(ValueError, match="must fit in a float"):
        exact("x", Decimal("1e999999999999999999"))
    assert exact("x", Decimal("-0e-999999999999999999")) == 0


@pytest.mark.parametrize(("text", "expected"), (
    ("5e-324", Fraction(5, 10**324)),
    ("3e-20000", Fraction(3, 10**20_000)),
    ("1e20000", Fraction(10**20_000)),
    # Trailing zeros are not decimal places of the value.
    ("0." + "9" * 20_000 + "0" * 5_000, Fraction(10**20_000 - 1, 10**20_000)),
    ("1." + "0" * 20_001, Fraction(1)),
    ("-100e-20002", Fraction(-1, 10**20_000)),
), ids=["5e-324", "3e-20000", "1e20000", "20000-nines-5000-zeros", "one-20001-zeros",
        "-100e-20002"])
def test_exact_is_exact_inside_the_decimal_places_limit(text, expected):
    assert exact("x", Decimal(text)) == expected


def test_exact_is_exact_for_the_least_quad_subnormal():
    # 2**-16494 has 16494 decimal places, inside the 20000-place limit.
    with localcontext() as ctx:
        ctx.prec = 20_000
        ctx.traps[Inexact] = True
        tiny = Decimal(1) / Decimal(2) ** 16494
    assert exact("x", tiny) == Fraction(1, 2**16494)


# Second reader r4, CHANGES 2: trailing zeros were dropped only when counting
# places, and Fraction() still converted the whole coefficient (quadratic: about
# 27 s for 10**6 zeros). The conversion now gets the stripped coefficient, at
# most 40001 digits. The test counts the digits handed to Fraction, not time.
@pytest.mark.parametrize(("text", "expected"), (
    ("12." + "0" * 10**6, Fraction(12)),
    ("-1." + "0" * 10**6, Fraction(-1)),
    ("1" + "0" * 20_000, Fraction(10**20_000)),
    ("0." + "0" * 19_999 + "1" + "0" * 10**6, Fraction(1, 10**20_000)),
), ids=["12-then-1e6-zeros", "minus-1-then-1e6-zeros", "1e20000-written-out",
        "1e-20000-then-1e6-zeros"])
def test_exact_converts_only_the_stripped_coefficient(monkeypatch, text, expected):
    import digitalmodel.common.validate as validate

    seen = []

    def counting_fraction(*args):
        for arg in args:
            if isinstance(arg, Decimal):
                seen.append(len(arg.as_tuple().digits))
                assert seen[-1] <= 40_001, f"Fraction got a {seen[-1]}-digit Decimal"
        return Fraction(*args)

    monkeypatch.setattr(validate, "Fraction", counting_fraction)
    assert exact("x", Decimal(text)) == expected
    assert seen and max(seen) <= 40_001


@pytest.mark.parametrize("text", ("1" + "0" * 20_001, "1" + "0" * 10**6, "12345e19999"),
                         ids=["1e20001-written-out", "1e1000000-written-out",
                              "12345e19999"])
def test_exact_refuses_decimals_above_the_10_to_20000_place(text):
    # The leading digit decides: 12345e19999 = 1.2345e20003, beyond every float.
    with pytest.raises(ValueError, match="must fit in a float"):
        exact("x", Decimal(text))
