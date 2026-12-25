"""Follow-up to #6701: pin the towing number guard against wrapped inputs.

Main's ``towing._validation.number`` delegates to ``common.validate.real``
(#6924). No towing test called it with a wrapped NumPy bool, a NumPy
complex, a masked or shaped array, a huge int or text in a buffer, so these
tests pin that each is refused, and that real scalars, 0-d numeric arrays
and NumPy integer types still convert. The ``tug._inputs._number`` half of
the earlier version of this file is covered by
``tests/tug/test_inputs_numpy_bool_6289.py`` (#6868) and was dropped.

Accepted domain: a Python or NumPy real scalar, Decimal, Fraction, or a 0-d
numeric (non-object) array. NaN converts; ``efficiency``/``positive`` refuse
it downstream.
"""

import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.marine_operations.towing import _validation, check_bollard_pull

number = _validation.number


def _object_0d(inner):
    """A 0-d object array that holds ``inner`` unchanged (np.array would unwrap it)."""
    out = np.empty((), dtype=object)
    out[()] = inner
    return out


REFUSED = [
    pytest.param(np.asarray(True), id="0d-bool"),
    pytest.param(np.asarray(False), id="0d-false"),
    pytest.param(np.array([True]), id="1elem-bool"),
    pytest.param(np.array(True, dtype=object), id="0d-object-bool"),
    pytest.param(np.array(np.True_, dtype=object), id="0d-object-npbool"),
    pytest.param(np.array([0.8]), id="1elem-float"),
    pytest.param(np.array([[0.8]]), id="2d-float"),
    pytest.param(np.array([0.8, 0.9]), id="2elem-float"),
    pytest.param(np.array([]), id="empty"),
    pytest.param(np.ma.masked, id="ma.masked"),
    pytest.param(np.ma.masked_array(0.8, mask=True), id="masked-0d"),
    pytest.param(None, id="None"),
    pytest.param(np.array(None, dtype=object), id="0d-object-none"),
    pytest.param(np.array("0.8"), id="0d-str"),
    pytest.param(bytearray(b"0.8"), id="bytearray"),
    pytest.param(memoryview(b"0.8"), id="memoryview"),
    pytest.param(np.timedelta64(5), id="timedelta-no-unit"),
    pytest.param(_object_0d(np.array([0.8])), id="0d-object-holds-array"),
    pytest.param(_object_0d(np.ma.masked), id="0d-object-holds-masked"),
    pytest.param(np.array(0.8, dtype=object), id="0d-object-float"),
    pytest.param(np.complex128(0.8 + 3j), id="np.complex128"),
    pytest.param(np.complex64(0.8), id="np.complex64-real"),
    pytest.param(np.asarray(0.8 + 3j), id="0d-complex"),
    pytest.param(0.8 + 0j, id="py-complex"),
]


@pytest.mark.parametrize("value", REFUSED)
def test_towing_number_refuses(value):
    with pytest.raises(ValueError, match="x must be a real scalar, got"):
        number("x", value)


def test_towing_number_huge_int_is_value_error():
    # 10**400 > float max (about 1.798e308), so it cannot be a float.
    with pytest.raises(ValueError, match="x must fit in a float"):
        number("x", 10**400)


@pytest.mark.parametrize(
    "value, expected",
    [
        (np.asarray(0.8), 0.8),
        (np.asarray(3), 3.0),
        (np.int32(3), 3.0),
        (np.asarray(np.int32(3)), 3.0),
        (np.asarray(np.float32(2.5)), 2.5),
        (np.ma.masked_array(0.8, mask=False), 0.8),
        (np.int64(7), 7.0),
        (np.uint8(7), 7.0),
        (np.int8(-1), -1.0),
        (Decimal("0.8"), 0.8),
        (Fraction(4, 5), 0.8),
        (0.8, 0.8),
        (5, 5.0),
    ],
)
def test_towing_number_accepts_real_scalars(value, expected):
    out = number("x", value)
    assert type(out) is float
    assert out == expected


def test_towing_number_nan_converts():
    # The guard only converts; efficiency() and positive() refuse NaN.
    assert math.isnan(number("x", np.asarray(np.nan)))
    assert math.isnan(number("x", float("nan")))
    with pytest.raises(ValueError, match=r"efficiency must be in \(0, 1\]"):
        _validation.efficiency(float("nan"))


@pytest.mark.parametrize(
    "efficiency",
    [
        pytest.param(np.asarray(True), id="0d-bool"),
        pytest.param(np.complex128(0.8 + 3j), id="np.complex128"),
        pytest.param(np.array([0.8]), id="1elem-float"),
    ],
)
def test_check_bollard_pull_refuses_wrapped_efficiency(efficiency):
    # At base 9f2bb2a, np.asarray(True) was read as 1.0: 1e6 * 1 = 1e6 N
    # effective >= 9e5 N required, so adequate=True on a flag.
    with pytest.raises(ValueError, match="efficiency must be a real scalar"):
        check_bollard_pull(
            continuous_bp_n=1e6, efficiency=efficiency, required_pull_n=9e5
        )


def test_check_bollard_pull_real_and_0d_efficiency_agree():
    # 1e6 * 0.8 = 8.0e5 N effective; 9e5 / 0.8 = 1.125e6 N required;
    # 8.0e5 - 9e5 = -1.0e5 N margin, so not adequate.
    a = check_bollard_pull(continuous_bp_n=1e6, efficiency=0.8, required_pull_n=9e5)
    b = check_bollard_pull(
        continuous_bp_n=1e6, efficiency=np.asarray(0.8), required_pull_n=9e5
    )
    assert a == b
    assert a.effective_pull_n == pytest.approx(8.0e5)
    assert a.required_bp_n == pytest.approx(1.125e6)
    assert a.margin_n == pytest.approx(-1.0e5)
    assert a.adequate is False
