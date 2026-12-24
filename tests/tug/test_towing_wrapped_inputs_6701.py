"""Follow-up to #6701: the towing and tug number guards.

A NumPy boolean wrapped in an array (``np.asarray(True)``,
``np.array([True])``, an object 0-d array) was read as 1.0, so a tow check
passed on a flag. A NumPy complex lost its imaginary part. A huge Python int
raised OverflowError, not ValueError. All are refused now; a 0-d numeric
array is unwrapped and accepted like its scalar.
"""

import math

import numpy as np
import pytest

from digitalmodel.marine_operations.towing import _validation, check_bollard_pull
from digitalmodel.tug import _inputs
from digitalmodel.tug.towline import towline_load

def _object_0d(inner):
    """A 0-d object array that holds ``inner`` unchanged (np.array would unwrap it)."""
    out = np.empty((), dtype=object)
    out[()] = inner
    return out


GUARDS = [
    pytest.param(_validation.number, id="towing.number"),
    pytest.param(_inputs._number, id="tug._number"),
]

WRAPPED_BOOLS = [
    pytest.param(np.asarray(True), id="0d-bool"),
    pytest.param(np.asarray(False), id="0d-false"),
    pytest.param(np.array([True]), id="1elem-bool"),
    pytest.param(np.array(True, dtype=object), id="0d-object-bool"),
    pytest.param(np.array(np.True_, dtype=object), id="0d-object-npbool"),
]


@pytest.mark.parametrize("guard", GUARDS)
@pytest.mark.parametrize("flag", WRAPPED_BOOLS)
def test_wrapped_numpy_bool_refused(guard, flag):
    with pytest.raises(ValueError, match="must be a number"):
        guard("efficiency", flag)


def test_check_bollard_pull_refuses_wrapped_bool_efficiency():
    # On main this gave effective 1e6 N, required 9e5 N, adequate=True.
    with pytest.raises(ValueError, match="efficiency must be a number, not a boolean"):
        check_bollard_pull(
            continuous_bp_n=1e6, efficiency=np.asarray(True), required_pull_n=9e5
        )


def test_check_bollard_pull_real_efficiency_unchanged():
    # 1e6 * 0.8 = 8.0e5 N effective; 9e5 / 0.8 = 1.125e6 N required.
    result = check_bollard_pull(
        continuous_bp_n=1e6, efficiency=0.8, required_pull_n=9e5
    )
    assert result.effective_pull_n == pytest.approx(8.0e5)
    assert result.required_bp_n == pytest.approx(1.125e6)
    assert result.margin_n == pytest.approx(-1.0e5)
    assert result.adequate is False


@pytest.mark.parametrize("guard", GUARDS)
@pytest.mark.parametrize(
    "value",
    [
        pytest.param(np.array([0.8]), id="1elem-float"),
        pytest.param(np.array([[0.8]]), id="2d-float"),
        pytest.param(np.array([0.8, 0.9]), id="2elem-float"),
        pytest.param(np.array([]), id="empty"),
        pytest.param(np.ma.masked, id="ma.masked"),
        pytest.param(np.ma.masked_array(0.8, mask=True), id="masked-0d"),
        pytest.param(np.ma.masked_array(0.8, mask=False), id="unmasked-0d-ma"),
        pytest.param(np.array(None, dtype=object), id="0d-object-none"),
        pytest.param(np.array("0.8"), id="0d-str"),
        pytest.param(_object_0d(np.array([0.8])), id="0d-object-holds-array"),
        pytest.param(_object_0d(np.ma.masked), id="0d-object-holds-masked"),
    ],
)
def test_arrays_and_masked_refused(guard, value):
    with pytest.raises(ValueError, match="must be a number"):
        guard("x", value)


@pytest.mark.parametrize("guard", GUARDS)
@pytest.mark.parametrize(
    "value",
    [
        pytest.param(np.complex128(0.8 + 3j), id="np.complex128"),
        pytest.param(np.complex64(0.8), id="np.complex64-real"),
        pytest.param(np.asarray(0.8 + 3j), id="0d-complex"),
        pytest.param(0.8 + 0j, id="py-complex"),
    ],
)
def test_complex_refused(guard, value):
    with pytest.raises(ValueError, match="must be a real number, not complex"):
        guard("efficiency", value)


def test_check_bollard_pull_refuses_numpy_complex_efficiency():
    with pytest.raises(ValueError, match="not complex"):
        check_bollard_pull(
            continuous_bp_n=1e6,
            efficiency=np.complex128(0.8 + 3j),
            required_pull_n=9e5,
        )


@pytest.mark.parametrize("guard", GUARDS)
def test_huge_int_raises_value_error(guard):
    with pytest.raises(ValueError, match="must be a number"):
        guard("x", 10**400)


@pytest.mark.parametrize("guard", GUARDS)
@pytest.mark.parametrize(
    "value, expected",
    [
        (np.asarray(0.8), 0.8),
        (np.asarray(3), 3.0),
        (np.asarray(np.int32(3)), 3.0),
        (np.asarray(np.float32(2.5)), 2.5),
        (np.array(0.8, dtype=object), 0.8),
        (np.int64(7), 7.0),
        (np.uint8(7), 7.0),
        (0.8, 0.8),
        (5, 5.0),
    ],
)
def test_real_scalars_and_0d_arrays_accepted(guard, value, expected):
    out = guard("x", value)
    assert type(out) is float
    assert out == expected


@pytest.mark.parametrize("guard", GUARDS)
def test_nan_still_converts(guard):
    # The guards only convert; domain checks refuse NaN downstream.
    assert math.isnan(guard("x", np.asarray(np.nan)))
    assert math.isnan(guard("x", float("nan")))


def test_0d_efficiency_gives_scalar_result():
    a = check_bollard_pull(continuous_bp_n=1e6, efficiency=np.asarray(0.8), required_pull_n=9e5)
    b = check_bollard_pull(continuous_bp_n=1e6, efficiency=0.8, required_pull_n=9e5)
    assert a == b


def test_towline_load_refuses_wrapped_bool():
    with pytest.raises(ValueError, match="not a boolean"):
        towline_load(bollard_pull_t=np.asarray(True), dynamic_factor=1.5)
