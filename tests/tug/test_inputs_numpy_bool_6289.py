"""Issue #6289: the shared tug input check must refuse numpy booleans.

Under NumPy 2 ``type(np.True_).__name__`` is ``"bool"``, not ``"bool_"``, so a
name test let ``np.True_`` through as 1.0 in fendering, towline and bollard pull.
"""

import math

import numpy as np
import pytest

from digitalmodel.tug._inputs import _finite, _number
from digitalmodel.tug.towline import towline_load


@pytest.mark.parametrize("check", [_number, _finite])
@pytest.mark.parametrize("flag", [True, False, np.True_, np.False_, np.bool_(1)])
def test_boolean_refused(check, flag):
    with pytest.raises(ValueError, match="x must be a number, not a boolean"):
        check("x", flag)


@pytest.mark.parametrize(
    "value", [np.int32(7), np.int64(7), np.float32(7.0), 7, 7.0]
)
def test_numbers_accepted_as_plain_float(value):
    out = _finite("x", value)
    assert type(out) is float and out == 7.0


@pytest.mark.parametrize("value", [None, "7", b"7", "abc", [7], object()])
def test_non_numbers_refused(value):
    with pytest.raises(ValueError, match="x must be a number"):
        _number("x", value)


@pytest.mark.parametrize("value", [float("nan"), np.nan, math.inf, -np.inf])
def test_finite_refuses_nan_and_inf(value):
    with pytest.raises(ValueError, match="x must be finite"):
        _finite("x", value)


def test_towline_refuses_numpy_bool():
    with pytest.raises(ValueError, match="bollard_pull_t must be a number, not a boolean"):
        towline_load(np.True_)


# Follow-up to #6683 (after-merge read): a NumPy boolean wrapped in an array
# was read as 1.0, a NumPy complex as its real part, and 10**400 escaped as
# OverflowError. The tug guard now matches the towing guard of #6826.

import pandas as pd  # noqa: E402

from digitalmodel.tug.bollard_pull import WindPart, required_bollard_pull  # noqa: E402
from digitalmodel.tug.fendering import berthing_energy  # noqa: E402


def _object_0d(inner):
    """A 0-d object array that holds ``inner`` unchanged."""
    out = np.empty((), dtype=object)
    out[()] = inner
    return out


WRAPPED_BOOLS = [
    pytest.param(np.asarray(True), id="0d-bool"),
    pytest.param(np.asarray(False), id="0d-false"),
    pytest.param(np.array([True]), id="1elem-bool"),
    pytest.param(np.array(True, dtype=object), id="0d-object-bool"),
    pytest.param(np.array([True], dtype=object), id="1elem-object-bool"),
    pytest.param(_object_0d(np.True_), id="0d-object-npbool"),
    pytest.param(
        pd.DataFrame({"a": [True]}).convert_dtypes()["a"].to_numpy()[:1],
        id="pandas-nullable-bool-column",
    ),
]


@pytest.mark.parametrize("check", [_number, _finite])
@pytest.mark.parametrize("flag", WRAPPED_BOOLS)
def test_wrapped_numpy_bool_refused(check, flag):
    with pytest.raises(ValueError, match="x must be a number"):
        check("x", flag)


@pytest.mark.parametrize("check", [_number, _finite])
@pytest.mark.parametrize(
    "value",
    [
        pytest.param(np.complex128(0.8 + 3j), id="np.complex128"),
        pytest.param(np.complex64(0.8), id="np.complex64-real"),
        pytest.param(np.asarray(0.8 + 3j), id="0d-complex"),
        pytest.param(0.8 + 0j, id="py-complex"),
    ],
)
def test_complex_refused(check, value):
    with pytest.raises(ValueError, match="x must be a real number, not complex"):
        check("x", value)


@pytest.mark.parametrize("check", [_number, _finite])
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
        pytest.param(10**400, id="huge-int"),
    ],
)
def test_arrays_masked_and_huge_refused(check, value):
    with pytest.raises(ValueError, match="x must be a number"):
        check("x", value)


@pytest.mark.parametrize(
    "value, expected",
    [
        (np.asarray(0.8), 0.8),
        (np.asarray(3), 3.0),
        (np.asarray(np.int32(3)), 3.0),
        (np.asarray(np.int64(3)), 3.0),
        (np.asarray(np.uint8(3)), 3.0),
        (np.asarray(np.float32(2.5)), 2.5),
        (np.array(0.8, dtype=object), 0.8),
        (np.int64(7), 7.0),
        (np.uint8(7), 7.0),
    ],
)
def test_real_0d_arrays_and_numpy_ints_accepted(value, expected):
    out = _finite("x", value)
    assert type(out) is float and out == expected


def test_nan_inside_0d_array():
    # _number only converts; _finite refuses NaN.
    assert math.isnan(_number("x", np.asarray(np.nan)))
    with pytest.raises(ValueError, match="x must be finite"):
        _finite("x", np.asarray(np.nan))


_RBP = dict(
    wind_speed_m_s=20,
    current_speed_m_s=1,
    bow_area_m2=50,
    drag_coefficient=1,
    beam_m=20,
    hs_m=2,
    reflection_coefficient=0.5,
)


def test_required_bollard_pull_value_with_real_efficiency():
    # wind 0.5*0.001222*20^2*100/9.80665 = 2.49219 t; current
    # 0.5*1.025*1^2*50*1/9.80665 = 2.61302 t; drift 1.025*20*(0.5*2)^2/8
    # = 2.5625 t; tow 7.66771 t; /0.8 = 9.58464 t.
    r = required_bollard_pull(
        wind_parts=[WindPart(100, 1, 1)], tug_efficiency=0.8, **_RBP
    )
    assert r.tow_force_t == pytest.approx(7.667709, rel=1e-6)
    assert r.required_bp_t == pytest.approx(9.584637, rel=1e-6)
    same = required_bollard_pull(
        wind_parts=[WindPart(100, 1, 1)], tug_efficiency=np.asarray(0.8), **_RBP
    )
    assert same == r


def test_required_bollard_pull_refuses_wrapped_bool_efficiency():
    # Before #6289 this gave the tow force (efficiency read as 1.0), not
    # tow / 0.8: now 7.6677 t against 9.5846 t at 0.001222 t/m3.
    with pytest.raises(ValueError, match="tug_efficiency must be a number, not a boolean"):
        required_bollard_pull(
            wind_parts=[WindPart(100, 1, 1)], tug_efficiency=np.asarray(True), **_RBP
        )


def test_required_bollard_pull_refuses_complex_efficiency():
    # Before #6289 np.complex128(0.8+3j) was read as 0.8 (9.5846 t now).
    with pytest.raises(ValueError, match="tug_efficiency must be a real number"):
        required_bollard_pull(
            wind_parts=[WindPart(100, 1, 1)],
            tug_efficiency=np.complex128(0.8 + 3j),
            **_RBP,
        )


@pytest.mark.parametrize("position", ["first", "last"])
def test_required_bollard_pull_refuses_wrapped_bool_wind_part(position):
    parts = [WindPart(100, 1, 1), WindPart(50, 1, 1)]
    if position == "first":
        parts[0] = WindPart(np.asarray(True), 1, 1)
    else:
        parts[-1] = WindPart(50, 1, np.asarray(True))
    with pytest.raises(ValueError, match="wind part .* must be a number, not a boolean"):
        required_bollard_pull(wind_parts=parts, tug_efficiency=0.8, **_RBP)


@pytest.mark.parametrize("arg", ["bollard_pull_t", "dynamic_factor", "selected_mbl_t"])
def test_towline_refuses_wrapped_bool(arg):
    # On main towline_load(np.asarray(True)) gave a 2.5 t MBL (1 t pull, K 2.5).
    kwargs = {"bollard_pull_t": 1.0, "dynamic_factor": 1.0, "selected_mbl_t": 10.0}
    kwargs[arg] = np.asarray(True)
    with pytest.raises(ValueError, match=f"{arg} must be a number, not a boolean"):
        towline_load(**kwargs)


def test_towline_refuses_complex():
    # On main np.complex128(0.8+3j) was read as 0.8 t and gave a 2.0 t MBL.
    with pytest.raises(ValueError, match="bollard_pull_t must be a real number"):
        towline_load(np.complex128(0.8 + 3j))


def test_towline_value_unchanged_for_real_input():
    # 1 t = 9.81 kN < 200 kN, so K = 2.5 and the MBL is 2.5 t.
    assert towline_load(1.0).required_mbl_t == pytest.approx(2.5)
    assert towline_load(np.asarray(1.0)).required_mbl_t == pytest.approx(2.5)


@pytest.mark.parametrize("position", range(6))
def test_berthing_energy_refuses_wrapped_bool(position):
    # On main berthing_energy(np.asarray(True), 0.2, 100.0) gave 0.021 kJ.
    args = [1000.0, 0.2, 100.0, 1.5, 0.7, 1.0]
    args[position] = np.asarray(True)
    with pytest.raises(ValueError, match="must be a number, not a boolean"):
        berthing_energy(*args)


def test_berthing_energy_value_unchanged_for_real_input():
    # 0.5 * 1000 kg * 0.2^2 * 1.5 * 0.7 * 1.0 = 21 J = 0.021 kJ.
    r = berthing_energy(np.asarray(1.0), 0.2, 100.0)
    assert r.berthing_energy_kj == pytest.approx(0.021)
