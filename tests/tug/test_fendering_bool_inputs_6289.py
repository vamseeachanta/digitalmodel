"""Issue #6289: tug.fendering.berthing_energy must refuse boolean inputs.

A bool is an int subclass, so ``True`` was read as 1 (1 t ship, 1 m/s).
Booleans are refused by type and by dtype, so ``numpy.bool_`` and boolean
arrays such as ``np.array(True)`` are refused too (after-merge read of #6510).
"""

import math

import numpy as np
import pytest

from digitalmodel.tug.fendering import berthing_energy

BASE = {
    "displacement_t": 5000.0,
    "approach_speed_m_s": 0.2,
    "fender_rated_energy_kj": 100.0,
    "mass_coefficient": 1.5,
    "eccentricity_coefficient": 0.7,
    "softness_coefficient": 1.0,
}


@pytest.mark.parametrize("name", list(BASE))
@pytest.mark.parametrize(
    "flag",
    [True, False, np.True_, np.False_, np.array(True), np.array([True]),
     np.array(False), np.array([False])],
    ids=["True", "False", "np.True_", "np.False_", "arr0d-True", "arr1d-True",
         "arr0d-False", "arr1d-False"],
)
def test_boolean_input_is_refused(name, flag):
    kwargs = dict(BASE, **{name: flag})
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        berthing_energy(**kwargs)


def test_issue_example_true_displacement_refused():
    with pytest.raises(ValueError, match="displacement_t must be a number, not a boolean"):
        berthing_energy(True, 0.2, 100)


@pytest.mark.parametrize("name", list(BASE))
def test_nan_still_refused(name):
    with pytest.raises(ValueError):
        berthing_energy(**dict(BASE, **{name: float("nan")}))


def test_numpy_integer_inputs_still_accepted():
    res = berthing_energy(np.int32(5000), np.float64(0.2), np.int64(100))
    ref = berthing_energy(5000.0, 0.2, 100.0)
    assert math.isclose(res.berthing_energy_kj, ref.berthing_energy_kj)
    assert math.isclose(res.berthing_energy_kj, 0.5 * 5000 * 0.2**2 * 1.5 * 0.7)


def test_none_and_string_refused_with_value_error():
    with pytest.raises(ValueError):
        berthing_energy(None, 0.2, 100)
    with pytest.raises(ValueError):
        berthing_energy("5000", 0.2, 100)


def test_review_repro_bool_array_displacement_refused():
    """The after-merge repro: np.array(True) gave E=0.021 kJ and adequate=True."""
    with pytest.raises(ValueError, match="not a boolean"):
        berthing_energy(np.array(True), 0.2, 100.0)


@pytest.mark.parametrize("name", list(BASE))
def test_one_element_float_array_refused(name):
    """float() would silently take the single element; refuse any array with ndim > 0."""
    with pytest.raises(ValueError, match=f"{name} must be a number, got an array of shape"):
        berthing_energy(**dict(BASE, **{name: np.array([BASE[name]])}))


@pytest.mark.parametrize("name", list(BASE))
def test_zero_d_float_array_is_a_scalar(name):
    """A 0-d numeric array is a scalar; the result is 105 kJ, util 1.05, as for floats."""
    res = berthing_energy(**dict(BASE, **{name: np.array(BASE[name])}))
    # 0.5 * 5000 t * 1000 kg/t * 0.2**2 * 1.5 * 0.7 * 1.0 = 105000 J = 105 kJ
    assert math.isclose(res.berthing_energy_kj, 105.0)
    assert math.isclose(res.utilisation, 1.05)
    assert res.adequate is False


@pytest.mark.parametrize("name", list(BASE))
def test_bytearray_refused(name):
    with pytest.raises(ValueError, match=f"{name} must be a number"):
        berthing_energy(**dict(BASE, **{name: bytearray(b"5000")}))


@pytest.mark.parametrize("name", list(BASE))
@pytest.mark.parametrize("value", [np.float64("nan"), np.array(float("nan"))],
                         ids=["np.nan", "arr0d-nan"])
def test_numpy_nan_refused(name, value):
    with pytest.raises(ValueError, match=f"{name} must be finite"):
        berthing_energy(**dict(BASE, **{name: value}))


@pytest.mark.parametrize("name", list(BASE))
def test_fully_missing_column_refused(name):
    """A column that is all missing arrives as NaN (float) or pd.NA (nullable)."""
    pd = pytest.importorskip("pandas")
    for col in (pd.Series([np.nan, np.nan]), pd.Series([pd.NA, pd.NA], dtype="Float64")):
        with pytest.raises(ValueError, match=name):
            berthing_energy(**dict(BASE, **{name: col.iloc[0]}))
        with pytest.raises(ValueError, match=name):
            berthing_energy(**dict(BASE, **{name: col.to_numpy()[:1]}))


def test_one_row_bool_column_slice_refused():
    """A one-row .to_numpy() slice of a bool column is a bool array, not 1."""
    pd = pytest.importorskip("pandas")
    flag = pd.DataFrame({"f": [True]})["f"].to_numpy()
    with pytest.raises(ValueError, match="not a boolean"):
        berthing_energy(flag, 0.2, 100.0)


# --- Second read of #6673: object-dtype values that hold True -----------------

@pytest.mark.parametrize("name", list(BASE))
@pytest.mark.parametrize("kind", ["object-0d", "nullable-slice", "mixed-row-slice"])
def test_object_dtype_boolean_refused(name, kind):
    """np.array(True, dtype=object) gave E=0.021 kJ and adequate=True."""
    pd = pytest.importorskip("pandas")
    flag = {
        "object-0d": np.array(True, dtype=object),
        "nullable-slice": pd.Series([True, pd.NA], dtype="boolean").to_numpy()[:1],
        "mixed-row-slice": pd.DataFrame({"f": [True], "g": ["a"]}).to_numpy()[0, :1],
    }[kind]
    assert flag.dtype == object
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        berthing_energy(**dict(BASE, **{name: flag}))


@pytest.mark.parametrize("name", list(BASE))
def test_zero_d_object_number_accepted(name):
    """A 0-d object array holding a number is a scalar: 105 kJ, util 1.05."""
    res = berthing_energy(**dict(BASE, **{name: np.array(BASE[name], dtype=object)}))
    assert math.isclose(res.berthing_energy_kj, 105.0)
    assert math.isclose(res.utilisation, 1.05)


@pytest.mark.parametrize("name", list(BASE))
def test_zero_d_object_nan_refused(name):
    with pytest.raises(ValueError, match=f"{name} must be finite"):
        berthing_energy(**dict(BASE, **{name: np.array(float("nan"), dtype=object)}))


# --- Second read r2 of #6673: after merging #6868 ----------------------------

def _o0(inner):
    out = np.empty((), dtype=object)
    out[()] = inner
    return out


@pytest.mark.parametrize("name", list(BASE))
def test_doubly_nested_object_true_refused(name):
    """o0(o0(True)) gave E=0.021 kJ and adequate=True (r2 NOTE 1)."""
    with pytest.raises(ValueError, match=f"{name} must be a number, got a nested array"):
        berthing_energy(**dict(BASE, **{name: _o0(_o0(True))}))


@pytest.mark.parametrize("name", list(BASE))
@pytest.mark.parametrize("kind", ["series-bool", "series-float", "memoryview"])
def test_one_element_array_likes_refused(name, kind):
    """Series([True]) read as 1 and Series([5000.0]) as 5000 on main's #6868 code."""
    pd = pytest.importorskip("pandas")
    value = {
        "series-bool": pd.Series([True]),
        "series-float": pd.Series([BASE[name]]),
        "memoryview": memoryview(np.array([BASE[name]])),
    }[kind]
    msg = "not a boolean" if kind == "series-bool" else "got an array of shape"
    with pytest.raises(ValueError, match=f"{name} must be a number, {msg}"):
        berthing_energy(**dict(BASE, **{name: value}))


@pytest.mark.parametrize("name", list(BASE))
@pytest.mark.parametrize("value", [np.int32, np.int64, np.float32])
def test_numpy_number_types_give_105_kj(name, value):
    """0.5 * 5000 t * 1000 * 0.2**2 * 1.5 * 0.7 = 105 kJ for NumPy scalars too."""
    base = BASE[name]
    if value in (np.int32, np.int64) and base != int(base):
        pytest.skip("not an integer input")
    res = berthing_energy(**dict(BASE, **{name: value(base)}))
    assert math.isclose(res.berthing_energy_kj, 105.0, rel_tol=1e-6)
