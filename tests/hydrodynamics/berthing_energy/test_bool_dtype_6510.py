"""After-merge read of #6510: hydrodynamics.berthing_energy refuses numpy booleans.

``_finite`` refused only a Python ``bool``, so ``np.True_`` and ``np.array(True)``
were read as 1 (a 1 t ship or a 1 m/s approach).
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.berthing_energy import berthing_energy

ARGS = {"displacement_t": 5000.0, "velocity_m_s": 0.2, "ce": 0.7, "cm": 1.5,
        "cs": 1.0, "cc": 1.0}
FLAGS = [np.True_, np.False_, np.array(True), np.array([True])]


@pytest.mark.parametrize("name", list(ARGS))
@pytest.mark.parametrize("flag", FLAGS, ids=["np.True_", "np.False_", "arr0d", "arr1d"])
def test_numpy_boolean_refused(name, flag):
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        berthing_energy(**dict(ARGS, **{name: flag}))


def test_numpy_numbers_still_accepted():
    # 0.5 * 5000 t * 0.2**2 m2/s2 * 0.7 * 1.5 = 105 kNm
    res = berthing_energy(np.int64(5000), np.float64(0.2), np.float32(0.7), np.int32(1) + 0.5)
    assert math.isclose(res, 105.0, rel_tol=1e-6)


# --- Second read of #6673: object-dtype slices that hold True -----------------

def _object_bool_inputs():
    pd = pytest.importorskip("pandas")
    import io

    nullable = pd.Series([True, pd.NA], dtype="boolean").to_numpy()[:1]
    csv_col = (pd.read_csv(io.StringIO("f\nTrue\n\n"), skip_blank_lines=False)
               .convert_dtypes()["f"].to_numpy()[:1])
    mixed = pd.DataFrame({"f": [True], "g": ["a"]}).to_numpy()[0, :1]
    zero_d = np.array(True, dtype=object)
    return {"nullable-slice": nullable, "csv-slice": csv_col,
            "mixed-row-slice": mixed, "object-0d": zero_d}


@pytest.mark.parametrize("name", list(ARGS))
@pytest.mark.parametrize("kind", ["nullable-slice", "csv-slice", "mixed-row-slice", "object-0d"])
def test_object_dtype_boolean_refused(name, kind):
    """These were read as 1 (displacement 1 t gave 0.021 kNm)."""
    flag = _object_bool_inputs()[kind]
    assert flag.dtype == object
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        berthing_energy(**dict(ARGS, **{name: flag}))


@pytest.mark.parametrize("name", list(ARGS))
def test_one_element_array_refused(name):
    """float() would take the single element silently; refuse ndim > 0 as tug does."""
    with pytest.raises(ValueError, match=f"{name} must be a number, got an array of shape"):
        berthing_energy(**dict(ARGS, **{name: np.array([ARGS[name]])}))


@pytest.mark.parametrize("name", list(ARGS))
def test_zero_d_object_number_accepted(name):
    """A 0-d object array holding a float is still a scalar: 105 kNm as for floats."""
    # 0.5 * 5000 * 0.2**2 * 0.7 * 1.5 * 1.0 * 1.0 = 105 kNm
    res = berthing_energy(**dict(ARGS, **{name: np.array(ARGS[name], dtype=object)}))
    assert math.isclose(res, 105.0)


@pytest.mark.parametrize("name", list(ARGS))
def test_nan_and_missing_column_refused(name):
    pd = pytest.importorskip("pandas")
    for value in (float("nan"), np.float64("nan"), np.array(float("nan"), dtype=object),
                  pd.Series([np.nan, np.nan]).iloc[0],
                  pd.Series([pd.NA, pd.NA], dtype="boolean").to_numpy()[:1],
                  np.array(pd.NA, dtype=object)):
        with pytest.raises(ValueError, match=name):
            berthing_energy(**dict(ARGS, **{name: value}))


def test_int32_inputs_accepted():
    # 0.5 * 5000 * 0.2**2 * 0.7 * 1.5 = 105 kNm; int32 displacement, int32 cs/cc = 1
    res = berthing_energy(np.int32(5000), 0.2, 0.7, 1.5, np.int32(1), np.int32(1))
    assert math.isclose(res, 105.0)


# --- Second read r2 of #6673: a 0-d object array nested in another ------------

def _o0(inner):
    out = np.empty((), dtype=object)
    out[()] = inner
    return out


@pytest.mark.parametrize("name", list(ARGS))
def test_doubly_nested_object_true_refused(name):
    """o0(o0(True)) gave 0.021 kNm as displacement (r2 NOTE 1)."""
    with pytest.raises(ValueError, match=f"{name} must be a number, got a nested array"):
        berthing_energy(**dict(ARGS, **{name: _o0(_o0(True))}))


@pytest.mark.parametrize("name", list(ARGS))
def test_object_holding_bool_array_still_named_boolean(name):
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        berthing_energy(**dict(ARGS, **{name: _o0(np.array(True))}))
