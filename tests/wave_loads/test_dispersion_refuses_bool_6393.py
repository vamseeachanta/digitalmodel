"""#6393: dispersion solvers refuse a boolean instead of reading it as 0 or 1.

The capytaine screening solver, motion_forecast.reconstruct.wavenumber and
wave_loads.theory.apparent_period already refuse booleans on main (#6578,
#6559, #6554) and are tested there.

The #6608 read found that boolean NumPy arrays (``np.array(True)``, the
``np.array([True])`` a bool table column gives through ``.to_numpy()``, and
an object array holding a bool) were still read as 1; they are in ``FLAGS``.
The #7354 read found that a categorical bool column and a bool DataFrame
were still read as 1; they are in ``FLAGS`` and in the omega test.
"""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.hydrodynamics.capytaine.screening import finite_depth_wave_number
from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber as lwl_wavenumber
from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    wave_number as fs_wave_number,
)
from digitalmodel.solvers.openfoam.validation.wave_tank import dispersion_wavenumber
from digitalmodel.wind_energy.waves import wave_number as wind_wave_number

OMEGA_10S = 2.0 * math.pi / 10.0

CALLS = {
    "long_wave_limits omega": lambda b: lwl_wavenumber(b, 10.0),
    "long_wave_limits depth": lambda b: lwl_wavenumber(1.0, b),
    "long_wave_limits gravity": lambda b: lwl_wavenumber(1.0, 10.0, b),
    "wind_energy period": lambda b: wind_wave_number(b, 10.0),
    "wind_energy depth": lambda b: wind_wave_number(10.0, b),
    "openfoam period": lambda b: dispersion_wavenumber(b, 10.0),
    "openfoam depth": lambda b: dispersion_wavenumber(10.0, b),
    "forward_speed depth": lambda b: fs_wave_number(np.array([OMEGA_10S]), b),
    "forward_speed g": lambda b: fs_wave_number(np.array([OMEGA_10S]), 10.0, b),
}

FLAGS = {
    "true": True,
    "false": False,
    "numpy_bool": np.bool_(True),
    "array_0d": np.array(True),
    "array_1d": np.array([True]),
    "array_object_0d": np.array(True, dtype=object),
    "array_object_1d": np.array([True], dtype=object),
    "bool_column": pd.Series([True]).to_numpy(),
    "categorical_column": pd.Series([True], dtype="category"),
    "bool_frame": pd.DataFrame({"a": [True]}),
}


@pytest.mark.parametrize("flag", sorted(FLAGS))
@pytest.mark.parametrize("name", sorted(CALLS))
def test_boolean_refused(name, flag):
    with pytest.raises(ValueError, match="not a boolean"):
        CALLS[name](FLAGS[flag])


@pytest.mark.parametrize(
    "omega",
    [
        np.array([True, False]),
        np.array([1.0, True], dtype=object),
        [1.0, True],
        pd.Series([True, False]),
        pd.Series([True, None], dtype="boolean"),
        pd.Series([True], dtype="category"),
        pd.DataFrame({"a": [True]}),
        pd.DataFrame({"a": [1.0], "b": [True]}),
        pd.Categorical([True]),
    ],
    ids=["bool_array", "object_array", "list", "bool_column", "nullable_bool_column",
         "categorical_column", "bool_frame", "mixed_frame", "categorical"],
)
@pytest.mark.parametrize("depth", [10.0, math.inf], ids=["finite", "deep"])
def test_forward_speed_omega_boolean_refused(omega, depth):
    # #6608 read NOTE 6: [True, False] gave k for 1 and 0 rad/s.
    with pytest.raises(ValueError, match="not a boolean"):
        fs_wave_number(omega, depth)


@pytest.mark.parametrize(
    "call",
    [
        lambda v: dispersion_wavenumber(v, 10.0),
        lambda v: dispersion_wavenumber(10.0, v),
        lambda v: wind_wave_number(v, 10.0),
        lambda v: fs_wave_number(np.array([OMEGA_10S]), v),
        lambda v: fs_wave_number(np.array([OMEGA_10S]), 10.0, v),
    ],
    ids=["openfoam period", "openfoam depth", "wind period", "fs depth", "fs g"],
)
@pytest.mark.parametrize(
    "value",
    [math.nan, np.array(math.nan), np.array([math.nan]), pd.Series([None], dtype="boolean").to_numpy()],
    ids=["nan", "nan_0d", "nan_column", "missing_bool_column"],
)
def test_nan_and_missing_column_give_no_value(call, value):
    # A NaN or a fully missing (all NA) column returns no wave number.
    with pytest.raises((ValueError, TypeError)):
        call(value)


def test_forward_speed_omega_nan_or_missing_refused():
    with pytest.raises(ValueError):
        fs_wave_number(np.array([np.nan, OMEGA_10S]), 10.0)
    with pytest.raises((ValueError, TypeError)):
        fs_wave_number(pd.Series([None, None], dtype="boolean"), 10.0)


def test_numbers_still_accepted_and_unchanged():
    # T 10 s, h 50 m: k 0.041541 1/m, the worked case of #5056 (g 9.80665).
    omega = OMEGA_10S
    assert lwl_wavenumber(np.float32(omega), np.int32(50)) == pytest.approx(0.041541, abs=1e-6)
    assert lwl_wavenumber(omega, math.inf) == pytest.approx(omega**2 / 9.80665)
    assert wind_wave_number(np.int32(10), 50.0) == pytest.approx(0.041541, abs=1e-6)
    # g 9.81 variants agree with the capytaine solver.
    k_cs = finite_depth_wave_number(10.0, 50.0, 9.81)
    assert dispersion_wavenumber(np.int32(10), np.int32(50)) == pytest.approx(k_cs, rel=1e-9)
    assert float(fs_wave_number(np.array([omega]), np.int32(50))[0]) == pytest.approx(k_cs, rel=1e-8)


@pytest.mark.parametrize(
    "number",
    [10, np.int64(10), np.int32(10), np.uint8(10), np.float32(10.0), np.array(10.0), np.array(10)],
    ids=["int", "int64", "int32", "uint8", "float32", "array_0d_float", "array_0d_int"],
)
def test_numeric_forms_give_the_float_value(number):
    # The boolean guard must not refuse a NumPy integer or a numeric 0-d array.
    assert dispersion_wavenumber(number, 50.0) == dispersion_wavenumber(10.0, 50.0)
    assert dispersion_wavenumber(10.0, number * 5) == dispersion_wavenumber(10.0, 50.0)
    assert wind_wave_number(number, 50.0) == wind_wave_number(10.0, 50.0)
    k = fs_wave_number(np.array([OMEGA_10S]), number * 5)
    assert k.tolist() == fs_wave_number(np.array([OMEGA_10S]), 50.0).tolist()
    w = np.array([1, 2], dtype=type(np.asarray(number).dtype.type(0)))
    assert fs_wave_number(w, 10.0).tolist() == fs_wave_number(np.array([1.0, 2.0]), 10.0).tolist()


@pytest.mark.parametrize("depth", [10.0, math.inf], ids=["finite", "deep"])
def test_table_forms_of_numbers_still_accepted(depth):
    # Unwrapping a table to NumPy must not refuse numbers in it (#7354 read).
    want = fs_wave_number(np.array([OMEGA_10S]), depth).tolist()
    for omega in (
        pd.Series([OMEGA_10S]),
        pd.Series([OMEGA_10S], dtype="category"),
        pd.DataFrame({"a": [OMEGA_10S]}),
    ):
        assert np.ravel(fs_wave_number(omega, depth)).tolist() == want
    assert wind_wave_number(pd.Series([10.0]).iloc[0], 50.0) == wind_wave_number(10.0, 50.0)


@pytest.mark.parametrize(
    "omega",
    [
        "10",
        np.array([1.0 + 2.0j]),
        np.timedelta64(10, "s"),
        np.datetime64("2026-12-25"),
        np.ma.array([1.0], mask=[True]),
        [1.0, np.timedelta64(1, "s")],
    ],
    ids=["text", "complex", "timedelta", "datetime", "masked", "list_timedelta"],
)
def test_forward_speed_omega_non_numbers_refused(omega):
    # Main read "10" as 10 rad/s, a timedelta as its tick count and a date as
    # its day count; omega now goes through validate.finite_values.
    with pytest.raises(ValueError, match="omega must be finite"):
        fs_wave_number(omega, 50.0)


@pytest.mark.parametrize(
    "period",
    [1.0 + 2.0j, "10", np.timedelta64(10, "s"), None, math.nan, math.inf, 0.0, -10.0,
     pd.Series([10.0])],
    ids=["complex", "text", "timedelta", "none", "nan", "inf", "zero", "negative", "series"],
)
def test_wind_period_must_be_a_positive_real_scalar(period):
    # Main gave k 0.161 1/m for the complex period 1+2j, dropping the imaginary part.
    with pytest.raises((TypeError, ValueError), match="period_s"):
        wind_wave_number(period, 50.0)
