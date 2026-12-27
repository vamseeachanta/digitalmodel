"""GEF reader inputs after the #7469 read: every input checked with common.validate.

Accepted domain of ``cpt_from_gef_columns``:

* a cell is None or a Python float NaN (void), or a finite real number
  (Python or NumPy integer or float, Fraction, Decimal); a cell equal to its
  column's void value is void;
* a void value is None or a finite real number;
* ``area_ratio`` and ``file_area_ratio`` are None (not given) or a finite real
  number in [0, 1].

Booleans (Python and NumPy), text, bytes, NumPy dates and durations,
``datetime`` values, complex numbers, masked entries, pandas NA and integers too
large for a float are refused with GEFCPTError.
"""

import datetime
from fractions import Fraction

import numpy as np
import pandas as pd
import pytest

from digitalmodel.geotechnical.gef_cpt import GEFCPTError, cpt_from_gef_columns

UNITS = {"penetrationLength": "m", "coneResistance": "MPa", "localFriction": "MPa",
         "porePressureU2": "MPa"}

REFUSED = [
    pytest.param(True, id="bool"),
    pytest.param(np.bool_(True), id="np.bool_"),
    pytest.param("0.8", id="text"),
    pytest.param(b"0.8", id="bytes"),
    pytest.param(np.timedelta64(1, "s"), id="np.timedelta64"),
    pytest.param(np.datetime64("2020-01-01"), id="np.datetime64"),
    pytest.param(datetime.timedelta(seconds=1), id="timedelta"),
    pytest.param(datetime.datetime(2020, 1, 1), id="datetime"),
    pytest.param(0.8 + 0j, id="complex"),
    pytest.param(np.complex128(0.8), id="np.complex128"),
    pytest.param(np.ma.masked, id="masked"),
    pytest.param(pd.NA, id="pd.NA"),
    pytest.param(float("nan"), id="nan"),
    pytest.param(np.float32("nan"), id="np.float32-nan"),
    pytest.param(float("inf"), id="inf"),
    pytest.param(10**400, id="int-overflow"),
    pytest.param(2**1024, id="first-overflowing-int"),
]


def _columns(**changes):
    columns = {"penetrationLength": [1.0, 2.0], "coneResistance": [1.5, 3.0],
               "localFriction": [0.02, 0.045], "porePressureU2": [0.1, 0.2]}
    columns.update(changes)
    return columns


@pytest.mark.parametrize("keyword", ["area_ratio", "file_area_ratio"])
@pytest.mark.parametrize("value", REFUSED)
def test_area_ratio_outside_domain_is_refused(keyword, value):
    # CHANGES 1: np.bool_(True) was read as an area ratio of 1.0.
    with pytest.raises(GEFCPTError, match="area ratio"):
        cpt_from_gef_columns(_columns(), units=UNITS, **{keyword: value})


@pytest.mark.parametrize("keyword", ["area_ratio", "file_area_ratio"])
@pytest.mark.parametrize("value", [-0.1, 1.0000001])
def test_area_ratio_outside_zero_one_is_refused(keyword, value):
    with pytest.raises(GEFCPTError, match="area ratio"):
        cpt_from_gef_columns(_columns(), units=UNITS, **{keyword: value})


@pytest.mark.parametrize("keyword", ["area_ratio", "file_area_ratio"])
@pytest.mark.parametrize("value, expected", [
    (0, 0.0), (1, 1.0), (0.8, 0.8), (np.float32(0.75), 0.75), (np.int64(1), 1.0),
    (Fraction(4, 5), 0.8),
])
def test_area_ratio_in_domain_is_kept(keyword, value, expected):
    read = cpt_from_gef_columns(_columns(), units=UNITS, **{keyword: value})
    assert read.cpt.area_ratio == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("column", ["penetrationLength", "coneResistance", "localFriction",
                                    "porePressureU2"])
@pytest.mark.parametrize("value", [v for v in REFUSED
                                   if v.id not in ("nan",)])  # a float NaN is a void
def test_cell_outside_domain_is_refused(column, value):
    # NOTE 2: np.timedelta64 raised a raw TypeError from float().
    with pytest.raises(GEFCPTError, match=column):
        cpt_from_gef_columns(_columns(**{column: [1.0, value]}), units=UNITS, area_ratio=0.8)


def test_numpy_integer_cells_are_read():
    # 2 MPa = 2.0e6 Pa; 3 MPa = 3.0e6 Pa; 1/50 MPa = 2.0e4 Pa.
    read = cpt_from_gef_columns(
        _columns(coneResistance=[np.int64(2), np.uint8(3)],
                 localFriction=[Fraction(1, 50), np.float32(0.045)]),
        units=UNITS, area_ratio=0.8)
    assert read.cpt.qc_pa == pytest.approx((2.0e6, 3.0e6), rel=1e-12)
    assert read.cpt.fs_pa == pytest.approx((2.0e4, 4.5e4), rel=1e-6)


def test_boolean_cell_is_refused_even_when_it_equals_the_void_value():
    # np.bool_(True) == 1.0, so the row was dropped as void instead of refused.
    with pytest.raises(GEFCPTError, match="coneResistance"):
        cpt_from_gef_columns(_columns(coneResistance=[np.bool_(True), 3.0]), units=UNITS,
                             voids={"coneResistance": 1.0}, area_ratio=0.8)


@pytest.mark.parametrize("value", [True, np.bool_(True), "-999", float("nan"), np.timedelta64(1)])
def test_void_value_outside_domain_is_refused(value):
    with pytest.raises(GEFCPTError, match="void"):
        cpt_from_gef_columns(_columns(), units=UNITS, voids={"porePressureU2": value},
                             area_ratio=0.8)


def test_void_rows_still_dropped_and_void_u2_still_none():
    # Void values and NaN or None cells keep their meaning.
    read = cpt_from_gef_columns(
        {"penetrationLength": [1.0, 2.0, 3.0], "coneResistance": [1.5, -999.0, None],
         "localFriction": [0.02, 0.03, 0.04], "porePressureU2": [float("nan"), 0.1, 0.2]},
        units=UNITS, voids={"coneResistance": -999.0}, area_ratio=0.8)
    assert read.dropped_void_rows == (1, 2)
    assert read.cpt.qc_pa == pytest.approx((1.5e6,), rel=1e-12)
    assert read.cpt.u2_pa == (None,)


def test_fully_missing_u2_column_gives_none():
    columns = _columns()
    del columns["porePressureU2"]
    read = cpt_from_gef_columns(columns, units=UNITS, area_ratio=0.8)
    assert read.cpt.u2_pa == (None, None)


def test_numpy_float64_nan_cell_is_still_a_void():
    # np.float64 is a float subclass, so its NaN stays void as before.
    read = cpt_from_gef_columns(_columns(coneResistance=[np.float64("nan"), 3.0],
                                         porePressureU2=[0.1, np.float64("nan")]),
                                units=UNITS, area_ratio=0.8)
    assert read.dropped_void_rows == (0,)
    assert read.cpt.u2_pa == (None,)


def test_revision_d_refusal_messages_are_kept():
    with pytest.raises(GEFCPTError, match=r"^coneResistance: True is not a number$"):
        cpt_from_gef_columns(_columns(coneResistance=[True, 3.0]), units=UNITS, area_ratio=0.8)
    with pytest.raises(GEFCPTError, match=r"^coneResistance: integer too large for a float$"):
        cpt_from_gef_columns(_columns(coneResistance=[10**400, 3.0]), units=UNITS, area_ratio=0.8)
    with pytest.raises(GEFCPTError,
                       match=r"^area ratio: the given area ratio True is not a number$"):
        cpt_from_gef_columns(_columns(), units=UNITS, area_ratio=True)
