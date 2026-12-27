"""Input checks of the joint-table expanders (follow-up to #7456, after-merge read).

``joint_table_cases`` and ``joint_table_sample`` must refuse the cell values
that ``full_factorial`` refuses (NaN, None, booleans, numeric text, dates,
times, time spans, complex and masked values), treat ``1`` and ``1.0`` as the
same cell, and give a value, not an OverflowError, for large finite weights.
The tables are synthetic test fixtures.
"""
import datetime
import json
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.parametrics.case_spec import (
    CaseSpecError,
    joint_table_cases,
    joint_table_sample,
    latin_hypercube,
)

from .test_case_spec_joint_7287 import BASE, HS, TP


def _table(*cells):
    return {"paths": [HS, TP], "cells": [{"values": v, "weight": w} for v, w in cells]}


HOSTILE_VALUES = [
    float("nan"),
    np.float64("nan"),
    float("inf"),
    -float("inf"),
    None,
    True,
    np.bool_(False),
    "1.0",
    " 1.0",
    "",
    "nan",
    datetime.date(2026, 1, 1),
    datetime.datetime(2026, 1, 1, 0, 0),
    datetime.time(12, 0),
    datetime.timedelta(hours=1),
    np.timedelta64(1, "h"),
    np.datetime64("2026-01-01"),
    1 + 0j,
    np.complex128(1.0),
    np.ma.masked,
    np.ma.array(1.0, mask=True),
    [float("nan")],
    {"a": None},
    object(),
]


def _id(value):
    # repr(object()) holds an address, which differs between xdist workers.
    return type(value).__name__ if type(value) is object else repr(value)


@pytest.mark.parametrize("value", HOSTILE_VALUES, ids=_id)
def test_joint_table_cases_refuses_hostile_cell_values(value):
    with pytest.raises(CaseSpecError, match="cell 0 value 0"):
        joint_table_cases(BASE, _table(([value, 6.0], 1)))


@pytest.mark.parametrize("value", HOSTILE_VALUES, ids=_id)
def test_joint_table_sample_refuses_hostile_cell_values(value):
    with pytest.raises(CaseSpecError, match="cell 0 value 0"):
        joint_table_sample(BASE, _table(([value, 6.0], 1)), n_samples=2, seed=0)


@pytest.mark.parametrize("weight", [
    True, np.bool_(True), None, "1", float("nan"), float("inf"), -1, -0.5,
    np.timedelta64(1, "h"), np.datetime64("2026-01-01"), 1 + 0j,
    np.ma.masked, datetime.timedelta(hours=1), [1],
], ids=_id)
def test_joint_table_refuses_hostile_weights(weight):
    with pytest.raises(CaseSpecError, match="cell 0.*weight"):
        joint_table_cases(BASE, _table(([1.0, 6.0], weight)))


def test_numpy_scalars_become_plain_values():
    # np.int64 crashed json.dumps (TypeError) on main; it is now a Python int.
    cases = joint_table_cases(BASE, _table(([np.int64(1), np.float64(6.0)], np.int64(3))))
    plain = joint_table_cases(BASE, _table(([1, 6.0], 3)))
    assert cases == plain
    hs = cases[0]["environment"]["wave"]["hs_m"]
    assert hs == 1 and type(hs) is int
    assert cases[0]["parameters"]["probability"] == 1.0
    json.dumps(cases)  # plain data


def test_numpy_float_value_has_the_python_float_case_id():
    a = joint_table_cases(BASE, _table(([np.float64(1.5), 6.0], 1)))
    b = joint_table_cases(BASE, _table(([1.5, 6.0], 1)))
    assert a[0]["case_id"] == b[0]["case_id"]


@pytest.mark.parametrize("first, second", [
    ([1, 6.0], [1.0, 6.0]),
    ([1.0, 6], [1, 6.0]),
    ([np.int64(3), 8.0], [3.0, 8.0]),
    ([Decimal("2"), 8.0], [2, 8.0]),
])
def test_mixed_int_and_float_cells_are_one_cell(first, second):
    with pytest.raises(CaseSpecError, match="cell 1: repeats"):
        joint_table_cases(BASE, _table((first, 1), (second, 1)))


def test_distinct_cells_still_pass():
    cases = joint_table_cases(BASE, _table(([1, 6.0], 1), ([1.5, 6.0], 3)))
    assert [c["parameters"]["probability"] for c in cases] == [0.25, 0.75]


@pytest.mark.parametrize("weights, expected", [
    # 1e308 + 1e308 overflows a float; each is half the total.
    ((1e308, 1e308), [0.5, 0.5]),
    # 1.5e308 + 0.5e308 = 2e308 overflows; 1.5 / 2 = 0.75 and 0.5 / 2 = 0.25.
    ((1.5e308, 0.5e308), [0.75, 0.25]),
    # subnormal weights: 5e-324 / 1e-323 = 0.5
    ((5e-324, 5e-324), [0.5, 0.5]),
])
def test_large_and_tiny_finite_weights_give_probabilities(weights, expected):
    table = _table(([1.0, 6.0], weights[0]), ([1.0, 8.0], weights[1]))
    cases = joint_table_cases(BASE, table)
    assert [c["parameters"]["probability"] for c in cases] == pytest.approx(expected, rel=1e-15)
    drawn = joint_table_sample(BASE, table, n_samples=3, seed=0)
    assert len(drawn) == 3


def test_ordinary_weights_keep_their_exact_probabilities():
    # 80/200 = 0.4, 40/200 = 0.2, 50/200 = 0.25, 20/200 = 0.1, 10/200 = 0.05,
    # each the correctly rounded quotient, bit for bit as before.
    table = _table(([1.0, 6.0], 80), ([1.0, 8.0], 40), ([3.0, 8.0], 50),
                   ([3.0, 10.0], 20), ([5.0, 10.0], 10))
    probs = [c["parameters"]["probability"] for c in joint_table_cases(BASE, table)]
    assert probs == [80 / 200, 40 / 200, 50 / 200, 20 / 200, 10 / 200]


def test_negative_seed_is_a_case_spec_error():
    # numpy.default_rng(-1) raised ValueError, not CaseSpecError.
    with pytest.raises(CaseSpecError, match="seed"):
        joint_table_sample(BASE, _table(([1.0, 6.0], 1)), n_samples=2, seed=-1)
    with pytest.raises(CaseSpecError, match="seed"):
        latin_hypercube(BASE, {HS: (1.0, 2.0)}, n_samples=2, seed=-1)
