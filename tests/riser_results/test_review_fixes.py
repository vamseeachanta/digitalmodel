# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Fixes from the riser_results module report code review (#7991)."""

import pytest

from digitalmodel.riser_results.exporter import _row_float
from digitalmodel.riser_results.native import final_touchdown
from digitalmodel.riser_results.schema import number, vector


@pytest.mark.parametrize("value", [10**400, -(10**400), 10**309], ids=["1e400", "-1e400", "1e309"])
def test_f1_integer_too_large_for_float_is_value_error(value):
    # F1: math.isfinite and float() raised OverflowError, which the CLI does not catch.
    with pytest.raises(ValueError, match="invalid numeric value"):
        number(value, "x")
    with pytest.raises(ValueError):
        vector([0, value], "x")


def test_f1_final_touchdown_overflow_is_value_error():
    with pytest.raises(ValueError):
        final_touchdown([0, 10**400], [1.0, 0.0], 0.0)


@pytest.mark.parametrize("value", [True, False])
def test_f2_case_row_boolean_is_refused(value):
    # F2: float(True) == 1.0 read a boolean as a 1 mm diameter or a 1 s duration.
    with pytest.raises(ValueError, match="fatigue_stationary_seconds"):
        _row_float({"fatigue_stationary_seconds": value}, "fatigue_stationary_seconds")


def test_case_row_text_and_numbers_still_accepted():
    assert _row_float({"d": "273.100"}, "d") == 273.1
    assert _row_float({"d": 3600}, "d") == 3600.0
