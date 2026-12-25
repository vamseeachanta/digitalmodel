# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Refusals added by the riser_results module report (#7991), fixes F1 and F2."""

import pytest

from digitalmodel.riser_results.exporter import _row_float
from digitalmodel.riser_results.native import final_touchdown
from digitalmodel.riser_results.schema import number, vector


@pytest.mark.parametrize("call", [
    lambda: number(10**400, "x"),
    lambda: vector([0, 10**400], "x"),
    lambda: final_touchdown([0, 10**400], [1, 0], 0.0),
])
def test_huge_integers_raise_value_error(call):
    # F1: math.isfinite(10**400) raises OverflowError; public helpers must raise ValueError.
    with pytest.raises(ValueError, match="invalid numeric value"):
        call()


@pytest.mark.parametrize("value", [True, False])
def test_case_row_refuses_booleans(value):
    # F2: float(True) is 1.0, so a boolean row field was read as 1 mm.
    with pytest.raises(ValueError, match="outside_diameter_mm"):
        _row_float({"outside_diameter_mm": value}, "outside_diameter_mm")


def test_case_row_reads_text_and_numbers():
    assert _row_float({"d": "273.100"}, "d") == 273.1
    assert _row_float({"d": 19.4}, "d") == 19.4
