"""Converged-lines count through the shared criterion operators (#8293).

``tension_diff_percent`` is (T - T_target) / T_target x 100, so a line is
converged when |tension_diff_percent - 0| <= 10 %. Edge values are built the
way the pretension writer builds them.
"""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.analysis import comparative
from digitalmodel.solvers.orcaflex.analysis.comparative import _converged_lines


def _df(values, dtype=None):
    return pd.DataFrame({"tension_diff_percent": pd.Series(values, dtype=dtype)})


def test_criterion_records_operator_comparator_and_unit():
    record = comparative.CONVERGED_CRITERION.to_record()
    assert record["operator"] == "absolute_residual"
    assert record["comparator"] == "<="
    assert record["response_unit"] == "%"
    assert record["limit"] == {"value": "10.0", "unit": "%"}


def test_line_on_the_limit_from_float_round_off_counts_as_converged():
    # current 0.77 against target 0.7 is +10 % exactly in decimals;
    # (0.77 - 0.7) / 0.7 * 100 = 10.000000000000009 in floats.
    on_limit = (0.77 - 0.7) / 0.7 * 100
    assert on_limit > 10.0
    assert _converged_lines(_df([on_limit, -on_limit, 5.0])) == 3


def test_limit_edges_and_just_outside():
    # -10, +10 on the limit; 10.001 and -10.5 outside; first and last elements.
    assert _converged_lines(_df([-10.0, 0.0, 10.0])) == 3
    assert _converged_lines(_df([10.001, 0.0, -10.5])) == 1
    assert _converged_lines(_df([10.0])) == 1


def test_numpy_integer_column_is_counted():
    assert _converged_lines(_df(np.array([10, -11, 3], dtype=np.int32))) == 2


def test_missing_and_empty_columns():
    assert _converged_lines(pd.DataFrame({"other": [1.0]})) is None
    assert math.isnan(_converged_lines(_df([1.0, None])))
    assert math.isnan(_converged_lines(_df([float("nan")] * 2)))
    assert math.isnan(_converged_lines(_df([], dtype=float)))


@pytest.mark.parametrize(
    "values, dtype",
    [
        ([True, False], bool),
        ([1.0, True], object),
        ([np.bool_(True), 2.0], object),
        ([1 + 0j, 2.0], complex),
        ([pd.Timedelta(seconds=1)] * 2, None),
        ([pd.Timestamp("2026-01-01")] * 2, None),
        (["abc", 1.0], object),
        ([float("inf"), 1.0], float),
    ],
)
def test_non_real_cells_are_refused(values, dtype):
    # Before #8293, True counted as |1| <= 10 and malformed text as missing.
    with pytest.raises(ValueError):
        _converged_lines(_df(values, dtype))
