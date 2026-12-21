"""Pinned worked case and input contract for rainflow counting (#5054).

``rainflow_count(time_series)`` is a candidate for a port to the aceengineer.com
MCP server. These tests fix the call signature, the ASTM E1049 worked case and
the refusal of unusable input with a ValueError that names the input.

Comparator classes:

* ``standard-table``: ASTM E1049-85 (Reapproved 2017), Sec. 5.4.4, Fig. 6
  history [-2, 1, -3, 5, -1, 3, -4, 4, -2] and the cycle counts the standard
  tabulates for it: range 3: 0.5, 4: 1.5, 6: 0.5, 8: 1.0, 9: 0.5.
* ``hand``: the per-row ranges and means, from stepping the Sec. 5.4.4
  three-point procedure by hand (S = starting point, Y = range under
  consideration, X = the next range):

  1. A-B-C: Y = |-2 - 1| = 3, X = |1 - (-3)| = 4 >= Y, Y holds S:
     half cycle, range 3, mean -0.5; discard A, S = B.
  2. B-C-D: Y = 4, X = 8 >= Y, Y holds S: half cycle, range 4,
     mean -1.0; discard B, S = C.
  3. C-D-E: Y = 8, X = 6 < Y. D-E-F: Y = 6, X = 4 < Y.
  4. E-F-G: Y = |-1 - 3| = 4, X = |3 - (-4)| = 7 >= Y, Y does not hold S:
     full cycle, range 4, mean 1.0; discard E and F.
  5. C-D-G: Y = 8, X = |5 - (-4)| = 9 >= Y, Y holds S: half cycle, range 8,
     mean 1.0; discard C, S = D.
  6. D-G-H: Y = 9, X = 8 < Y. G-H-I: Y = 8, X = 6 < Y. End of data.
  7. Residual ranges D-G, G-H, H-I are half cycles: range 9 mean 0.5,
     range 8 mean 0.0, range 6 mean 1.0.
"""
from __future__ import annotations

import inspect
from collections import defaultdict

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue.rainflow import rainflow_count

ASTM_FIG6 = [-2.0, 1.0, -3.0, 5.0, -1.0, 3.0, -4.0, 4.0, -2.0]

# ASTM E1049 Sec. 5.4.4 table for the Fig. 6 history: range -> cycles.
ASTM_TABLE = {3.0: 0.5, 4.0: 1.5, 6.0: 0.5, 8.0: 1.0, 9.0: 0.5}

# Hand-stepped rows (range, mean, cycles); see the module docstring.
HAND_ROWS = sorted(
    [
        (3.0, -0.5, 0.5),
        (4.0, -1.0, 0.5),
        (4.0, 1.0, 1.0),
        (8.0, 1.0, 0.5),
        (9.0, 0.5, 0.5),
        (8.0, 0.0, 0.5),
        (6.0, 1.0, 0.5),
    ]
)


def test_signature_is_stable():
    params = list(inspect.signature(rainflow_count).parameters)
    assert params == ["time_series", "time"]


def test_astm_e1049_fig6_cycle_table():
    result = rainflow_count(ASTM_FIG6)
    totals: dict[float, float] = defaultdict(float)
    for rng, cyc in zip(result["stress_range"], result["cycles"]):
        totals[float(rng)] += float(cyc)
    assert dict(totals) == ASTM_TABLE
    assert sum(totals.values()) == 4.0


def test_astm_e1049_fig6_rows_match_hand_steps():
    result = rainflow_count(ASTM_FIG6)
    rows = sorted(
        (float(r), float(m), float(c))
        for r, m, c in zip(result["stress_range"], result["mean_stress"], result["cycles"])
    )
    assert rows == pytest.approx(HAND_ROWS)


def test_scaling_carries_the_unit():
    """Counting is linear in the input unit: MPa x 10 gives ranges x 10."""
    result = rainflow_count(np.array(ASTM_FIG6) * 10.0)
    assert sorted(result["stress_range"]) == pytest.approx(
        sorted(r * 10.0 for r, _, _ in HAND_ROWS)
    )


def test_accepts_list_array_and_series_alike():
    a = rainflow_count(ASTM_FIG6)
    b = rainflow_count(np.array(ASTM_FIG6))
    c = rainflow_count(pd.Series(ASTM_FIG6))
    pd.testing.assert_frame_equal(a, b)
    pd.testing.assert_frame_equal(a, c)


@pytest.mark.parametrize(
    ("time_series", "message"),
    [
        ([0.0, np.nan, 1.0], "time_series must not contain NaN"),
        ([0.0, np.inf, 1.0], "time_series must not contain infinite"),
        ([0.0, -np.inf, 1.0], "time_series must not contain infinite"),
        ([True, False, True], "time_series must hold numbers, not booleans"),
        ([0.0, True, 0.0], "time_series must hold numbers, not booleans"),
        ((0.0, np.True_, 0.0), "time_series must hold numbers, not booleans"),
        (np.array([0.0, True, 0.0], dtype=object), "time_series must hold numbers, not booleans"),
        (pd.Series([0.0, True, 0.0], dtype=object), "time_series must hold numbers, not booleans"),
        (["a", "b", "c"], "time_series must hold real numbers"),
        ([1 + 2j, 0j, 3j], "time_series must hold real numbers, not complex"),
        ([[0.0, 1.0], [2.0, 3.0]], "time_series must be a 1-D sequence"),
    ],
)
def test_refuses_unusable_time_series(time_series, message):
    with pytest.raises(ValueError, match=message):
        rainflow_count(time_series)


def test_refuses_time_of_other_length():
    with pytest.raises(ValueError, match="time must be 1-D and the same length"):
        rainflow_count(ASTM_FIG6, time=np.arange(5))


def test_accepts_matching_time():
    result = rainflow_count(ASTM_FIG6, time=np.arange(len(ASTM_FIG6)))
    assert result["cycles"].sum() == 4.0
