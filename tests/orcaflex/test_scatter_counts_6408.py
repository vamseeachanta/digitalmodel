"""Scatter occurrences given as counts give operability within 0-100 % (#6408).

Hand calculation for the scatter used below:
Hs upper edges = [1, 2] m, Tp upper edges = [6, 8] s, counts = [[12, 3], [1, 7]].
Total = 12 + 3 + 1 + 7 = 23. With Hs <= 1.5 m only the first row passes:
12 + 3 = 15; 15 / 23 = 0.652174 -> 65.2 %, complement 34.8 %.
With Hs <= 2.0 m and Tp <= 6 s: 12 + 1 = 13; 13 / 23 = 0.565217 -> 56.5 %.
"""

import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.orcaflex.weather_window import (
    OperabilityInput,
    OperabilityTable,
    ScatterDiagram,
)

COUNTS = [[12, 3], [1, 7]]


def _scatter(occurrences):
    return ScatterDiagram(hs_bins=[1.0, 2.0], tp_bins=[6.0, 8.0], occurrences=occurrences)


def test_counts_give_operability_share_of_total():
    result = OperabilityInput(hs_limit=1.5, scatter=_scatter(COUNTS)).calculate_operability()
    assert result["operability_pct"] == 65.2
    assert result["non_operability_pct"] == 34.8


def test_counts_and_probabilities_agree():
    probs = [[c / 23 for c in row] for row in COUNTS]
    for hs, tp in [(1.5, None), (2.0, 6.0), (2.0, None), (0.5, None)]:
        by_count = _scatter(COUNTS).total_probability_below(hs, tp)
        by_prob = _scatter(probs).total_probability_below(hs, tp)
        assert by_count == pytest.approx(by_prob, abs=1e-12)
    assert _scatter(COUNTS).total_probability_below(2.0, 6.0) == 0.5652


def test_table_with_counts_stays_within_100_pct():
    table = OperabilityTable(hs_limits=[0.5, 1.0, 1.5, 2.0, 5.0], scatter=_scatter(COUNTS))
    pcts = [row["operability_pct"] for row in table.generate_table()]
    assert pcts == [0.0, 65.2, 65.2, 100.0, 100.0]


def test_numpy_int32_counts():
    counts = np.array(COUNTS, dtype=np.int32)
    sd = _scatter(counts.tolist())
    assert sd.total_probability_below(1.5) == 0.6522
    sd_np = _scatter([[np.int32(c) for c in row] for row in COUNTS])
    assert sd_np.total_probability_below(1.5) == 0.6522


def test_missing_tp_column_refused():
    # Only the Tp <= 6 s column is given for two Tp bins: the share of the
    # Tp <= 8 s column is unknown, so the scatter is an input error (#6623
    # after-merge read), not 12 / 13 of the present cells.
    with pytest.raises(ValidationError, match="Hs bin"):
        _scatter([[12], [1]])


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0])
def test_non_finite_or_negative_cell_refused(bad):
    with pytest.raises(ValidationError):
        _scatter([[12, bad], [1, 7]])


def test_boolean_cell_refused():
    with pytest.raises(ValidationError):
        _scatter([[True, 3], [1, 7]])


def test_bad_cell_set_after_construction_refused():
    sd = _scatter(COUNTS)
    sd.occurrences = [[12, math.nan], [1, 7]]
    with pytest.raises(ValueError, match="finite"):
        sd.total_probability_below(1.5)


def test_all_zero_scatter_refused():
    with pytest.raises(ValueError, match="no occurrences"):
        _scatter([[0, 0], [0, 0]]).total_probability_below(1.5)


def test_nan_limit_refused():
    with pytest.raises(ValueError, match="hs_limit"):
        _scatter(COUNTS).total_probability_below(math.nan)
    with pytest.raises(ValueError, match="tp_limit"):
        _scatter(COUNTS).total_probability_below(1.5, math.nan)

