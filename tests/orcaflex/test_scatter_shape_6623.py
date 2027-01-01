"""Scatter shape must match the bins, so no supplied cell leaves the total.

Follow-up to #6623 (after-merge read). Hand calculation for the main repro:
Hs upper edges = [1, 2] m, Tp upper edges = [6, 8] s, probabilities
[[0.3, 0.1], [0.2, 0.1], [0.3, 0.0]] (sum 1.0, three Hs rows for two Hs bins).
The true share at Hs <= 1.5 m is 0.3 + 0.1 = 0.4; #6623 divided by the
in-grid cells only, 0.4 / (1.0 - 0.3) = 0.5714, and at Hs <= 2.0 m it gave
0.7 / 0.7 = 1.0 (100 % operable) instead of 0.7. The third row has no Hs bin,
so its share cannot be placed and the scatter is refused.
"""

import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.orcaflex.weather_window import OperabilityInput, ScatterDiagram

HS_BINS = [1.0, 2.0]
TP_BINS = [6.0, 8.0]
COUNTS = [[12, 3], [1, 7]]
OPEN_TOP_ROW = [[0.3, 0.1], [0.2, 0.1], [0.3, 0.0]]


def _scatter(occurrences):
    return ScatterDiagram(hs_bins=HS_BINS, tp_bins=TP_BINS, occurrences=occurrences)


@pytest.mark.parametrize(
    "occurrences",
    [
        OPEN_TOP_ROW,  # extra Hs row (open top bin left out of hs_bins)
        [[12, 3, 5], [1, 7, 2]],  # extra Tp column
        [[12], [1]],  # missing Tp column
        [[12, 3]],  # missing Hs row
        [[12, 3], [1]],  # ragged rows (IndexError before)
        np.array(OPEN_TOP_ROW),  # ndarray input with the wrong shape
    ],
    ids=["extra-row", "extra-col", "missing-col", "missing-row", "ragged", "ndarray"],
)
def test_shape_mismatch_refused_at_construction(occurrences):
    with pytest.raises(ValidationError, match="Hs bin"):
        _scatter(occurrences)


def test_open_top_row_does_not_report_full_operability():
    with pytest.raises(ValidationError, match="Hs bin"):
        OperabilityInput(hs_limit=2.0, scatter=_scatter(OPEN_TOP_ROW))


def test_custom_scatter_with_default_bins_refused():
    # 13 x 14 cells against the default 12 Hs x 13 Tp bins.
    with pytest.raises(ValidationError, match="12 rows of 13"):
        ScatterDiagram(occurrences=[[1.0] * 14 for _ in range(13)])


def test_shape_mismatch_after_assignment_refused():
    sd = _scatter(COUNTS)
    sd.occurrences = OPEN_TOP_ROW
    with pytest.raises(ValueError, match="Hs bin"):
        sd.total_probability_below(1.5)
    sd = _scatter(COUNTS)
    sd.hs_bins = [1.0]
    with pytest.raises(ValueError, match="Hs bin"):
        sd.total_probability_below(1.5)


def test_matching_probabilities_unchanged():
    # 0.3 + 0.1 = 0.4 at Hs <= 1.0 m; all 1.0 at Hs <= 2.0 m.
    sd = _scatter([[0.3, 0.1], [0.2, 0.4]])
    assert sd.total_probability_below(1.5) == 0.4
    assert sd.total_probability_below(2.0) == 1.0
    # Counts: 15 / 23 = 0.652174 -> 0.6522.
    assert _scatter(COUNTS).total_probability_below(1.5) == 0.6522


def test_numpy_integer_and_tuple_input_accepted():
    for occ in (
        np.array(COUNTS, dtype=np.int64),
        [tuple(np.int16(c) for c in row) for row in COUNTS],
        tuple(tuple(row) for row in COUNTS),
    ):
        assert _scatter(occ).total_probability_below(1.5) == 0.6522


@pytest.mark.parametrize(
    "cell",
    [np.array(True), np.array([True]), np.array([1.0]), np.array([[3.0]])],
    ids=["0d-bool", "1d-bool", "1d-float", "2d-float"],
)
def test_boolean_or_array_cell_refused(cell):
    with pytest.raises(ValidationError):
        _scatter([[cell, 3], [1, 7]])


def test_huge_integer_cell_gives_validation_error():
    with pytest.raises(ValidationError, match="finite"):
        _scatter([[10**400, 3], [1, 7]])


def test_cell_sum_overflow_gives_share_not_nan():
    # Each cell is finite but 1e308 + 1e308 overflows. Scaled by the largest
    # cell the grid is [[1, 1], [0, 0]]: share at Hs <= 1 m = 2 / 2 = 1.0, and
    # with Tp <= 6 s it is 1 / 2 = 0.5.
    sd = _scatter([[1e308, 1e308], [0.0, 0.0]])
    assert sd.total_probability_below(1.5) == 1.0
    assert sd.total_probability_below(1.5, 6.0) == 0.5
    sd = _scatter([[1e308, 1e308], [1e308, 1e308]])
    assert sd.total_probability_below(1.5) == 0.5


def test_nan_cell_in_ndarray_refused():
    with pytest.raises(ValidationError, match="finite"):
        _scatter(np.array([[12.0, math.nan], [1.0, 7.0]]))


def test_empty_bins_still_refused_as_no_occurrences():
    with pytest.raises(ValueError, match="no occurrences"):
        ScatterDiagram(hs_bins=[]).total_probability_below(1.5)


# Second read of #6714: inputs the cell and limit checks let through.
# Base case COUNTS on [1, 2] x [6, 8]: 15 / 23 = 0.6522 at Hs <= 1.5 m.


@pytest.mark.parametrize(
    "cell",
    [
        np.timedelta64(1),  # np.signedinteger subclass; float() gave 1.0
        np.datetime64("2026-01-01"),
        "3",  # text; float() parsed it as 3.0
        np.array(True, dtype=object),  # 0-d object bool read as 1.0
    ],
    ids=["timedelta64", "datetime64", "text", "0d-object-bool"],
)
def test_time_text_or_hidden_bool_cell_refused(cell):
    with pytest.raises(ValidationError):
        _scatter([[cell, 3], [1, 7]])
    sd = _scatter(COUNTS)
    sd.occurrences = [[cell, 3], [1, 7]]
    with pytest.raises(ValueError):
        sd.total_probability_below(1.5)


@pytest.mark.parametrize(
    "limit", [True, np.bool_(True), np.timedelta64(2), None, "1.5", 1.5 + 0j]
)
def test_non_real_hs_limit_refused(limit):
    with pytest.raises((TypeError, ValueError)):
        _scatter(COUNTS).total_probability_below(limit)


@pytest.mark.parametrize("limit", [True, np.timedelta64(6), "6", math.nan])
def test_non_real_tp_limit_refused(limit):
    with pytest.raises((TypeError, ValueError)):
        _scatter(COUNTS).total_probability_below(2.0, limit)


def test_numpy_scalar_limits_accepted():
    # Tp <= 6 s at Hs <= 2 m: (12 + 1) / 23 = 0.565217 -> 0.5652.
    sd = _scatter(COUNTS)
    assert sd.total_probability_below(np.int32(1)) == 0.6522
    assert sd.total_probability_below(np.float32(2.0), np.int64(6)) == 0.5652
    assert sd.total_probability_below(math.inf) == 1.0
    assert sd.total_probability_below(-math.inf) == 0.0


@pytest.mark.parametrize(
    "bins",
    [
        {"hs_bins": [math.nan, 2.0]},
        {"tp_bins": [math.nan, 8.0]},
        {"hs_bins": [1.0, math.inf]},
        {"hs_bins": [True, 2.0]},
        {"tp_bins": [6.0, np.timedelta64(8)]},
    ],
    ids=["nan-hs", "nan-tp", "inf-hs", "bool-hs", "timedelta-tp"],
)
def test_non_finite_or_non_real_bin_edge_refused(bins):
    kwargs = {"hs_bins": HS_BINS, "tp_bins": TP_BINS, "occurrences": COUNTS, **bins}
    with pytest.raises(ValidationError):
        ScatterDiagram(**kwargs)
