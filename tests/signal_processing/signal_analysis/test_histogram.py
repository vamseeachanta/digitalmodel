"""Histogram counts from BasicStatistics.get_histograms, checked by hand.

The earlier version of this file replaced the module with a MagicMock and
compared a literal list with itself, so it never called the code.

Dataset [1, 1, 2, 2, 2, 2, 3], 5 bins. numpy.histogram bins are half-open
[a, b) except the last, which is closed (NumPy reference, numpy.histogram).

Given bin_range (0, 10): the edges are 0, 2, 4, 6, 8, 10, so [0, 2) holds
1, 1 and [2, 4) holds 2, 2, 2, 2, 3: counts [2, 5, 0, 0, 0]. This range
differs from the one inferred below, so a method that ignored bin_range
would give [0, 2, 4, 1, 0] and fail.

Without bin_range, get_bins_from_dataset widens (1, 3) to (0, 5): bin
size ceil((3 - 1 + 1) / 5) = 1, the three existing bins 1, 2, 3 are two
short of five, so one bin is added on each side; the left edge 1 - 1 = 0
and the right edge 3 + 1 + 1 = 5. The edges are 0, 1, 2, 3, 4, 5 and the
counts [0, 2, 4, 1, 0].
"""

import numpy as np
import pytest

from digitalmodel.infrastructure.utils.basic_statistics import BasicStatistics

DATASET = [1, 1, 2, 2, 2, 2, 3]
GIVEN_RANGE = (0, 10)
EXPECTED_GIVEN = [2, 5, 0, 0, 0]
EXPECTED = [0, 2, 4, 1, 0]


def test_histogram_with_given_range():
    df = BasicStatistics().get_histograms(DATASET, {"bins": 5, "bin_range": GIVEN_RANGE})
    assert df["frequency"].tolist() == EXPECTED_GIVEN
    assert df["start_value"].tolist() == [0.0, 2.0, 4.0, 6.0, 8.0]
    assert df["end_value"].tolist() == [2.0, 4.0, 6.0, 8.0, 10.0]


def test_histogram_range_from_dataset():
    df = BasicStatistics().get_histograms(DATASET, {"bins": 5})
    assert df["frequency"].tolist() == EXPECTED
    assert df["start_value"].tolist() == [0, 1, 2, 3, 4]
    assert df["end_value"].tolist() == [1, 2, 3, 4, 5]


@pytest.mark.parametrize("dtype", [np.int32, np.int64])
def test_histogram_accepts_numpy_integer_samples(dtype):
    data = np.array(DATASET, dtype=dtype)
    given = BasicStatistics().get_histograms(data, {"bins": 5, "bin_range": GIVEN_RANGE})
    assert given["frequency"].tolist() == EXPECTED_GIVEN
    inferred = BasicStatistics().get_histograms(data, {"bins": 5})
    assert inferred["frequency"].tolist() == EXPECTED


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -float("inf")])
@pytest.mark.parametrize("cfg", [{"bins": 5, "bin_range": (0, 5)}, {"bins": 5}])
def test_histogram_refuses_non_finite_sample(bad, cfg):
    """#6339: numpy.histogram dropped the NaN of [1, 2, nan] and returned
    [0, 1, 1, 0, 0], two counts for three samples. The sample is refused,
    naming its index, as count_cycles refuses it (#5966)."""
    with pytest.raises(ValueError, match="sample 2 is not finite"):
        BasicStatistics().get_histograms([1, 2, bad], cfg)


def test_histogram_counts_sum_to_sample_count():
    """Conservation: every finite sample inside the range is counted once."""
    df = BasicStatistics().get_histograms(DATASET, {"bins": 5, "bin_range": GIVEN_RANGE})
    assert sum(df["frequency"]) == len(DATASET)
