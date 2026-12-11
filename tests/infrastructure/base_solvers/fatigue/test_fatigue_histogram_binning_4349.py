"""Stress binning in FatigueAnalysisComponents (digitalmodel issue 4349).

The default bins have lower edges [0, 1, 2] and upper edge 3.
The binned value is the single amplitude sqrt(2) x RMS / 1000, so a target
amplitude A is produced by a constant RMS stress of A x 1000 / sqrt(2).
"""

from math import sqrt

import pandas as pd
import pytest

from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis_components import (
    FatigueAnalysisComponents,
)


def binned(amplitude, bin_range=(0, 3)):
    analysis = FatigueAnalysisComponents(
        {"default": {}, "histogram": {"shear7": {"range": bin_range, "bins": 1}}}
    )
    analysis.shear7_bins = list(range(*bin_range))
    rms = amplitude * 1000 / sqrt(2)
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0.0, 1.0], "RMS Stress": [rms, rms]})]
    return analysis.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5)


@pytest.mark.parametrize(
    ("amplitude", "expected"),
    [
        (0.0, [0, 0, 0]),  # sampled zero stays empty
        (0.5, [1, 0, 0]),
        (1.0, [0, 1, 0]),  # lower edge belongs to [1, 2)
        (1.5, [0, 1, 0]),
        (2.0, [0, 0, 1]),  # lower edge of the top bin
        (2.5, [0, 0, 1]),  # top bin is reachable
        (3.0, [0, 0, 1]),  # top bin is closed at the range upper edge
    ],
)
def test_each_amplitude_lands_in_one_bin(amplitude, expected):
    assert binned(amplitude) == expected


@pytest.mark.parametrize("amplitude", [3.5, float("nan"), float("inf"), -0.5])
def test_amplitude_outside_bins_is_rejected(amplitude):
    with pytest.raises(ValueError, match="histogram bin edges"):
        binned(amplitude)


def test_negative_amplitude_inside_configured_range_is_rejected():
    with pytest.raises(ValueError, match="nonnegative"):
        binned(-1, bin_range=(-1, 3))


def test_positive_amplitude_with_negative_lower_edge_is_counted():
    assert binned(0.5, bin_range=(-1, 3)) == [0, 1, 0, 0]


@pytest.mark.parametrize("amplitude", [2, 0])
def test_nonempty_result_requires_at_least_one_bin(amplitude):
    with pytest.raises(ValueError, match="at least two bin edges"):
        binned(amplitude, bin_range=(2, 2))


def test_empty_shear7_result_keeps_zero_counts():
    analysis = FatigueAnalysisComponents(
        {"default": {}, "histogram": {"shear7": {"range": [0, 3], "bins": 1}}}
    )
    analysis.shear7_bins = [0, 1, 2]
    analysis.viv_plt_df_array = [pd.DataFrame()]
    assert analysis.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5) == [0, 0, 0]
