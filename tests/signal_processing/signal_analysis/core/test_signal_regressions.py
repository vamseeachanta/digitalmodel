"""Synthetic integer, Fourier and cycle-counting reference cases."""

import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.core import (
    RainflowCounter, SpectralAnalyzer, TimeSeriesProcessor,
)


def test_integer_energy():
    stats = TimeSeriesProcessor().calculate_statistics(np.array([-1000, 1000], dtype=np.int16))
    assert (stats["rms"], stats["energy"], stats["crest_factor"]) == (1000, 2000000, 1)


def test_peak_uses_one_sided_amplitude():
    analyzer = SpectralAnalyzer(sampling_rate=64)
    spectrum = analyzer.compute_spectrum([0, 2, 0, -2] * 16, detrend="none")
    peak = analyzer.find_peaks(spectrum).iloc[0]
    assert peak.frequency == 16
    assert peak.magnitude == pytest.approx(2)


@pytest.mark.parametrize("kind, low, high", [
    ("lowpass", None, np.nan), ("highpass", -1, None),
    ("bandstop", 17, 15), ("bandpass", 17, 15),
])
def test_invalid_cutoffs(kind, low, high):
    analyzer = SpectralAnalyzer(sampling_rate=64)
    spectrum = analyzer.compute_spectrum([0, 2, 0, -2] * 16, detrend="none")
    with pytest.raises(ValueError):
        analyzer.filter_spectrum(spectrum, kind, low, high)


def test_fft_time_grid_preserves_duration():
    # SciPy resample preserves a full period of 10/8 s across six output bins.
    x = np.cos(2*np.pi*np.arange(10)/10)
    y, t = TimeSeriesProcessor().resample(x, 8, 5, method="fft")
    np.testing.assert_allclose(t, np.arange(6)*10/48)
    assert y[-1] == pytest.approx(.5)


def test_integer_gaussian_impulse():
    y = TimeSeriesProcessor().smooth([0]*5 + [1] + [0]*5, method="gaussian")
    assert y[5] == pytest.approx(1 / np.exp(-np.arange(-4, 5)**2 / 2).sum())


def test_integer_outlier_midpoint():
    y = TimeSeriesProcessor().remove_outliers([1]*5 + [100] + [2]*5)
    assert y[5] == 1.5


@pytest.mark.parametrize("rates", [(4, 0), (4, -1), (4, True), (True, 4), (np.inf, 4)])
def test_invalid_rates(rates):
    with pytest.raises((ValueError, TypeError)):
        TimeSeriesProcessor().resample([0, 1, 2, 3], *rates)


@pytest.mark.parametrize("x", [[], [3, 3, 3]])
def test_zero_cycle_statistics(x):
    counter = RainflowCounter()
    counter.count_cycles(x)
    stats = counter.get_statistics()
    assert stats["total_cycles"] == stats["unique_cycles"] == 0
    assert np.isnan(stats["weighted_mean_range"]) and np.isnan(stats["weighted_mean_mean"])
