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


def _peaks(power):
    import pandas as pd
    spectrum = pd.DataFrame({"frequency": np.arange(len(power), dtype=float),
                             "power": power})
    peaks = SpectralAnalyzer(sampling_rate=8).find_peaks(spectrum)
    return sorted(peaks["frequency"].tolist())


@pytest.mark.parametrize("power", [
    [0.0] * 5, [2.0] * 5, np.zeros(129), np.full(129, 4.0),
    np.array([3] * 7, dtype=np.int32),
])
def test_flat_spectrum_has_no_peak(power):
    # Every bin equals its neighbours, so no bin exceeds one.
    assert _peaks(power) == []


@pytest.mark.parametrize("power, expected", [
    ([5, 5, 1, 2, 1], [3]),      # edge plateau at bins 0-1: not a peak
    ([1, 2, 1, 5, 5], [1]),      # edge plateau at the end
    ([5, 4, 1, 2, 1], [0, 3]),   # bin 0 above its neighbour
    ([1, 2, 1, 4, 5], [1, 4]),   # last bin above its neighbour
    ([0], []), ([3], []),        # one bin has no neighbour to exceed
    ([2, 1], [0]), ([1, 1], []),
])
def test_endpoint_peak_needs_strictly_higher_power(power, expected):
    assert _peaks(np.array(power, dtype=float)) == expected


@pytest.mark.parametrize("column", ["frequency", "magnitude"])
@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1j, "bad",
])
def test_single_bin_still_validates_spectrum_columns(column, bad):
    import pandas as pd
    spectrum = pd.DataFrame({"frequency": [0], "power": [0], "magnitude": [0]})
    spectrum[column] = pd.Series([bad], dtype=object)
    with pytest.raises(ValueError, match=column):
        SpectralAnalyzer().find_peaks(spectrum)


def test_endpoint_peak_respects_threshold():
    import pandas as pd
    spectrum = pd.DataFrame({"frequency": [0.0, 1.0, 2.0], "power": [3.0, 1.0, 2.0]})
    analyzer = SpectralAnalyzer(sampling_rate=4)
    assert analyzer.find_peaks(spectrum, threshold=3.0)["frequency"].tolist() == [0.0]
    assert analyzer.find_peaks(spectrum, threshold=3.0 + 1e-7).empty


@pytest.mark.parametrize("value, method", [
    (0.0, "fft"), (0.0, "welch"), (4.0, "welch"), (250.0, "welch"),
])
def test_constant_record_has_no_peak(value, method):
    analyzer = SpectralAnalyzer(sampling_rate=64, method=method)
    spectrum = analyzer.compute_spectrum(np.full(256, value))
    assert analyzer.find_peaks(spectrum).empty


@pytest.mark.parametrize("value", [4.0, 250.0])
def test_constant_record_detrend_residue_stays_at_roundoff(value):
    # Linear detrend of 256 equal values may leave a DC residue of order
    # 1e-16 x value (8.9e-16 for 4.0 on the CI runners). It is the
    # record's only nonzero bin, so it is a strict maximum; the check is
    # that the residue is roundoff, not a real level.
    analyzer = SpectralAnalyzer(sampling_rate=64, method="fft")
    peaks = analyzer.find_peaks(analyzer.compute_spectrum(np.full(256, value)))
    assert len(peaks) <= 1
    assert (peaks["magnitude"] < 1e-12).all()
