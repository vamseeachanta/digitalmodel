"""Basic integration of the signal_analysis package, with hand values.

The earlier version imported ``digitalmodel.signal_analysis``, a package that
does not exist, caught the ImportError and returned False. pytest passes a
test that returns a value, so it passed without running any code.

Hand values:
- Rainflow, ASTM E1049-85 example series [-2, 1, -3, 5, -1, 3, -4, 4, -2]:
  seven rows, ranges 3, 4, 4, 6, 8, 8, 9 (the two range-8 halves have means
  1 and 0, so they are separate rows), counts 0.5 each except one full
  range-4 cycle, summing to 4 cycles; largest range 9, smallest 3 (counts
  as quoted in iamlikeme/rainflow issue 4).
- Spectrum of 3 sin(2 pi 5 t) + sin(2 pi 12 t), fs = 100 Hz, N = 1000: the
  bin width is 0.1 Hz and both tones are bin-centred, so the two largest
  peaks are 5 Hz then 12 Hz.
- Linear detrend of 2 + 3 t leaves zero to roundoff.
"""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.signal_analysis import (
    RainflowCounter,
    SpectralAnalyzer,
    TimeSeriesProcessor,
)

ASTM = np.array([-2, 1, -3, 5, -1, 3, -4, 4, -2], dtype=float)


def test_rainflow_statistics_on_the_astm_example():
    counter = RainflowCounter()
    cycles = counter.count_cycles(ASTM)
    assert sorted(cycles["range"].tolist()) == [3.0, 4.0, 4.0, 6.0, 8.0, 8.0, 9.0]
    stats = counter.get_statistics(cycles)
    assert stats["total_cycles"] == pytest.approx(4.0, abs=0)
    assert stats["max_range"] == 9.0
    assert stats["min_range"] == 3.0


def test_spectrum_peaks_of_two_bin_centred_tones():
    fs = 100.0
    t = np.arange(1000) / fs
    analyzer = SpectralAnalyzer(sampling_rate=fs)
    spectrum = analyzer.compute_spectrum(3 * np.sin(2 * np.pi * 5 * t) + np.sin(2 * np.pi * 12 * t))
    assert spectrum["frequency"].iloc[1] - spectrum["frequency"].iloc[0] == pytest.approx(0.1, rel=1e-12)
    peaks = analyzer.find_peaks(spectrum, n_peaks=2)
    assert peaks["frequency"].tolist() == pytest.approx([5.0, 12.0], rel=1e-12)


def test_linear_detrend_removes_a_line():
    t = np.linspace(0.0, 10.0, 101)
    detrended = TimeSeriesProcessor().detrend(2.0 + 3.0 * t, method="linear")
    assert np.max(np.abs(detrended)) == pytest.approx(0.0, abs=1e-9)


def test_int16_statistics_promote_before_squaring():
    stats = TimeSeriesProcessor().calculate_statistics(np.array([-1000, 1000] * 32, dtype=np.int16))
    assert stats["energy"] == 64 * 1000**2
    assert stats["rms"] == 1000
    assert stats["crest_factor"] == 1


@pytest.mark.parametrize("samples", [
    pytest.param(np.ma.masked_equal(np.array([-200, 0, 200, 0] * 16, dtype=np.int16), 0),
                 id="partial-mask"),
    pytest.param(np.ma.array([-200, 200] * 32, dtype=np.int16, mask=True),
                 id="full-mask"),
])
def test_statistics_refuse_masked_integer_readings(samples):
    with pytest.raises(ValueError, match="signal"):
        TimeSeriesProcessor().calculate_statistics(samples)


@pytest.mark.parametrize("samples", [
    [1, True], [1, np.bool_(False)], [1, None], [1, np.inf], [1, 2j],
    [1, "bad"], [1, np.timedelta64(1, "s")], np.array(["NaT"], dtype="datetime64[D]"),
    pd.Series([np.nan, np.nan]), [], [[1, 2], [3, 4]],
])
def test_statistics_require_one_complete_real_signal(samples):
    with pytest.raises(ValueError, match="signal"):
        TimeSeriesProcessor().calculate_statistics(samples)


def test_statistics_accept_unmasked_int32_readings():
    samples = np.ma.array([-50000, 50000], dtype=np.int32, mask=False)
    stats = TimeSeriesProcessor().calculate_statistics(samples)
    assert stats["rms"] == 50000
    assert stats["energy"] == 2 * 50000**2
    assert stats["crest_factor"] == 1


@pytest.mark.parametrize("sign", [-1, 1])
def test_one_sided_fft_refuses_complex_signal(sign):
    samples = np.exp(sign * 2j * np.pi * 5 * np.arange(64) / 64)
    assert np.mean(abs(samples)**2) == pytest.approx(1)
    with pytest.raises(TypeError, match="real"):
        SpectralAnalyzer(sampling_rate=64).compute_spectrum(samples, detrend="none")


def test_masked_sensor_data_cannot_enter_fft():
    samples = np.ma.masked_equal([0, 1, 1000, 0] * 16, 1000)
    with pytest.raises(TypeError, match="mask"):
        SpectralAnalyzer(sampling_rate=64).compute_spectrum(samples, detrend="none")


def test_constant_load_has_no_weighted_cycle_means():
    counter = RainflowCounter()
    counter.count_cycles([5] * 64)
    stats = counter.get_statistics()
    assert stats["total_cycles"] == stats["unique_cycles"] == 0
    assert np.isnan(stats["weighted_mean_range"])
    assert np.isnan(stats["weighted_mean_mean"])


def test_int16_nyquist_power_and_rainflow_counts():
    samples = np.array([-1000, 1000] * 32, dtype=np.int16)
    stats = TimeSeriesProcessor().calculate_statistics(samples)
    spectrum = SpectralAnalyzer(sampling_rate=128).compute_spectrum(samples, detrend="none")

    # All mean square is in the unpaired 64 Hz bin, with a bin width of 2 Hz.
    assert isinstance(spectrum, pd.DataFrame)
    assert spectrum["frequency"].iloc[-1] == 64
    assert spectrum["power"].iloc[-1] == pytest.approx(1000**2 / 2)
    assert spectrum["power"].sum() * 2 == pytest.approx(stats["rms"] ** 2)

    # Each of the 63 transitions contributes a half cycle of range 2000.
    cycles = RainflowCounter().count_cycles(samples)
    expected = pd.DataFrame({"range": [2000.0], "mean": [0.0], "count": [31.5]})
    pd.testing.assert_frame_equal(cycles[expected.columns], expected)
