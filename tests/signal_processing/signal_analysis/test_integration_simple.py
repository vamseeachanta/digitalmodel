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
