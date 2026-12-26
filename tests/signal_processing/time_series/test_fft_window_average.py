# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Window averaging in the legacy ``TimeSeriesComponents.fft_window_analysis``.

Issue 6004: K window spectra were summed and divided by K + 1.
Source: Welch, IEEE Trans. Audio Electroacoust. AU-15 (1967), 70-73; the
average of K segment periodograms divides by K.

Hand values: x[n] = 2 sin(2 pi 10 n / 256), 256-sample windows at
dt = 0.01 s. Bin 10 sits at 10 / (256 * 0.01) = 3.90625 Hz.
The sine completes whole cycles per window, so each window gives
|X[10]| = A N / 2 = 2 * 256 / 2 = 256 and |X[10]|^2 = 65536.
"""

import numpy as np
import pytest

from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)

DT = 0.01
WINDOW = 256
PEAK_FREQ = 10 / (WINDOW * DT)


def _cfg(window=WINDOW):
    return {
        "fft": {
            "time_step": DT,
            "filter": {"band_pass": {"flag": False}},
            "window": {"size": window, "moving_average": {"flag": False}},
            "peaks": {"flag": False},
        }
    }


def _signal(n):
    return 2.0 * np.sin(2 * np.pi * 10 * np.arange(n) / WINDOW)


def _peak(spectrum):
    row = spectrum.loc[np.isclose(spectrum.fft_freq, PEAK_FREQ)]
    return np.abs(row["fft"].iloc[0]), row["power"].iloc[0]


@pytest.mark.parametrize("n_samples", [1024, 384, 1100])
def test_average_of_k_windows_divides_by_k(n_samples):
    """4 windows (1024), 1 window (384) and 4 windows with a 76-sample tail."""
    obj = TimeSeriesComponents(_cfg())
    spectrum = obj.fft_window_analysis(None, _signal(n_samples), DT)
    amplitude, power = _peak(spectrum)
    assert amplitude == pytest.approx(256, rel=1e-12)
    assert power == pytest.approx(65536, rel=1e-12)


def test_numpy_int32_window_size():
    obj = TimeSeriesComponents(_cfg(np.int32(WINDOW)))
    spectrum = obj.fft_window_analysis(None, _signal(1024), DT)
    amplitude, _ = _peak(spectrum)
    assert amplitude == pytest.approx(256, rel=1e-12)


def test_nan_sample_does_not_raise_and_propagates():
    """A NaN in one window makes every bin NaN; the routine fills NaN with 0."""
    signal = _signal(1024)
    signal[5] = np.nan
    obj = TimeSeriesComponents(_cfg())
    spectrum = obj.fft_window_analysis(None, signal, DT)
    assert spectrum["power"].eq(0).all()


def test_signal_shorter_than_one_and_a_half_windows_raises():
    obj = TimeSeriesComponents(_cfg())
    with pytest.raises(Exception, match="No FFT Analysis performed"):
        obj.fft_window_analysis(None, _signal(300), DT)
