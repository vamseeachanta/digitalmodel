# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Issue 6002: the one-sided FFT spectrum keeps the Nyquist bin of an even record.

A one-sided spectrum of an N-sample record has bins 0..floor(N/2), i.e.
floor(N/2) + 1 rows. For even N the last bin is fs/2 and is not doubled,
because it has no negative-frequency twin (MathWorks ``fft`` documentation,
``P1 = P2(1:L/2+1)``; Oppenheim & Schafer, 3rd ed., Eq. 8.159).
"""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.signal_analysis.core.spectral import (
    SpectralAnalyzer,
)


def _fft(signal, fs=1.0):
    return SpectralAnalyzer(sampling_rate=fs, method="fft").compute_spectrum(
        signal, detrend="none"
    )


@pytest.mark.parametrize("dtype", [np.float64, np.int32, np.int64])
def test_alternating_record_energy_is_at_nyquist(dtype):
    """x[n] = cos(pi n) = (-1)**n, N = 64, fs = 1 Hz.

    X[32] = 64 and every other bin is 0. Mean square is 1, so
    sum(power) * df = 64 * 1/64 = 1.0 with the whole of it at 0.5 Hz,
    and the amplitude at 0.5 Hz is 1.
    """
    n = 64
    signal = ((-1) ** np.arange(n)).astype(dtype)
    spectrum = _fft(signal)

    assert len(spectrum) == n // 2 + 1
    last = spectrum.iloc[-1]
    assert last["frequency"] == pytest.approx(0.5, abs=0, rel=1e-15)
    assert last["magnitude"] == pytest.approx(1.0, rel=1e-12)
    df = 1.0 / n
    assert spectrum["power"].sum() * df == pytest.approx(1.0, rel=1e-12)
    assert spectrum["power"].iloc[:-1].abs().max() < 1e-20


def test_frequencies_ascend_from_zero_to_nyquist():
    """N = 8, fs = 40 Hz gives bins 0, 5, 10, 15, 20 Hz."""
    spectrum = _fft(np.arange(8.0), fs=40.0)
    np.testing.assert_allclose(spectrum["frequency"], [0, 5, 10, 15, 20], rtol=0, atol=0)


def test_odd_record_has_no_nyquist_bin_and_doubles_interior():
    """N = 9, x = cos(2 pi 4 n / 9): highest bin 4 * fs/9 < fs/2, amplitude 1."""
    n = 9
    signal = np.cos(2 * np.pi * 4 * np.arange(n) / n)
    spectrum = _fft(signal, fs=9.0)

    assert len(spectrum) == n // 2 + 1
    assert spectrum["frequency"].iloc[-1] == pytest.approx(4.0)
    assert spectrum["magnitude"].iloc[-1] == pytest.approx(1.0, rel=1e-12)


def test_all_nan_record_keeps_nyquist_row():
    """A fully missing (all-NaN) column propagates NaN; row count is unchanged."""
    spectrum = _fft(pd.Series([np.nan] * 16))
    assert len(spectrum) == 9
    assert spectrum["frequency"].iloc[-1] == pytest.approx(0.5)
    assert spectrum["power"].isna().all()


def test_lowpass_below_nyquist_zeroes_the_nyquist_row():
    """N = fs = 16, x = 2(-1)**n; lowpass at 7 Hz removes the 8 Hz row."""
    analyzer = SpectralAnalyzer(sampling_rate=16)
    spectrum = analyzer.compute_spectrum(2.0 * (-1.0) ** np.arange(16), detrend="none")
    filtered = analyzer.filter_spectrum(spectrum, "lowpass", high_freq=7)

    assert spectrum["power"].iloc[-1] > 0
    assert filtered["power"].iloc[-1] == 0
    assert filtered["fft_complex"].iloc[-1] == 0
