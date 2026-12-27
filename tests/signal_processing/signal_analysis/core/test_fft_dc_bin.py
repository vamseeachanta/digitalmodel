"""One-sided FFT amplitude spectrum must not double the DC bin (#5994).

In a one-sided amplitude spectrum every bin that has a negative-frequency
twin is scaled by 2/N; the DC bin has no twin and is scaled by 1/N, so it
equals the record mean (MathWorks ``fft`` single-sided example,
``P1(2:end-1) = 2*P1(2:end-1)``).
"""

import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.core.spectral import (
    SpectralAnalyzer,
)


def _fft(signal, fs=10.0, detrend="none"):
    return SpectralAnalyzer(sampling_rate=fs, method="fft").compute_spectrum(
        signal, detrend=detrend
    )


def test_constant_record_dc_equals_mean():
    spec = _fft(np.full(64, 3.0))
    assert spec["frequency"].iloc[0] == 0.0
    assert spec["magnitude"].iloc[0] == pytest.approx(3.0)


def test_offset_sine_dc_and_tone_amplitudes():
    n, fs = 256, 10.0
    t = np.arange(n) / fs
    f8 = 8 * fs / n  # exactly on bin 8
    spec = _fft(1.5 + np.sin(2 * np.pi * f8 * t), fs=fs)
    assert spec["magnitude"].iloc[0] == pytest.approx(1.5)
    assert spec["magnitude"].iloc[8] == pytest.approx(1.0)


def test_dc_power_is_half_the_doubled_scaling():
    # power column is the one-sided PSD 2|X|^2/(N fs) for paired bins (#6000);
    # DC is unpaired and gets |X0|^2 / (N fs), consistent with the magnitude.
    n, fs = 64, 10.0
    spec = _fft(np.full(n, 3.0), fs=fs)
    assert spec["power"].iloc[0] == pytest.approx((3.0 * n) ** 2 / (n * fs))


def test_odd_length_and_int32_input():
    sig = np.full(63, 2, dtype=np.int32)
    spec = _fft(sig)
    assert spec["magnitude"].iloc[0] == pytest.approx(2.0)


def test_mean_detrend_still_zero_dc():
    spec = _fft(np.full(64, 3.0), detrend="mean")
    assert spec["magnitude"].iloc[0] == pytest.approx(0.0, abs=1e-12)


def test_nan_input_propagates():
    sig = np.full(64, 3.0)
    sig[5] = np.nan
    spec = _fft(sig)
    assert np.isnan(spec["magnitude"].iloc[0])


def test_window_averaged_fft_dc_equals_mean():
    sa = SpectralAnalyzer(sampling_rate=10.0, method="fft")
    spec = sa.window_averaged_fft(
        np.full(512, 3.0), window_size=64, overlap=0.5, window_function="boxcar"
    )
    assert spec["magnitude"].iloc[0] == pytest.approx(3.0)
    # PSD (#6160): |X0|**2 / (fs * N), not doubled.
    assert spec["power"].iloc[0] == pytest.approx((3.0 * 64) ** 2 / (10.0 * 64))
