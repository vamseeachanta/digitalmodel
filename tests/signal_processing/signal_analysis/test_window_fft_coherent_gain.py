# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Window-averaged FFT amplitude must not depend on the window (issue 6003).

Reference: Harris, "On the use of windows for harmonic analysis with the
DFT", Proc. IEEE 66(1), 1978, Table I: coherent gain 0.50 for Hann and 1.00
for rectangular. Closed form: the periodic Hann window
0.5 - 0.5*cos(2*pi*n/N) has mean exactly 0.5, because the cosine sums to zero
over a whole period. For a bin-centred tone of amplitude A,
|X_k| = A*sum(w)/2, so the amplitude is 2*|X_k|/sum(w).

Synthetic controls: A = 2.0 m, 10 cycles per 256-sample window, N = 4096,
fs = 100 Hz, so the tone sits on bin 10 at 10*100/256 = 3.90625 Hz.
Tolerance 1e-9 absolute is FFT roundoff for these noise-free blocks.
"""

import numpy as np
import pytest
import scipy.signal

from digitalmodel.signal_processing.signal_analysis.core.spectral import (
    SpectralAnalyzer,
)

WINDOW = 256
FS = 100.0
AMPLITUDE = 2.0
BIN = 10


def _tone(dtype=float):
    n = np.arange(4096)
    return (AMPLITUDE * np.sin(2 * np.pi * BIN * n / WINDOW)).astype(dtype)


@pytest.mark.parametrize("window_function", ["hann", "boxcar", "hamming"])
def test_tone_amplitude_independent_of_window(window_function):
    spectrum = SpectralAnalyzer(sampling_rate=FS).window_averaged_fft(
        _tone(), window_size=WINDOW, window_function=window_function
    )
    peak = spectrum.iloc[BIN]
    assert peak.frequency == pytest.approx(3.90625, rel=0, abs=1e-12)
    assert peak.magnitude == pytest.approx(AMPLITUDE, rel=0, abs=1e-9)
    assert spectrum.magnitude.idxmax() == BIN


def test_peak_power_is_one_sided_psd():
    """Power is the one-sided PSD 2|X|^2/(fs*sum(w^2)) per Hz (#6160), so it
    carries the window's noise bandwidth, not the coherent-gain correction.
    Boxcar: |X| = N*A/2 = 256, sum(w^2) = 256, power 2*256**2/(100*256) = 5.12.
    Hann: |X| = sum(w)*A/2 = 128, sum(w^2) = 3N/8 = 96,
    power 2*128**2/(100*96) = 3.41333."""
    analyzer = SpectralAnalyzer(sampling_rate=FS)
    hann = analyzer.window_averaged_fft(_tone(), window_size=WINDOW)
    boxcar = analyzer.window_averaged_fft(
        _tone(), window_size=WINDOW, window_function="boxcar"
    )
    assert boxcar.power.iloc[BIN] == pytest.approx(5.12, rel=0, abs=1e-9)
    assert hann.power.iloc[BIN] == pytest.approx(
        2 * 128**2 / (FS * 96), rel=0, abs=1e-9
    )


def test_numpy_integer_inputs():
    """int32 samples and a NumPy int32 window size give the float result."""
    analyzer = SpectralAnalyzer(sampling_rate=FS)
    signal = np.round(1000 * _tone()).astype(np.int32)
    spectrum = analyzer.window_averaged_fft(signal, window_size=np.int32(WINDOW))
    expected = analyzer.window_averaged_fft(
        signal.astype(float), window_size=WINDOW
    )
    np.testing.assert_allclose(spectrum.magnitude, expected.magnitude, rtol=1e-12)
    assert spectrum.magnitude.iloc[BIN] == pytest.approx(2000, rel=1e-4)


def test_nan_sample_propagates():
    """A NaN sample is not silently dropped: every bin of the spectrum is NaN."""
    signal = _tone()
    signal[100] = np.nan
    spectrum = SpectralAnalyzer(sampling_rate=FS).window_averaged_fft(
        signal, window_size=WINDOW
    )
    assert spectrum.magnitude.isna().all()
    assert spectrum.frequency.notna().all()


@pytest.mark.parametrize("window_function", ["hann", "boxcar", "hamming"])
@pytest.mark.parametrize("dtype", [float, np.int32])
def test_constant_input_dc_not_doubled(window_function, dtype):
    """DC has no negative-frequency partner, so its one-sided factor is 1.

    Hann: X[0] = sum(w) = 128, gain 0.5, so magnitude = 128/(256*0.5) = 1.
    Boxcar: X[0] = 256, gain 1, so magnitude 256/256 = 1. Power is the PSD
    sum(w)**2/(fs*sum(w^2)) (#6160): Hann 128**2/(100*96) = 1.70667, boxcar
    256**2/(100*256) = 2.56.
    """
    spectrum = SpectralAnalyzer(sampling_rate=FS).window_averaged_fft(
        np.ones(WINDOW, dtype=dtype), window_size=WINDOW,
        window_function=window_function,
    )
    dc = spectrum.iloc[0]
    assert dc.frequency == 0
    assert dc.magnitude == pytest.approx(1.0, rel=0, abs=1e-12)
    window = scipy.signal.get_window(window_function, WINDOW)
    expected_power = window.sum() ** 2 / (FS * np.sum(window**2))
    assert dc.power == pytest.approx(expected_power, rel=0, abs=1e-9)


def test_offset_tone_keeps_amplitude_and_dc():
    """A constant offset of 3 on the bin-centred tone reads 3 at DC and 2 at bin 10."""
    spectrum = SpectralAnalyzer(sampling_rate=FS).window_averaged_fft(
        3.0 + _tone(), window_size=WINDOW
    )
    assert spectrum.magnitude.iloc[0] == pytest.approx(3.0, rel=0, abs=1e-9)
    assert spectrum.magnitude.iloc[BIN] == pytest.approx(AMPLITUDE, rel=0, abs=1e-9)


def test_half_bin_tone_keeps_hann_scalloping_loss():
    """The gain correction does not remove scalloping loss.

    A tone at bin 10.5 (4.1015625 Hz) falls between bins 10 and 11. Hann's
    response half a bin off centre is sinc(0.5)/(1 - 0.5**2) = 8/(3*pi)
    = 0.848826, i.e. -1.42 dB (Harris 1978, Table I). The peak is therefore
    2*0.848826 = 1.69765, not 2. Tolerance 1e-3 covers the finite-N and
    negative-image leakage terms that the continuous formula ignores.
    """
    n = np.arange(4096)
    signal = AMPLITUDE * np.sin(2 * np.pi * 10.5 * n / WINDOW)
    spectrum = SpectralAnalyzer(sampling_rate=FS).window_averaged_fft(
        signal, window_size=WINDOW
    )
    assert spectrum.magnitude.idxmax() in (10, 11)
    assert spectrum.magnitude.max() == pytest.approx(
        AMPLITUDE * 8 / (3 * np.pi), rel=0, abs=1e-3
    )


def test_all_nan_signal_returns_nan_spectrum():
    """A fully missing column (all NaN) gives NaN magnitudes, not an error."""
    spectrum = SpectralAnalyzer(sampling_rate=FS).window_averaged_fft(
        np.full(1024, np.nan), window_size=WINDOW
    )
    assert spectrum.magnitude.isna().all()
    assert spectrum.power.isna().all()
    assert len(spectrum) == WINDOW // 2 + 1


def test_empty_signal_raises():
    with pytest.raises(ValueError, match="too short"):
        SpectralAnalyzer(sampling_rate=FS).window_averaged_fft(
            np.array([]), window_size=WINDOW
        )
