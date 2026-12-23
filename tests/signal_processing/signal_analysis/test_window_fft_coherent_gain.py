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


def test_hann_peak_power_matches_boxcar():
    """Power carries the squared coherent-gain correction, so the tonal
    peak power equals the rectangular-window value 2|X|^2/N = N*A^2/2 = 512."""
    analyzer = SpectralAnalyzer(sampling_rate=FS)
    hann = analyzer.window_averaged_fft(_tone(), window_size=WINDOW)
    boxcar = analyzer.window_averaged_fft(
        _tone(), window_size=WINDOW, window_function="boxcar"
    )
    assert boxcar.power.iloc[BIN] == pytest.approx(512, rel=0, abs=1e-9)
    assert hann.power.iloc[BIN] == pytest.approx(512, rel=0, abs=1e-9)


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
