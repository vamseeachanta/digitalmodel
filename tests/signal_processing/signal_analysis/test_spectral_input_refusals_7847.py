# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Spectral inputs that used to be accepted silently (#7847)."""

import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.core import SpectralAnalyzer

FS = 64.0
T = np.arange(64) / FS
# DC 1.5, 2.0 sine at 5 Hz, 0.5 cosine at 12 Hz: every tone on a bin.
SIGNAL = 1.5 + 2.0 * np.sin(2 * np.pi * 5 * T) + 0.5 * np.cos(2 * np.pi * 12 * T)


def test_explicit_zero_rate_is_refused_not_replaced_by_constructor_rate():
    # Before #7847, `sampling_rate or self.sampling_rate` took 0 as "not
    # given" and labelled 64 Hz data on a 100 Hz axis (Nyquist 50 Hz).
    analyzer = SpectralAnalyzer(sampling_rate=100.0)
    for method in ("fft", "welch", "periodogram"):
        analyzer.method = method
        with pytest.raises(ValueError):
            analyzer.compute_spectrum(SIGNAL, sampling_rate=0)


def test_constructor_rate_still_used_when_no_rate_is_given():
    spectrum = SpectralAnalyzer(sampling_rate=FS).compute_spectrum(SIGNAL, detrend="none")
    assert spectrum["frequency"].iloc[-1] == 32.0


def test_unknown_detrend_is_refused():
    # Before #7847 any other string meant "no detrend" without a message.
    with pytest.raises(ValueError, match="detrend"):
        SpectralAnalyzer(sampling_rate=FS).compute_spectrum(SIGNAL, detrend="lin")


@pytest.mark.parametrize("detrend", ["none", "mean", "linear"])
def test_known_detrend_values_still_accepted(detrend):
    spectrum = SpectralAnalyzer(sampling_rate=FS).compute_spectrum(SIGNAL, detrend=detrend)
    # The 5 Hz tone amplitude: |X_k| * 2 / N = 2.0 without detrending.
    if detrend == "none":
        assert spectrum["magnitude"].iloc[5] == pytest.approx(2.0, rel=1e-12)
        assert spectrum["magnitude"].iloc[0] == pytest.approx(1.5, rel=1e-12)


def test_window_averaged_fft_refuses_explicit_zero_rate():
    analyzer = SpectralAnalyzer(sampling_rate=100.0)
    with pytest.raises(ValueError):
        analyzer.window_averaged_fft(SIGNAL, window_size=32, sampling_rate=0)
