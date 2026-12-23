"""FFT power is a one-sided PSD that obeys Parseval at any sampling rate (#6000).

Hand values: x = 2 sin(2 pi k0 n / N) with N = 1024 and k0 = 40 gives
|X[k0]| = A N / 2 = 1024. The one-sided density 2 |X|^2 / (N fs) is
2 * 1024^2 / (1024 * 100) = 20.48 m^2/Hz at fs = 100 Hz, and
sum(psd) * df = 20.48 * 100 / 1024 = 2.0 m^2 = A^2 / 2 (the mean square).
Sources: Parseval's theorem for the DFT (Oppenheim & Schafer, Discrete-Time
Signal Processing, 3rd ed., Eq. 8.159); scipy.signal.periodogram with
scaling='density', which this class uses for its periodogram method.
"""

import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.core.spectral import (
    SpectralAnalyzer,
)

N = 1024
K0 = 40


def _sine(amplitude=2.0, dtype=float):
    return (amplitude * np.sin(2 * np.pi * K0 * np.arange(N) / N)).astype(dtype)


@pytest.mark.parametrize("fs", [1.0, 100.0, 256.0, np.int32(100), 100])
def test_fft_power_parseval_independent_of_fs(fs):
    spectrum = SpectralAnalyzer(sampling_rate=fs).compute_spectrum(
        _sine(), detrend="none"
    )
    df = float(fs) / N
    assert spectrum["power"].sum() * df == pytest.approx(2.0, rel=1e-12)
    assert spectrum["power"].iloc[K0] == pytest.approx(
        2 * 1024**2 / (N * float(fs)), rel=1e-12
    )


def test_compute_psd_fft_matches_periodogram_density():
    signal = _sine()
    analyzer = SpectralAnalyzer(sampling_rate=100.0)
    fft_psd = analyzer.compute_psd(signal, method="fft", detrend="none")
    per_psd = analyzer.compute_psd(signal, method="periodogram", window="boxcar")
    assert fft_psd["psd"].iloc[K0] == pytest.approx(20.48, rel=1e-12)
    # Same bins up to (not including) the even-length Nyquist bin.
    np.testing.assert_allclose(
        fft_psd["psd"].to_numpy(),
        per_psd["psd"].to_numpy()[: N // 2],
        rtol=0,
        atol=1e-9,
    )


def test_dc_bin_not_doubled_parseval_with_offset():
    """Mean 3, sine A=2: mean square = 9 + 2 = 11; DC is not mirrored."""
    signal = _sine() + 3.0
    fs = 50.0
    spectrum = SpectralAnalyzer(sampling_rate=fs).compute_spectrum(
        signal, detrend="none"
    )
    assert spectrum["power"].sum() * fs / N == pytest.approx(11.0, rel=1e-12)
    assert spectrum["power"].iloc[0] == pytest.approx(9.0 * N / fs, rel=1e-12)


def test_int32_signal_and_large_int32_fs_do_not_overflow():
    """N * fs = 1024 * 4_194_304 = 2**32 overflows int32 arithmetic."""
    fs = np.int32(4_194_304)
    spectrum = SpectralAnalyzer(sampling_rate=fs).compute_spectrum(
        _sine(amplitude=1000, dtype=np.int32), detrend="none"
    )
    assert np.all(np.isfinite(spectrum["power"]))
    assert np.all(spectrum["power"] >= 0)
    expected_ms = np.mean(_sine(amplitude=1000, dtype=np.int32).astype(float) ** 2)
    assert spectrum["power"].sum() * float(fs) / N == pytest.approx(
        expected_ms, rel=1e-12
    )


def test_nan_sample_propagates_not_silently_finite():
    signal = _sine()
    signal[10] = np.nan
    spectrum = SpectralAnalyzer(sampling_rate=100.0).compute_spectrum(
        signal, detrend="none"
    )
    assert np.isnan(spectrum["power"]).all()
