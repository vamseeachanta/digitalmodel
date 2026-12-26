"""FFT power is a one-sided PSD that obeys Parseval at any sampling rate (#6000).

Hand values: x = 2 sin(2 pi k0 n / N) with N = 1024 and k0 = 40 gives
|X[k0]| = A N / 2 = 1024. The one-sided density 2 |X|^2 / (N fs) is
2 * 1024^2 / (1024 * 100) = 20.48 m^2/Hz at fs = 100 Hz, and
sum(psd) * df = 20.48 * 100 / 1024 = 2.0 m^2 = A^2 / 2 (the mean square).
For even N the Nyquist bin k = N/2 is unpaired, so like DC it is not
doubled: |X[N/2]|^2 / (N fs). x = [1, -1, 1, -1] at fs = 4 has X = [0, 0, 4, 0]
and density 4^2 / (4 * 4) = 1 per Hz at +2 Hz; times df = 1 Hz it is 1, the
whole mean square. The area is that of the processed (detrended) real signal.
Sources: Parseval's (Rayleigh energy) theorem for the DFT, J. O. Smith,
Mathematics of the DFT, https://www.dsprelated.com/freebooks/mdft/
Rayleigh_Energy_Theorem_Parseval_s.html; scipy.signal.periodogram with
scaling='density', which this class uses for its periodogram method and
which keeps both the DC and Nyquist endpoints once.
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
    # Full arrays, Nyquist row included: 0, 100/1024, ..., 50 Hz (513 rows).
    # The periodogram detrends by the mean; the zero-mean sine makes that
    # equal to detrend="none" here.
    assert len(fft_psd) == len(per_psd) == N // 2 + 1
    np.testing.assert_allclose(
        fft_psd["frequency"].to_numpy(), per_psd["frequency"].to_numpy(),
        rtol=0, atol=1e-12,
    )
    np.testing.assert_allclose(
        fft_psd["psd"].to_numpy(), per_psd["psd"].to_numpy(), rtol=0, atol=1e-9
    )


def test_alternating_signal_keeps_nyquist_power_once():
    """x = [1, -1, 1, -1], fs = 4: X = [0, 0, 4, 0], PSD [0, 0, 1] at 0, 1, 2 Hz."""
    x = [1.0, -1.0, 1.0, -1.0]
    analyzer = SpectralAnalyzer(sampling_rate=4)
    fft_psd = analyzer.compute_psd(x, method="fft", detrend="none")
    per_psd = analyzer.compute_psd(x, method="periodogram", window="boxcar")
    assert fft_psd["frequency"].tolist() == [0.0, 1.0, 2.0]
    assert fft_psd["psd"].to_numpy() == pytest.approx([0, 0, 1], rel=0, abs=1e-12)
    assert per_psd["psd"].to_numpy() == pytest.approx([0, 0, 1], rel=0, abs=1e-12)
    assert fft_psd["psd"].sum() * 4 / len(x) == pytest.approx(1.0, rel=1e-12)
    # The legacy alias "power" carries the same values.
    assert fft_psd["power"].tolist() == fft_psd["psd"].tolist()


@pytest.mark.parametrize("n", [15, 16])
def test_parseval_odd_and_even_length_white_noise(n):
    """Any real x: sum(psd) * fs / N equals mean(x**2) for odd and even N."""
    x = np.random.default_rng(6000).standard_normal(n)
    fs = 10.0
    spectrum = SpectralAnalyzer(sampling_rate=fs).compute_spectrum(
        x, detrend="none"
    )
    assert len(spectrum) == n // 2 + 1
    assert spectrum["frequency"].iloc[-1] == pytest.approx(
        fs * (n // 2) / n, rel=1e-15
    )
    assert spectrum["power"].sum() * fs / n == pytest.approx(
        np.mean(x**2), rel=1e-12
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


def test_fully_nan_signal_gives_all_nan_power():
    spectrum = SpectralAnalyzer(sampling_rate=4.0).compute_spectrum(
        np.full(8, np.nan), detrend="none"
    )
    assert len(spectrum) == 5
    assert np.isnan(spectrum["power"]).all()


@pytest.mark.parametrize("fs", [16, np.int32(16), 16.0])
def test_nyquist_magnitude_is_signal_amplitude_not_doubled(fs):
    """x[j] = 2 * (-1)**j, N = 16: X[8] = 32 is unpaired, amplitude 32/16 = 2.

    The paired-bin factor 2/N would report 4; like DC (#5994), it gets 1/N.
    """
    spectrum = SpectralAnalyzer(sampling_rate=fs).compute_spectrum(
        [2.0, -2.0] * 8, detrend="none"
    )
    assert spectrum["magnitude"].iloc[-1] == pytest.approx(2.0, rel=1e-12)
    assert spectrum["magnitude"].iloc[:-1].abs().max() < 1e-12


def test_odd_length_last_bin_keeps_paired_magnitude():
    """N = 15, x = 2 cos(2 pi 7 j / 15): |X[7]| = 15, 2/N * 15 = 2."""
    j = np.arange(15)
    spectrum = SpectralAnalyzer(sampling_rate=15).compute_spectrum(
        2.0 * np.cos(2 * np.pi * 7 * j / 15), detrend="none"
    )
    assert len(spectrum) == 8
    assert spectrum["magnitude"].iloc[-1] == pytest.approx(2.0, rel=1e-12)


def test_rejected_nyquist_row_clears_psd_column():
    """x = [1, -1, 1, -1], fs = 4: psd = [0, 0, 1]; a 1 Hz low-pass leaves 0.

    psd is a copy of power, so the filter must clear both under one mask.
    """
    analyzer = SpectralAnalyzer(sampling_rate=4)
    psd = analyzer.compute_psd([1.0, -1.0, 1.0, -1.0], method="fft", detrend="none")
    filtered = analyzer.filter_spectrum(psd, "lowpass", high_freq=1)
    assert filtered["power"].tolist() == [0.0, 0.0, 0.0]
    assert filtered["psd"].tolist() == filtered["power"].tolist()
    assert psd["psd"].iloc[-1] == pytest.approx(1.0, rel=1e-12)


def test_filter_without_psd_column_still_works():
    """A spectrum without a psd column must not gain one when filtered."""
    analyzer = SpectralAnalyzer(sampling_rate=4)
    spectrum = analyzer.compute_spectrum([1.0, -1.0, 1.0, -1.0], detrend="none")
    filtered = analyzer.filter_spectrum(spectrum, "lowpass", high_freq=1)
    assert "psd" not in filtered.columns
    assert filtered["power"].tolist() == [0.0, 0.0, 0.0]


@pytest.mark.parametrize(
    "fs",
    [
        1.0 / np.mean(np.diff([0.0, np.nan, 0.2, 0.3])),  # computed NaN
        np.nan,
        -4.0,
        np.inf,
        -np.inf,
    ],
    ids=["computed-nan", "nan", "negative", "inf", "neg-inf"],
)
def test_invalid_sampling_rate_raises(fs):
    # NaN fs once gave NaN frequencies with finite magnitudes, and a
    # filter-then-inverse returned all zeros; main raised IndexError.
    analyzer = SpectralAnalyzer(sampling_rate=fs)
    with pytest.raises(ValueError, match="sampling_rate must be finite"):
        analyzer.compute_psd([1.0, -1.0, 1.0, -1.0], method="fft", detrend="none")


@pytest.mark.parametrize("fs", [np.timedelta64(4, "ns"), "4"], ids=["timedelta64", "text"])
def test_non_real_sampling_rate_raises_type_error(fs):
    # np.timedelta64 is a NumPy integer and float() reads its raw tick
    # count; text is not a number. Both are refused as validate.positive
    # refuses them (#6095 moved timedelta64 from ValueError to TypeError).
    analyzer = SpectralAnalyzer(sampling_rate=fs)
    with pytest.raises(TypeError, match="sampling_rate must be a real scalar"):
        analyzer.compute_psd([1.0, -1.0, 1.0, -1.0], method="fft", detrend="none")


@pytest.mark.parametrize("fs", [4, np.int32(4), np.float32(4.0)])
def test_valid_sampling_rate_types_accepted(fs):
    s = SpectralAnalyzer(sampling_rate=fs).compute_psd(
        [1.0, -1.0, 1.0, -1.0], method="fft", detrend="none"
    )
    np.testing.assert_allclose(s["psd"].to_numpy(), [0.0, 0.0, 1.0], atol=1e-15)
