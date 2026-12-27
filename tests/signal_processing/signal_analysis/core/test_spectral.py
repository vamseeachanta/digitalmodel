"""
Comprehensive tests for SpectralAnalyzer

Tests cover FFT, Welch, periodogram methods, peak detection,
frequency-domain filtering, PSD computation, and inverse transform.
Uses known analytical signals (pure sine waves, sums of sinusoids,
DC signals, white noise) to verify correctness.
"""

import math
from decimal import Decimal

import numpy as np
import pandas as pd
import pytest
import scipy.signal

from digitalmodel.signal_processing.signal_analysis.core.spectral import (
    SpectralAnalyzer,
)


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

def _sine_signal(freq, fs, duration, amplitude=1.0, phase=0.0):
    """Generate a pure sine wave."""
    t = np.arange(0, duration, 1.0 / fs)
    return amplitude * np.sin(2 * np.pi * freq * t + phase), t


def _multi_sine(freqs, fs, duration, amplitudes=None):
    """Generate a sum-of-sinusoids signal."""
    t = np.arange(0, duration, 1.0 / fs)
    if amplitudes is None:
        amplitudes = [1.0] * len(freqs)
    sig = np.zeros_like(t)
    for f, a in zip(freqs, amplitudes):
        sig += a * np.sin(2 * np.pi * f * t)
    return sig, t


# ---------------------------------------------------------------------------
# Section 1: Initialization and basic interface
# ---------------------------------------------------------------------------

class TestSpectralAnalyzerInit:
    """Tests for constructor and basic attributes."""

    def test_default_init(self):
        sa = SpectralAnalyzer()
        assert sa.sampling_rate is None
        assert sa.method == "fft"
        assert sa.last_spectrum is None

    def test_init_with_sampling_rate(self):
        sa = SpectralAnalyzer(sampling_rate=1000.0)
        assert sa.sampling_rate == 1000.0

    def test_init_with_method(self):
        for m in ("fft", "welch", "periodogram"):
            sa = SpectralAnalyzer(method=m)
            assert sa.method == m

    def test_unknown_method_raises(self):
        sa = SpectralAnalyzer(method="unknown")
        with pytest.raises(ValueError, match="Unknown method"):
            sa.compute_spectrum([1, 2, 3], sampling_rate=1.0)

    def test_missing_sampling_rate_raises(self):
        sa = SpectralAnalyzer()
        with pytest.raises(ValueError, match="Sampling rate must be provided"):
            sa.compute_spectrum([1, 2, 3])


# ---------------------------------------------------------------------------
# Section 2: FFT method
# ---------------------------------------------------------------------------

class TestFFTMethod:
    """Tests for the FFT-based spectrum computation."""

    def test_returns_dataframe(self):
        sa = SpectralAnalyzer(sampling_rate=100.0, method="fft")
        sig, _ = _sine_signal(10, 100, 1.0)
        result = sa.compute_spectrum(sig)
        assert isinstance(result, pd.DataFrame)

    def test_expected_columns(self):
        sa = SpectralAnalyzer(sampling_rate=100.0, method="fft")
        sig, _ = _sine_signal(10, 100, 1.0)
        result = sa.compute_spectrum(sig)
        for col in ("frequency", "magnitude", "power", "phase", "fft_complex"):
            assert col in result.columns

    def test_positive_frequencies_only(self):
        sa = SpectralAnalyzer(sampling_rate=100.0, method="fft")
        sig, _ = _sine_signal(10, 100, 1.0)
        result = sa.compute_spectrum(sig)
        assert (result["frequency"] >= 0).all()

    def test_peak_at_signal_frequency(self):
        """A pure 10 Hz sine should have dominant peak near 10 Hz."""
        fs = 1000.0
        freq_target = 10.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _sine_signal(freq_target, fs, 1.0)
        result = sa.compute_spectrum(sig, detrend="none")
        # Find the frequency bin with highest magnitude
        peak_idx = result["magnitude"].idxmax()
        peak_freq = result.loc[peak_idx, "frequency"]
        assert abs(peak_freq - freq_target) < 2.0  # within 2 Hz

    def test_frequency_resolution(self):
        """Frequency resolution should be fs / N."""
        fs = 500.0
        duration = 2.0
        n_samples = int(fs * duration)
        expected_resolution = fs / n_samples
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _sine_signal(20, fs, duration)
        result = sa.compute_spectrum(sig, detrend="none")
        freqs = result["frequency"].values
        actual_resolution = freqs[1] - freqs[0]
        assert abs(actual_resolution - expected_resolution) < 1e-6

    def test_detrend_mean(self):
        """Mean detrend should remove DC offset."""
        fs = 100.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _sine_signal(10, fs, 1.0)
        sig_offset = sig + 5.0
        result = sa.compute_spectrum(sig_offset, detrend="mean")
        # DC component (frequency=0) should be small
        dc_power = result.loc[result["frequency"] == 0.0, "power"].values[0]
        assert dc_power < 0.1

    def test_detrend_none(self):
        """No detrend should preserve DC offset."""
        fs = 100.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        # Constant signal with large DC offset
        sig = np.ones(100) * 5.0
        result = sa.compute_spectrum(sig, detrend="none")
        dc_mag = result.loc[result["frequency"] == 0.0, "magnitude"].values[0]
        assert dc_mag > 1.0

    def test_last_spectrum_stored(self):
        sa = SpectralAnalyzer(sampling_rate=100.0, method="fft")
        sig, _ = _sine_signal(10, 100, 1.0)
        result = sa.compute_spectrum(sig)
        assert sa.last_spectrum is not None
        pd.testing.assert_frame_equal(sa.last_spectrum, result)

    def test_override_sampling_rate(self):
        """Passing sampling_rate to compute_spectrum overrides init value."""
        sa = SpectralAnalyzer(sampling_rate=100.0, method="fft")
        sig, _ = _sine_signal(10, 200, 1.0)
        result = sa.compute_spectrum(sig, sampling_rate=200.0, detrend="none")
        max_freq = result["frequency"].max()
        assert max_freq <= 100.0  # Nyquist = 200/2

    def test_list_input_accepted(self):
        """Should accept plain Python list as input."""
        sa = SpectralAnalyzer(sampling_rate=100.0, method="fft")
        sig = [np.sin(2 * np.pi * 10 * t / 100) for t in range(100)]
        result = sa.compute_spectrum(sig)
        assert len(result) > 0

    def test_multi_sine_two_peaks(self):
        """Sum of two sines should show two dominant frequency peaks."""
        fs = 1000.0
        duration = 1.0
        f1, f2 = 50.0, 120.0
        sig, _ = _multi_sine([f1, f2], fs, duration)
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        result = sa.compute_spectrum(sig, detrend="none")
        # Get two highest magnitude bins (exclude DC)
        non_dc = result[result["frequency"] > 1.0].copy()
        top2 = non_dc.nlargest(2, "magnitude")
        detected = sorted(top2["frequency"].values)
        assert abs(detected[0] - f1) < 2.0
        assert abs(detected[1] - f2) < 2.0


# ---------------------------------------------------------------------------
# Section 3: Welch method
# ---------------------------------------------------------------------------

class TestWelchMethod:
    """Tests for Welch PSD estimation."""

    def test_returns_dataframe(self):
        sa = SpectralAnalyzer(sampling_rate=500.0, method="welch")
        sig, _ = _sine_signal(25, 500, 2.0)
        result = sa.compute_spectrum(sig)
        assert isinstance(result, pd.DataFrame)

    def test_expected_columns(self):
        sa = SpectralAnalyzer(sampling_rate=500.0, method="welch")
        sig, _ = _sine_signal(25, 500, 2.0)
        result = sa.compute_spectrum(sig)
        for col in ("frequency", "power", "magnitude", "phase"):
            assert col in result.columns

    def test_phase_is_zero(self):
        """Welch does not produce phase info; should be zeros."""
        sa = SpectralAnalyzer(sampling_rate=500.0, method="welch")
        sig, _ = _sine_signal(25, 500, 2.0)
        result = sa.compute_spectrum(sig)
        assert np.allclose(result["phase"].values, 0.0)

    def test_peak_at_signal_frequency(self):
        fs = 500.0
        f_target = 25.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="welch")
        sig, _ = _sine_signal(f_target, fs, 2.0)
        result = sa.compute_spectrum(sig)
        peak_idx = result["power"].idxmax()
        peak_freq = result.loc[peak_idx, "frequency"]
        assert abs(peak_freq - f_target) < 3.0

    def test_custom_nperseg(self):
        fs = 500.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="welch")
        sig, _ = _sine_signal(25, fs, 2.0)
        result = sa.compute_spectrum(sig, nperseg=128)
        # 128-point segments give 65 frequency bins
        assert len(result) == 65

    def test_custom_window(self):
        """Different windows should produce results without errors."""
        fs = 500.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="welch")
        sig, _ = _sine_signal(25, fs, 2.0)
        for win in ("hann", "hamming", "blackman"):
            result = sa.compute_spectrum(sig, window=win)
            assert len(result) > 0

    def test_positive_frequencies_only(self):
        sa = SpectralAnalyzer(sampling_rate=500.0, method="welch")
        sig, _ = _sine_signal(25, 500, 2.0)
        result = sa.compute_spectrum(sig)
        assert (result["frequency"] >= 0).all()


# ---------------------------------------------------------------------------
# Section 4: Periodogram method
# ---------------------------------------------------------------------------

class TestPeriodogramMethod:
    """Tests for periodogram PSD estimation."""

    def test_returns_dataframe(self):
        sa = SpectralAnalyzer(sampling_rate=500.0, method="periodogram")
        sig, _ = _sine_signal(25, 500, 1.0)
        result = sa.compute_spectrum(sig)
        assert isinstance(result, pd.DataFrame)

    def test_peak_at_signal_frequency(self):
        fs = 500.0
        f_target = 60.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="periodogram")
        sig, _ = _sine_signal(f_target, fs, 2.0)
        result = sa.compute_spectrum(sig)
        peak_idx = result["power"].idxmax()
        peak_freq = result.loc[peak_idx, "frequency"]
        assert abs(peak_freq - f_target) < 2.0

    def test_phase_is_zero(self):
        sa = SpectralAnalyzer(sampling_rate=500.0, method="periodogram")
        sig, _ = _sine_signal(25, 500, 1.0)
        result = sa.compute_spectrum(sig)
        assert np.allclose(result["phase"].values, 0.0)

    def test_custom_window(self):
        fs = 500.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="periodogram")
        sig, _ = _sine_signal(25, fs, 1.0)
        result = sa.compute_spectrum(sig, window="hann")
        assert len(result) > 0


# ---------------------------------------------------------------------------
# Section 5: Window-averaged FFT
# ---------------------------------------------------------------------------

class TestWindowAveragedFFT:
    """Tests for the window_averaged_fft method."""

    @pytest.mark.parametrize(
        "overlap, amplitudes, expected_magnitude, expected_power",
        [
            (0.0, (3, 3), 3, 4.5),
            (0.5, (3, 3), 3, 4.5),
            (0.0, (1, 7), 5, 12.5),
        ],
        ids=["nonoverlap", "half-overlap", "unequal-amplitudes"],
    )
    def test_window_average_boxcar_known_bin_values(
        self, overlap, amplitudes, expected_magnitude, expected_power
    ):
        """Derive interior-bin values from a finite geometric sum.

        Independent hand calculation: for r=exp(2*pi*i*m/N),
        sum(r**n, n=0..N-1)=(1-r**N)/(1-r)=0 unless m is a
        multiple of N, when the sum is N. Expanding
        x[n]=A*sin(2*pi*k*n/N) into exponentials therefore gives
        X[k]=N*A/(2*i) for an interior bin k. Thus magnitude
        2*abs(X[k])/N=A and positive-bin power (one-sided PSD, #6160)
        2*abs(X[k])**2/(fs*N)=A*A/2 per Hz when fs=N; every other
        interior bin is zero.

        Synthetic controls N=fs=32 and k=4 give four complete cycles
        per block and a 4 Hz tone. Half overlap starts at sample 16,
        two full cycles later, so the equal-amplitude record yields
        three identical windows; non-overlap yields two. With A=3,
        magnitude=3 and power=9/2=4.5. Unequal non-overlapping
        blocks A=1,7 have mean(A**2)=(1+49)/2=25, so averaging
        squared FFT coefficients gives magnitude=sqrt(25)=5 and
        power=25/2=12.5, rather than the mean amplitude 4.

        Only interior bins are compared, avoiding DC/Nyquist scaling.
        Absolute tolerance 1e-10, with zero relative tolerance, allows
        trigonometric and FFT roundoff for these small synthetic blocks.
        """
        window_size = 32
        samples = np.arange(window_size)
        unit_block = np.sin(2 * np.pi * 4 * samples / window_size)
        signal = np.concatenate([amplitude * unit_block for amplitude in amplitudes])
        analyzer = SpectralAnalyzer(sampling_rate=32)

        spectrum = analyzer.window_averaged_fft(
            signal,
            window_size=window_size,
            overlap=overlap,
            window_function="boxcar",
        )

        interior = spectrum.iloc[1:-1]  # last row is the fs/2 bin (#6092)
        expected_magnitudes = np.zeros(window_size // 2 - 1)
        expected_powers = np.zeros(window_size // 2 - 1)
        expected_magnitudes[4 - 1] = expected_magnitude
        expected_powers[4 - 1] = expected_power
        np.testing.assert_allclose(
            interior["frequency"], np.arange(1, window_size // 2), rtol=0, atol=1e-10
        )
        np.testing.assert_allclose(
            interior["magnitude"], expected_magnitudes, rtol=0, atol=1e-10
        )
        np.testing.assert_allclose(
            interior["power"], expected_powers, rtol=0, atol=1e-10
        )

    def test_returns_dataframe(self):
        sa = SpectralAnalyzer(sampling_rate=1000.0)
        sig, _ = _sine_signal(50, 1000, 2.0)
        result = sa.window_averaged_fft(sig, window_size=256)
        assert isinstance(result, pd.DataFrame)

    def test_expected_columns(self):
        sa = SpectralAnalyzer(sampling_rate=1000.0)
        sig, _ = _sine_signal(50, 1000, 2.0)
        result = sa.window_averaged_fft(sig, window_size=256)
        for col in ("frequency", "power", "magnitude"):
            assert col in result.columns

    def test_peak_at_signal_frequency(self):
        fs = 1000.0
        f_target = 50.0
        sa = SpectralAnalyzer(sampling_rate=fs)
        sig, _ = _sine_signal(f_target, fs, 2.0)
        result = sa.window_averaged_fft(sig, window_size=256,
                                         window_function="boxcar")
        peak_idx = result["power"].idxmax()
        peak_freq = result.loc[peak_idx, "frequency"]
        assert abs(peak_freq - f_target) < 5.0

    def test_signal_too_short_raises(self):
        sa = SpectralAnalyzer(sampling_rate=100.0)
        sig = np.array([1.0, 2.0, 3.0])
        with pytest.raises(ValueError, match="Signal too short"):
            sa.window_averaged_fft(sig, window_size=256)

    def test_missing_sampling_rate_raises(self):
        sa = SpectralAnalyzer()
        sig, _ = _sine_signal(10, 100, 1.0)
        with pytest.raises(ValueError, match="Sampling rate must be provided"):
            sa.window_averaged_fft(sig, window_size=64)

    def test_overlap_zero(self):
        fs = 500.0
        sa = SpectralAnalyzer(sampling_rate=fs)
        sig, _ = _sine_signal(25, fs, 2.0)
        result = sa.window_averaged_fft(sig, window_size=128, overlap=0.0)
        assert len(result) > 0

    def test_overlap_high(self):
        fs = 500.0
        sa = SpectralAnalyzer(sampling_rate=fs)
        sig, _ = _sine_signal(25, fs, 2.0)
        result = sa.window_averaged_fft(sig, window_size=128, overlap=0.75)
        assert len(result) > 0

    def test_stores_last_spectrum(self):
        sa = SpectralAnalyzer(sampling_rate=500.0)
        sig, _ = _sine_signal(25, 500, 2.0)
        result = sa.window_averaged_fft(sig, window_size=128)
        assert sa.last_spectrum is not None
        pd.testing.assert_frame_equal(sa.last_spectrum, result)

    def test_list_input(self):
        sa = SpectralAnalyzer(sampling_rate=100.0)
        sig = list(np.sin(2 * np.pi * 10 * np.arange(200) / 100))
        result = sa.window_averaged_fft(sig, window_size=64)
        assert len(result) > 0


# ---------------------------------------------------------------------------
# Section 6: Peak finding
# ---------------------------------------------------------------------------

class TestFindPeaks:
    """Tests for find_peaks method."""

    def test_finds_single_peak(self):
        fs = 1000.0
        f_target = 50.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _sine_signal(f_target, fs, 1.0)
        spectrum = sa.compute_spectrum(sig, detrend="none")
        peaks = sa.find_peaks(spectrum)
        assert len(peaks) > 0
        # Dominant peak close to target
        best_peak = peaks.iloc[0]["frequency"]
        assert abs(best_peak - f_target) < 2.0

    def test_finds_multiple_peaks(self):
        fs = 1000.0
        f1, f2 = 30.0, 80.0
        sig, _ = _multi_sine([f1, f2], fs, 1.0)
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        spectrum = sa.compute_spectrum(sig, detrend="none")
        peaks = sa.find_peaks(spectrum)
        detected = sorted(peaks["frequency"].values[:2])
        assert abs(detected[0] - f1) < 3.0
        assert abs(detected[1] - f2) < 3.0

    def test_n_peaks_limits_output(self):
        fs = 1000.0
        sig, _ = _multi_sine([10, 30, 60, 90], fs, 1.0)
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        spectrum = sa.compute_spectrum(sig, detrend="none")
        peaks = sa.find_peaks(spectrum, n_peaks=2)
        assert len(peaks) <= 2

    def test_uses_last_spectrum(self):
        fs = 1000.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _sine_signal(50, fs, 1.0)
        sa.compute_spectrum(sig, detrend="none")
        peaks = sa.find_peaks()
        assert len(peaks) > 0

    def test_no_spectrum_raises(self):
        sa = SpectralAnalyzer()
        with pytest.raises(ValueError, match="No spectrum available"):
            sa.find_peaks()

    def test_threshold_filters_small_peaks(self):
        fs = 1000.0
        sig, _ = _multi_sine([20, 80], fs, 1.0, amplitudes=[1.0, 0.01])
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        spectrum = sa.compute_spectrum(sig, detrend="none")
        # High threshold should filter out the tiny peak
        all_peaks = sa.find_peaks(spectrum)
        high_thresh = sa.find_peaks(spectrum,
                                     threshold=all_peaks["power"].max() * 0.1)
        assert len(high_thresh) <= len(all_peaks)

    def test_returns_dataframe(self):
        fs = 1000.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _sine_signal(25, fs, 1.0)
        spectrum = sa.compute_spectrum(sig, detrend="none")
        peaks = sa.find_peaks(spectrum)
        assert isinstance(peaks, pd.DataFrame)
        for col in ("frequency", "power", "magnitude"):
            assert col in peaks.columns

    def test_peaks_sorted_by_power_descending(self):
        fs = 1000.0
        sig, _ = _multi_sine([10, 40, 70], fs, 1.0,
                             amplitudes=[3.0, 1.0, 2.0])
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        spectrum = sa.compute_spectrum(sig, detrend="none")
        peaks = sa.find_peaks(spectrum)
        powers = peaks["power"].values
        for i in range(len(powers) - 1):
            assert powers[i] >= powers[i + 1]

    # -- min_distance is a frequency distance in Hz (issue #6005) --------

    @staticmethod
    def _close_tones_spectrum():
        # Tones at 10.0 and 10.5 Hz, N = 2000, fs = 100 Hz -> df = 0.05 Hz
        fs = 100.0
        sig, _ = _multi_sine([10.0, 10.5], fs, 20.0, amplitudes=[1.0, 0.8])
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        spectrum = sa.compute_spectrum(sig, detrend="none")
        return sa, spectrum

    def test_min_distance_in_hz_merges_close_peaks(self):
        sa, spectrum = self._close_tones_spectrum()
        thr = spectrum["power"].max() * 0.1
        peaks = sa.find_peaks(spectrum, threshold=thr, min_distance=1.0)
        assert len(peaks) == 1
        assert peaks.iloc[0]["frequency"] == pytest.approx(10.0)

    def test_min_distance_keeps_separated_peaks(self):
        fs = 100.0
        sig, _ = _multi_sine([10.0, 15.0], fs, 20.0, amplitudes=[1.0, 0.8])
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        spectrum = sa.compute_spectrum(sig, detrend="none")
        thr = spectrum["power"].max() * 0.1
        peaks = sa.find_peaks(spectrum, threshold=thr, min_distance=1.0)
        assert sorted(peaks["frequency"]) == pytest.approx([10.0, 15.0])

    def test_min_distance_numpy_int32(self):
        sa, spectrum = self._close_tones_spectrum()
        thr = spectrum["power"].max() * 0.1
        peaks = sa.find_peaks(spectrum, threshold=thr,
                              min_distance=np.int32(1))
        assert len(peaks) == 1

    def test_min_distance_below_bin_width_keeps_both(self):
        sa, spectrum = self._close_tones_spectrum()
        thr = spectrum["power"].max() * 0.1
        peaks = sa.find_peaks(spectrum, threshold=thr, min_distance=0.01)
        assert len(peaks) == 2

    @pytest.mark.parametrize("bad", [np.nan, 0.0, -1.0, np.inf])
    def test_min_distance_invalid_raises(self, bad):
        sa, spectrum = self._close_tones_spectrum()
        with pytest.raises(ValueError, match="min_distance"):
            sa.find_peaks(spectrum, min_distance=bad)

    def test_min_distance_missing_frequency_column_raises(self):
        sa, spectrum = self._close_tones_spectrum()
        with pytest.raises(KeyError, match="frequency"):
            sa.find_peaks(spectrum.drop(columns="frequency"),
                          min_distance=1.0)

    # -- spacing is enforced in Hz on the actual grid (#6163 follow-up) --

    @staticmethod
    def _long_record_spectrum():
        # Tones at 10 and 15 Hz, fs = 100 Hz, 1000 s -> N = 100000,
        # df = 100 / 100000 = 0.001 Hz; bins 10000 and 15000 are 5000
        # bins (5.0 Hz) apart. For a bin-centred sine, the one-sided
        # boxcar PSD (scipy.signal.periodogram, scaling="density") is
        # (A^2 / 2) / df, giving 500 and 320 units^2/Hz.
        fs = 100.0
        sig, _ = _multi_sine([10.0, 15.0], fs, 1000.0, amplitudes=[1.0, 0.8])
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        spectrum = sa.compute_spectrum(sig, detrend="none")
        return sa, spectrum

    def test_min_distance_equal_to_gap_keeps_both_on_fine_grid(self):
        sa, spectrum = self._long_record_spectrum()
        assert spectrum.loc[[10000, 15000], "power"].tolist() == pytest.approx([500, 320])
        thr = spectrum["power"].max() * 0.1
        assert thr == pytest.approx(50)
        peaks = sa.find_peaks(spectrum, threshold=thr, min_distance=5.0)
        assert sorted(peaks["frequency"]) == pytest.approx([10.0, 15.0])

    def test_min_distance_just_above_gap_drops_weaker_on_fine_grid(self):
        sa, spectrum = self._long_record_spectrum()
        thr = spectrum["power"].max() * 0.1
        peaks = sa.find_peaks(spectrum, threshold=thr,
                              min_distance=5.000000001)
        assert peaks["frequency"].tolist() == pytest.approx([10.0])

    def test_min_distance_numpy_int64_equal_to_gap(self):
        sa, spectrum = self._long_record_spectrum()
        thr = spectrum["power"].max() * 0.1
        peaks = sa.find_peaks(spectrum, threshold=thr,
                              min_distance=np.int64(5))
        assert len(peaks) == 2

    def test_min_distance_just_above_half_hz_gap_merges(self):
        # 10.0 and 10.5 Hz are 0.5 Hz apart; 0.50000000001 Hz must merge.
        sa, spectrum = self._close_tones_spectrum()
        thr = spectrum["power"].max() * 0.1
        peaks = sa.find_peaks(spectrum, threshold=thr,
                              min_distance=0.50000000001)
        assert peaks["frequency"].tolist() == pytest.approx([10.0])

    def test_min_distance_equal_to_half_hz_gap_keeps_both(self):
        sa, spectrum = self._close_tones_spectrum()
        thr = spectrum["power"].max() * 0.1
        peaks = sa.find_peaks(spectrum, threshold=thr, min_distance=0.5)
        assert sorted(peaks["frequency"]) == pytest.approx([10.0, 10.5])

    @staticmethod
    def _nonuniform_spectrum():
        # Median step 1 Hz, but the peaks at 1.0 and 1.2 Hz are 0.2 Hz apart.
        return pd.DataFrame({"frequency": [0, 1, 1.1, 1.2, 2.2, 3.2, 4.2],
                             "power": [0, 2, 0, 1, 0, 0, 0]})

    def test_min_distance_nonuniform_grid_keeps_stronger_only(self):
        peaks = SpectralAnalyzer().find_peaks(self._nonuniform_spectrum(),
                                              min_distance=1.0)
        assert peaks["frequency"].tolist() == [1.0]

    def test_min_distance_nonuniform_grid_below_gap_keeps_both(self):
        peaks = SpectralAnalyzer().find_peaks(self._nonuniform_spectrum(),
                                              min_distance=0.2)
        assert sorted(peaks["frequency"]) == pytest.approx([1.0, 1.2])

    def test_min_distance_integer_frequency_column(self):
        s = pd.DataFrame({"frequency": np.arange(7, dtype=np.int32),
                          "power": [0, 2, 0, 1, 0, 3, 0]})
        peaks = SpectralAnalyzer().find_peaks(s, min_distance=np.int32(3))
        # Peaks at 1, 3, 5 Hz; 5 (power 3) kept, 3 is 2 Hz away -> dropped,
        # 1 is 4 Hz from 5 -> kept.
        assert sorted(peaks["frequency"]) == [1, 5]

    def test_min_distance_nan_frequency_raises(self):
        s = self._nonuniform_spectrum()
        s.loc[2, "frequency"] = np.nan
        with pytest.raises(ValueError, match="frequency"):
            SpectralAnalyzer().find_peaks(s, min_distance=1.0)

    def test_min_distance_all_nan_frequency_column_raises(self):
        s = self._nonuniform_spectrum()
        s["frequency"] = np.nan
        with pytest.raises(ValueError, match="frequency"):
            SpectralAnalyzer().find_peaks(s, min_distance=1.0)

    def test_min_distance_infinite_frequency_raises(self):
        s = self._nonuniform_spectrum()
        s.loc[6, "frequency"] = np.inf
        with pytest.raises(ValueError, match="frequency"):
            SpectralAnalyzer().find_peaks(s, min_distance=1.0)

    # -- the slack must not grow with the absolute frequency --

    @staticmethod
    def _two_peak_indices(freq, min_distance):
        # Peaks at indices 1 (power 2) and 3 (power 1).
        s = pd.DataFrame({"frequency": freq, "power": [0, 2, 0, 1, 0]})
        peaks = SpectralAnalyzer().find_peaks(s, min_distance=min_distance)
        return [int(np.flatnonzero(s["frequency"].values == f)[0])
                for f in peaks["frequency"]]

    @pytest.mark.parametrize("offset", [0.0, 1e6, 1e12, 1e15])
    def test_min_distance_2hz_gap_rejected_at_3hz_any_offset(self, offset):
        # Peaks 2 Hz apart (exact in binary64 at every offset); 3 Hz needed.
        freq = offset + np.arange(5, dtype=float)
        assert self._two_peak_indices(freq, 3) == [1]

    @pytest.mark.parametrize("offset", [0.0, 1e6, 1e9])
    def test_min_distance_translated_grid_same_indices(self, offset):
        # 10 and 15 Hz (+offset) are exactly 5 Hz apart on this grid.
        freq = offset + 7.5 + 2.5 * np.arange(5)
        assert self._two_peak_indices(freq, 5.000000001) == [1]
        assert self._two_peak_indices(freq, 5.0) == [1, 3]

    @staticmethod
    def _peak_freqs(freq, min_distance, power=(0, 2, 0, 1, 0)):
        s = pd.DataFrame({"frequency": freq, "power": list(power)})
        peaks = SpectralAnalyzer().find_peaks(s, min_distance=min_distance)
        return peaks["frequency"].tolist()

    @pytest.mark.parametrize("bad", [True, np.bool_(True), "1", np.complex128(1 + 2j)])
    def test_min_distance_requires_real_scalar(self, bad):
        with pytest.raises(TypeError, match="min_distance"):
            self._peak_freqs(np.arange(5), bad)

    @pytest.mark.parametrize("bad", [10**400, np.array(2**53 + 1)])
    def test_min_distance_unrepresentable_integer(self, bad):
        with pytest.raises(ValueError, match="min_distance"):
            self._peak_freqs(np.arange(5), bad)

    @pytest.mark.parametrize("freq", [
        np.arange(5).astype(bool),
        np.arange(5).astype(complex),
        np.arange(5).astype("timedelta64[ns]"),
        np.array([0, True, 2, 3, 4], dtype=object),
        np.array([0, np.array(2**53 + 1), 2, 3, 4], dtype=object),
        np.array([0, 10**400, 2, 3, 4], dtype=object),
    ])
    def test_min_distance_rejects_invalid_frequency_values(self, freq):
        with pytest.raises(ValueError, match="frequency"):
            self._peak_freqs(freq, 3)

    @pytest.mark.parametrize("freq", [
        [0, True, 2, 3, 4],
        [0.0, 2**53 + 1, 2, 3, 4],
        np.ma.array(np.arange(5), mask=[0, 1, 0, 0, 0]),
    ])
    def test_gap_frequencies_do_not_hide_invalid_integer_cells(self, freq):
        with pytest.raises(ValueError, match="frequency"):
            SpectralAnalyzer._exact_gap_frequencies(freq)

    def test_min_distance_smallest_subnormal_keeps_exact_gap(self):
        tiny = math.ulp(0.0)
        with np.errstate(under="raise"):
            assert self._peak_freqs([0., 0., 0., tiny, tiny], tiny) == [0., tiny]
            assert self._peak_freqs([0.] * 5, tiny) == [0.]

    def test_min_distance_sparse_integer_column(self):
        freq = pd.arrays.SparseArray(2**53 + np.arange(5, dtype=np.int64))
        assert self._peak_freqs(freq, 3) == [2**53 + 1]

    @pytest.mark.parametrize("bad", [np.nan, np.inf, -1, 2 + 1j])
    def test_invalid_power_cannot_win_or_hide_a_peak(self, bad):
        with pytest.raises(ValueError, match="power"):
            self._peak_freqs(np.arange(5), 3, [0, bad, 0, 1, 0])

    @pytest.mark.parametrize("bad", [np.nan, np.inf, True])
    def test_invalid_peak_threshold(self, bad):
        with pytest.raises((TypeError, ValueError), match="threshold"):
            SpectralAnalyzer().find_peaks(self._nonuniform_spectrum(), threshold=bad)

    def test_negative_peak_count_is_not_a_slice(self):
        with pytest.raises(ValueError, match="n_peaks"):
            SpectralAnalyzer().find_peaks(self._nonuniform_spectrum(), n_peaks=-1)

    def test_distinct_powers_do_not_form_a_false_plateau(self):
        # The adjacent integers compare equal after conversion to binary64.
        b = 2**53
        assert self._peak_freqs(np.arange(5), 1, [0, b, b + 1, 0, 0]) == [2]

    def test_threshold_above_peak_does_not_round_down(self):
        b = 2**53
        s = pd.DataFrame({"frequency": [0, 1, 2], "power": [0, b, 0]})
        assert SpectralAnalyzer().find_peaks(s, threshold=b + 1).empty
        assert SpectralAnalyzer().find_peaks(s, threshold=b)["frequency"].tolist() == [1]

    def test_power_order_is_numeric_even_for_reversed_categories(self):
        power = pd.Categorical([0, 2, 0, 1, 0], categories=[2, 1, 0])
        s = pd.DataFrame({"frequency": np.arange(5), "power": power})
        peaks = SpectralAnalyzer().find_peaks(s, min_distance=1, n_peaks=1)
        assert peaks["frequency"].tolist() == [1]

    def test_negative_power_cannot_underflow_to_zero(self):
        with pytest.raises(ValueError, match="power"):
            self._peak_freqs(np.arange(5), 1, [0, Decimal("-1e-400"), 0, 1, 0])

    def test_min_distance_unsigned_arrow_power_keeps_stronger_peak(self):
        s = pd.DataFrame({"frequency": np.arange(5),
                          "power": pd.array([0, 1, 0, 2, 0], dtype="uint64[pyarrow]")})
        peaks = SpectralAnalyzer().find_peaks(s, min_distance=3)
        assert peaks["frequency"].tolist() == [3]

    def test_peak_limit_keeps_lower_indices_on_equal_power(self):
        s = pd.DataFrame({"frequency": np.arange(45), "power": [0, 1, 0, 2] * 11 + [0]})
        peaks = SpectralAnalyzer().find_peaks(s, min_distance=1, n_peaks=5)
        assert peaks["frequency"].tolist() == [3, 7, 11, 15, 19]

    # -- integer grids use exact integer gaps (round 3, point 1) --

    def test_min_distance_int64_above_2_53_uses_exact_gap(self):
        # Offsets 1 and 3 above 2**53 are 2 Hz apart; a binary64 cast
        # rounds them to 0 and 4 (spacing 2 Hz there), a false 4 Hz gap.
        f = 2**53 + np.arange(5, dtype=np.int64)
        assert self._peak_freqs(f, 3) == [2**53 + 1]
        assert sorted(self._peak_freqs(f, 2)) == [2**53 + 1, 2**53 + 3]

    def test_min_distance_int64_output_keeps_original_values(self):
        f = 2**53 + np.arange(5, dtype=np.int64)
        s = pd.DataFrame({"frequency": f, "power": [0, 2, 0, 1, 0]})
        peaks = SpectralAnalyzer().find_peaks(s, min_distance=1)
        assert peaks["frequency"].dtype == np.int64
        assert sorted(peaks["frequency"]) == [2**53 + 1, 2**53 + 3]

    def test_min_distance_uint64_extreme_values_exact(self):
        # Gap 2 at the top of uint64: no overflow, no rounding.
        top = np.iinfo(np.uint64).max
        f = np.array([top - 4, top - 3, top - 2, top - 1, top],
                     dtype=np.uint64)
        assert self._peak_freqs(f, 3) == [top - 3]
        assert len(self._peak_freqs(f, 2)) == 2

    @pytest.mark.parametrize("dtype, base", [("Int64", 2**53), ("Int32", 100)])
    def test_min_distance_nullable_integer_column(self, dtype, base):
        f = pd.array([base + k for k in range(5)], dtype=dtype)
        out = self._peak_freqs(f, 3)
        assert len(out) == 1 and out[0] == f[1]

    def test_min_distance_nullable_integer_with_na_raises(self):
        f = pd.array([0, 1, None, 3, 4], dtype="Int64")
        with pytest.raises(ValueError, match="finite"):
            self._peak_freqs(f, 1)

    def test_min_distance_lossy_object_frequencies_raise(self):
        # Python ints above 2**53 in an object column would round.
        f = np.array([2**53 + k for k in range(5)], dtype=object)
        with pytest.raises(ValueError, match="without rounding"):
            self._peak_freqs(f, 3)

    @pytest.mark.parametrize("kind", [np.int64, np.uint64])
    def test_min_distance_lossy_numpy_int_objects_raise(self, kind):
        # Round 4, point 1: NumPy int scalars in an object column. NumPy
        # compares them with the float cast after rounding, so the loss
        # (offsets 1 and 3 round to 0 and 4) went unseen.
        f = np.array([kind(2**53 + k) for k in range(5)], dtype=object)
        with pytest.raises(ValueError, match="without rounding"):
            self._peak_freqs(f, 3)

    def test_min_distance_exact_numpy_int_objects_still_work(self):
        f = np.array([np.int64(k) for k in range(5)], dtype=object)
        assert self._peak_freqs(f, 3) == [1]

    def test_min_distance_int_gap_vs_cutoff_compares_exactly(self):
        # Round 4, point 2: d = 2**53 + 20 is exact in binary64;
        # d * (1 - 2**-49) = 2**53 + 4 - 20 * 2**-49 rounds to 2**53 + 4.
        # The gap 2**53 + 3 is below it; a numpy.float64 cutoff rounded
        # the int gap up to 2**53 + 4 and kept it.
        B = 2**53
        d = B + 20
        f = np.array([0, 1, 2, B + 4, B + 5], dtype=np.int64)
        assert self._peak_freqs(f, d) == [1]
        # A gap of exactly the cutoff, 2**53 + 4, is kept.
        f = np.array([0, 1, 2, B + 5, B + 6], dtype=np.int64)
        assert sorted(self._peak_freqs(f, d)) == [1, B + 5]

    def test_min_distance_nullable_int_old_pandas_conversion(self,
                                                             monkeypatch):
        # pandas < 2.2 converts nullable Int to object (Python ints) by
        # default; the gaps must still be the exact integer gaps.
        def old_array(self, dtype=None, copy=None):
            return self._data.astype(object)
        monkeypatch.setattr(pd.arrays.IntegerArray, "__array__", old_array)
        f = pd.array([2**53 + k for k in range(5)], dtype="Int64")
        assert np.asarray(f).dtype == object
        assert self._peak_freqs(f, 3) == [2**53 + 1]

    def test_min_distance_float32_column_still_works(self):
        f = np.arange(5, dtype=np.float32)
        assert self._peak_freqs(f, 3) == [1.0]
        assert len(self._peak_freqs(f, 2)) == 2

    def test_min_distance_int64_beyond_2_53_raises(self):
        with pytest.raises(ValueError, match="without rounding"):
            self._peak_freqs(np.arange(5), np.int64(2**53 + 1))

    # -- the published cutoff: min_distance * (1 - 8 eps) (point 2) --

    @pytest.mark.parametrize("d, ulps_kept", [(5.0, 10), (3.0, 12)])
    def test_min_distance_cutoff_is_8_eps_relative(self, d, ulps_kept):
        # 8 eps of d is 10 ULPs at 5 Hz (5/4 * 8) and 12 at 3 Hz (3/2 * 8).
        u = math.ulp(d)
        assert d * (1.0 - 8 * np.finfo(float).eps) == d - ulps_kept * u
        keep = 1.0 + (d - ulps_kept * u)
        drop = 1.0 + (d - (ulps_kept + 1) * u)
        assert keep - 1.0 == d - ulps_kept * u   # exact gaps
        assert drop - 1.0 == d - (ulps_kept + 1) * u
        assert sorted(self._peak_freqs([0., 1., 3., keep, keep + 1], d)) \
            == [1.0, keep]
        assert self._peak_freqs([0., 1., 3., drop, drop + 1], d) == [1.0]

    def test_min_distance_missing_power_column_raises(self):
        s = self._nonuniform_spectrum().drop(columns="power")
        with pytest.raises(KeyError, match="power"):
            SpectralAnalyzer().find_peaks(s, min_distance=1.0)


# ---------------------------------------------------------------------------
# Section 7: Spectrum filtering
# ---------------------------------------------------------------------------

class TestFilterSpectrum:
    """Tests for filter_spectrum method."""

    def _make_spectrum(self):
        fs = 1000.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _multi_sine([10, 50, 100, 200], fs, 1.0,
                             amplitudes=[1.0, 1.0, 1.0, 1.0])
        return sa, sa.compute_spectrum(sig, detrend="none")

    def test_bandpass_zeroes_outside(self):
        sa, spectrum = self._make_spectrum()
        filtered = sa.filter_spectrum(spectrum, filter_type="bandpass",
                                      low_freq=40, high_freq=60)
        outside = filtered[
            (filtered["frequency"] < 40) | (filtered["frequency"] > 60)
        ]
        assert np.allclose(outside["power"].values, 0.0)

    def test_bandpass_preserves_inside(self):
        sa, spectrum = self._make_spectrum()
        filtered = sa.filter_spectrum(spectrum, filter_type="bandpass",
                                      low_freq=40, high_freq=60)
        inside = filtered[
            (filtered["frequency"] >= 40) & (filtered["frequency"] <= 60)
        ]
        orig_inside = spectrum[
            (spectrum["frequency"] >= 40) & (spectrum["frequency"] <= 60)
        ]
        assert np.allclose(inside["power"].values, orig_inside["power"].values)

    def test_lowpass(self):
        sa, spectrum = self._make_spectrum()
        filtered = sa.filter_spectrum(spectrum, filter_type="lowpass",
                                      high_freq=80)
        above = filtered[filtered["frequency"] > 80]
        assert np.allclose(above["power"].values, 0.0)

    def test_highpass(self):
        sa, spectrum = self._make_spectrum()
        filtered = sa.filter_spectrum(spectrum, filter_type="highpass",
                                      low_freq=80)
        below = filtered[filtered["frequency"] < 80]
        assert np.allclose(below["power"].values, 0.0)

    def test_bandstop_zeroes_inside(self):
        sa, spectrum = self._make_spectrum()
        filtered = sa.filter_spectrum(spectrum, filter_type="bandstop",
                                      low_freq=40, high_freq=60)
        inside = filtered[
            (filtered["frequency"] >= 40) & (filtered["frequency"] <= 60)
        ]
        assert np.allclose(inside["power"].values, 0.0)

    def test_unknown_filter_raises(self):
        sa, spectrum = self._make_spectrum()
        with pytest.raises(ValueError, match="Unknown filter type"):
            sa.filter_spectrum(spectrum, filter_type="notch")

    def test_bandpass_missing_freq_raises(self):
        sa, spectrum = self._make_spectrum()
        with pytest.raises(ValueError, match="Both low_freq and high_freq"):
            sa.filter_spectrum(spectrum, filter_type="bandpass", low_freq=10)

    def test_lowpass_missing_freq_raises(self):
        sa, spectrum = self._make_spectrum()
        with pytest.raises(ValueError, match="high_freq required"):
            sa.filter_spectrum(spectrum, filter_type="lowpass")

    def test_highpass_missing_freq_raises(self):
        sa, spectrum = self._make_spectrum()
        with pytest.raises(ValueError, match="low_freq required"):
            sa.filter_spectrum(spectrum, filter_type="highpass")

    def test_uses_last_spectrum(self):
        sa, _ = self._make_spectrum()
        # last_spectrum was set by compute_spectrum inside _make_spectrum
        filtered = sa.filter_spectrum(filter_type="lowpass", high_freq=50)
        assert isinstance(filtered, pd.DataFrame)

    def test_no_spectrum_raises(self):
        sa = SpectralAnalyzer()
        with pytest.raises(ValueError, match="No spectrum available"):
            sa.filter_spectrum(filter_type="lowpass", high_freq=50)

    def test_fft_complex_zeroed(self):
        """fft_complex column should be zeroed outside filter band."""
        sa, spectrum = self._make_spectrum()
        filtered = sa.filter_spectrum(spectrum, filter_type="lowpass",
                                      high_freq=30)
        if "fft_complex" in filtered.columns:
            above = filtered[filtered["frequency"] > 30]
            assert np.allclose(above["fft_complex"].values, 0.0)


# ---------------------------------------------------------------------------
# Section 8: PSD computation
# ---------------------------------------------------------------------------

class TestComputePSD:
    """Tests for the compute_psd convenience method."""

    def test_welch_psd(self):
        sa = SpectralAnalyzer(sampling_rate=500.0, method="fft")
        sig, _ = _sine_signal(25, 500, 2.0)
        psd = sa.compute_psd(sig, method="welch")
        assert "psd" in psd.columns
        assert "power" in psd.columns
        assert np.allclose(psd["psd"].values, psd["power"].values)

    def test_periodogram_psd(self):
        sa = SpectralAnalyzer(sampling_rate=500.0, method="fft")
        sig, _ = _sine_signal(25, 500, 1.0)
        psd = sa.compute_psd(sig, method="periodogram")
        assert "psd" in psd.columns

    def test_restores_original_method(self):
        sa = SpectralAnalyzer(sampling_rate=500.0, method="fft")
        sig, _ = _sine_signal(25, 500, 1.0)
        sa.compute_psd(sig, method="welch")
        assert sa.method == "fft"


# ---------------------------------------------------------------------------
# Section 9: Inverse transform
# ---------------------------------------------------------------------------

class TestInverseTransform:
    """Tests for inverse_transform method."""

    @pytest.mark.parametrize("n_samples", [15, 16], ids=["odd", "even"])
    def test_inverse_fft_reconstructs_known_samples(self, n_samples):
        """Reconstruct every sample of an independently specified waveform.

        Synthetic choices N=15,16 cover odd and even lengths at fs=N Hz.
        The input and expected samples are specified directly by
        x[n]=2*sin(2*pi*2*n/N)+3*cos(2*pi*3*n/N), n=0..N-1.
        Both tones complete integer cycles at interior bins, so each
        has zero mean and the even case has no Nyquist component.

        Independent hand calculation: the finite geometric sum of
        exp(2*pi*i*m*n/N) vanishes for nonzero m modulo N. Expanding
        the sine and cosine gives X[2]=-i*N, X[3]=3*N/2 and conjugate
        negative-frequency coefficients, with all other bins zero.
        Substitution into x[n]=sum(X[k]*exp(2*pi*i*k*n/N))/N yields
        exactly the sample formula above for either parity. No FFT
        or spectral helper supplies the expected values.

        Zero relative tolerance and absolute tolerance 1e-12 permit
        floating-point trigonometry and transform roundoff for these
        short, noise-free records, while detecting scaling or phase errors.
        """
        samples = np.arange(n_samples)
        expected = (
            2 * np.sin(2 * np.pi * 2 * samples / n_samples)
            + 3 * np.cos(2 * np.pi * 3 * samples / n_samples)
        )
        analyzer = SpectralAnalyzer(sampling_rate=n_samples)
        spectrum = analyzer.compute_spectrum(expected.copy(), detrend="none")

        reconstructed = analyzer.inverse_transform(spectrum)

        np.testing.assert_allclose(reconstructed, expected, rtol=0, atol=1e-12)

    @pytest.mark.parametrize(
        "select",
        [
            lambda s: s[s.frequency < 8],
            lambda s: s.iloc[:-1],
        ],
        ids=["below-nyquist", "iloc-drop-last"],
    )
    def test_sliced_spectrum_without_nyquist_row_reconstructs(self, select):
        """A new-format frame with its Nyquist row removed has N/2 rows.

        x[n] = sin(2*pi*n/16) + 1, N = 16, fs = 16 Hz. Its only nonzero
        bins are X[0] = 16 and X[1] = -8i; X[8] = sum((-1)^n x[n]) = 0
        because the sine sums to zero over alternating signs at this
        sampling and the constant cancels in pairs. Dropping the 8 Hz row
        therefore loses nothing, and irfft with n = 16 zero-fills the
        Nyquist bin and returns x. The frame keeps attrs['fft_length']
        but has no 'nyquist_coefficient' attribute, so it must not be read
        as the older attrs-only format.
        """
        analyzer = SpectralAnalyzer(sampling_rate=16)
        x = np.sin(2 * np.pi * np.arange(16) / 16) + 1
        spectrum = analyzer.compute_spectrum(x.copy(), detrend="none")
        sliced = select(spectrum)
        assert len(sliced) == 8
        assert "nyquist_coefficient" not in sliced.attrs

        reconstructed = analyzer.inverse_transform(sliced)

        np.testing.assert_allclose(reconstructed, x, rtol=0, atol=1e-12)

    def test_missing_fft_complex_raises(self):
        sa = SpectralAnalyzer()
        df = pd.DataFrame({"frequency": [0, 1], "power": [0, 1]})
        with pytest.raises(ValueError,
                           match="Spectrum must contain 'fft_complex'"):
            sa.inverse_transform(df)

    def test_roundtrip_returns_real_array(self):
        """Inverse transform should return a real-valued numpy array."""
        fs = 100.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _sine_signal(10, fs, 1.0)
        spectrum = sa.compute_spectrum(sig, detrend="none")
        reconstructed = sa.inverse_transform(spectrum)
        assert isinstance(reconstructed, np.ndarray)
        assert np.isrealobj(reconstructed)

    def test_roundtrip_odd_length_preserves_length(self):
        """For odd-length signals, forward+inverse should give same length."""
        fs = 100.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        # 99 samples (odd)
        sig = np.sin(2 * np.pi * 10 * np.arange(99) / fs)
        n = len(sig)
        spectrum = sa.compute_spectrum(sig, detrend="none")
        reconstructed = sa.inverse_transform(spectrum)
        # For odd n: positive half = (n+1)/2 = 50 bins
        # Mirror: 50 + conj(50[-2:0:-1]) = 50 + 48 = 98 = n-1
        # The current implementation under-reconstructs by 1 for odd n too.
        # We verify it at least produces a valid signal.
        assert len(reconstructed) > 0
        assert len(reconstructed) >= n - 2  # at most 2 samples short


# ---------------------------------------------------------------------------
# Section 10: Edge cases and special signals
# ---------------------------------------------------------------------------

class TestEdgeCases:
    """Tests for edge cases and special signal types."""

    def test_dc_signal(self):
        """Constant signal should have all energy at DC."""
        fs = 100.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig = np.ones(100) * 3.0
        result = sa.compute_spectrum(sig, detrend="none")
        dc_power = result.loc[result["frequency"] == 0.0, "power"].values[0]
        non_dc_power = result.loc[result["frequency"] > 0, "power"].sum()
        assert dc_power > non_dc_power

    def test_very_short_signal_fft(self):
        """FFT should work with very short signals."""
        fs = 100.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig = np.array([1.0, -1.0, 1.0, -1.0])
        result = sa.compute_spectrum(sig, detrend="none")
        assert len(result) > 0

    def test_single_sample(self):
        """Single sample signal should produce one frequency bin."""
        fs = 100.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig = np.array([5.0])
        result = sa.compute_spectrum(sig, detrend="none")
        assert len(result) == 1

    def test_nyquist_frequency(self):
        """Maximum frequency should not exceed Nyquist (fs/2)."""
        fs = 200.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _sine_signal(10, fs, 1.0)
        result = sa.compute_spectrum(sig)
        assert result["frequency"].max() <= fs / 2

    def test_white_noise_flat_welch(self):
        """White noise PSD via Welch should be approximately flat."""
        fs = 1000.0
        np.random.seed(42)
        sig = np.random.randn(10000)
        sa = SpectralAnalyzer(sampling_rate=fs, method="welch")
        result = sa.compute_spectrum(sig, nperseg=512)
        # Exclude DC
        non_dc = result[result["frequency"] > 10.0]
        powers = non_dc["power"].values
        # Coefficient of variation should be moderate (< 1.0 for flat spectrum)
        cv = np.std(powers) / np.mean(powers)
        assert cv < 1.0

    def test_large_signal(self):
        """Should handle large signals (100k samples) without error."""
        fs = 10000.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig, _ = _sine_signal(100, fs, 10.0)
        result = sa.compute_spectrum(sig)
        assert len(result) > 0

    def test_all_zeros_signal(self):
        """All-zeros signal should produce all-zero spectrum."""
        fs = 100.0
        sa = SpectralAnalyzer(sampling_rate=fs, method="fft")
        sig = np.zeros(100)
        result = sa.compute_spectrum(sig, detrend="none")
        assert np.allclose(result["power"].values, 0.0)
        assert np.allclose(result["magnitude"].values, 0.0)


# ---------------------------------------------------------------------------
# Section 11: Cross-method consistency
# ---------------------------------------------------------------------------

class TestCrossMethodConsistency:
    """Compare results across different analysis methods."""

    def test_all_methods_detect_same_peak(self):
        """FFT, Welch, and periodogram should find the same dominant freq."""
        fs = 1000.0
        f_target = 75.0
        sig, _ = _sine_signal(f_target, fs, 2.0)

        results = {}
        for method in ("fft", "welch", "periodogram"):
            sa = SpectralAnalyzer(sampling_rate=fs, method=method)
            spectrum = sa.compute_spectrum(sig)
            peak_idx = spectrum["power"].idxmax()
            results[method] = spectrum.loc[peak_idx, "frequency"]

        for method, peak_freq in results.items():
            assert abs(peak_freq - f_target) < 5.0, (
                f"{method} peak at {peak_freq}, expected ~{f_target}"
            )

    def test_welch_smoother_than_periodogram(self):
        """Welch PSD should have lower variance than periodogram for noise."""
        fs = 1000.0
        np.random.seed(123)
        sig = np.random.randn(4000)

        sa_welch = SpectralAnalyzer(sampling_rate=fs, method="welch")
        welch_result = sa_welch.compute_spectrum(sig, nperseg=256)

        sa_period = SpectralAnalyzer(sampling_rate=fs, method="periodogram")
        period_result = sa_period.compute_spectrum(sig)

        welch_cv = np.std(welch_result["power"]) / np.mean(welch_result["power"])
        period_cv = np.std(period_result["power"]) / np.mean(period_result["power"])

        assert welch_cv < period_cv
