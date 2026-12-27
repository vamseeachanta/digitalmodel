"""window_averaged_fft power is a one-sided PSD (#6160).

Each window's density is 2|X_w|^2 / (fs * sum(w^2)), with the DC bin and
the even-window Nyquist bin not doubled, averaged over windows. This is
``scipy.signal.welch(..., scaling='density')`` with no detrending (SciPy
reference, ``welch`` and ``periodogram``). With a boxcar window its area
sum(power) * df equals the mean square of the windows (Parseval).
"""

import numpy as np
import pytest
import scipy.signal

from digitalmodel.signal_processing.signal_analysis.core.spectral import (
    SpectralAnalyzer,
)


def _wfft(signal, window_size, fs, window="boxcar", overlap=0.0):
    return SpectralAnalyzer(sampling_rate=fs).window_averaged_fft(
        signal, window_size=window_size, overlap=overlap, window_function=window
    )


@pytest.mark.parametrize("window", [
    "hann", "boxcar", "hamming", ("kaiser", 8.6),
    ("taylor", 4, 30, False), ("exponential", None, 2.0),
])
@pytest.mark.parametrize("window_size, overlap", [(64, 0.5), (63, 0.0), (64, 0.75)])
def test_power_matches_welch_density(window, window_size, overlap):
    rng = np.random.default_rng(6160)
    sig = rng.standard_normal(1000)
    fs = 25.0
    spec = _wfft(sig, window_size, fs, window=window, overlap=overlap)
    step = int(window_size * (1 - overlap))
    freq, psd = scipy.signal.welch(
        sig, fs=fs, window=window, nperseg=window_size,
        noverlap=window_size - step, detrend=False, scaling="density",
    )
    assert spec["frequency"].to_numpy() == pytest.approx(freq, rel=1e-12, abs=0)
    assert spec["power"].to_numpy() == pytest.approx(psd, rel=1e-10, abs=0)


def test_boxcar_tone_hand_values():
    # N = fs = 32, A = 3 on bin 4: |X[4]| = N*A/2 = 48, df = 1 Hz.
    # Density 2*48**2 / (32*32) = 4.5 = A**2/2 per Hz; the old 2|X|^2/N
    # gave 144.
    k = np.arange(64)
    spec = _wfft(3 * np.sin(2 * np.pi * 4 * k / 32), 32, fs=32)
    assert spec["power"].iloc[4] == pytest.approx(4.5, rel=1e-12, abs=0)
    assert spec["power"].sum() * 1.0 == pytest.approx(4.5, rel=1e-12, abs=0)


def test_hann_area_equals_mean_square():
    # Periodic Hann, N = fs = 256, A = 4 on bin 16: densities 4/3, 16/3,
    # 4/3 at bins 15..17 (sum(w^2) = 3N/8 = 96), area 8 = A**2/2.
    k = np.arange(1024)
    sig = 4 * np.sin(2 * np.pi * 16 * k / 256)
    spec = _wfft(sig, 256, fs=256, window="hann")
    assert spec["power"].iloc[15:18].to_numpy() == pytest.approx(
        [4 / 3, 16 / 3, 4 / 3], rel=1e-9, abs=0
    )
    assert spec["power"].sum() * 1.0 == pytest.approx(8.0, rel=1e-12, abs=0)


def test_dc_and_nyquist_not_doubled():
    # Constant 3, N = 64, fs = 10: |X0| = 192, density 192**2/(10*64) = 57.6,
    # and 57.6 * df (10/64) = 9 = mean square.
    spec = _wfft(np.full(512, 3.0), 64, fs=10.0, overlap=0.5)
    assert spec["power"].iloc[0] == pytest.approx(57.6, rel=1e-12, abs=0)
    # 3*(-1)**n, N = 16, fs = 8: |X8| = 48, density 48**2/(8*16) = 18.
    alt = _wfft(3.0 * (-1.0) ** np.arange(64), 16, fs=8.0)
    assert alt["power"].iloc[-1] == pytest.approx(18.0, rel=1e-12, abs=0)


def test_power_scales_inversely_with_sampling_rate():
    sig = np.sin(2 * np.pi * np.arange(512) / 16)
    low = _wfft(sig, 64, fs=10.0)
    high = _wfft(sig, 64, fs=20.0)
    assert high["power"].to_numpy() == pytest.approx(
        low["power"].to_numpy() / 2, rel=1e-12, abs=1e-300
    )


def test_numpy_integer_inputs_match_float():
    sig = (3 * (-1) ** np.arange(64)).astype(np.int32)
    ref = _wfft(sig.astype(float), 16, fs=8.0, window="hann")
    out = _wfft(sig, np.int32(16), fs=np.int32(8), window="hann")
    assert out["power"].to_numpy() == pytest.approx(
        ref["power"].to_numpy(), rel=1e-12, abs=0
    )
    # Hann sum(w) = 8, sum(w^2) = 6: |X8| = 24, density 24**2/(8*6) = 12.
    assert out["power"].iloc[-1] == pytest.approx(12.0, rel=1e-12, abs=0)


def test_nan_sample_and_all_nan_signal():
    sig = np.sin(np.arange(128.0))
    sig[5] = np.nan
    spec = _wfft(sig, 32, fs=4.0)
    assert np.isnan(spec["power"]).all()
    assert np.isfinite(spec["frequency"]).all()
    missing = _wfft(np.full(128, np.nan), 32, fs=4.0)
    assert len(missing) == 17
    assert np.isnan(missing["power"]).all()


def test_nan_only_propagates_from_samples_in_complete_windows():
    # N = 8 on 9 samples: one complete window, sample 8 is discarded (as Welch).
    # Boxcar DC density 8**2/(fs*N) = 64/64 = 1; other bins are zero.
    tail = _wfft([1.0] * 8 + [np.nan], 8, 8)
    assert np.isfinite(tail["power"]).all()
    assert tail["power"].iloc[0] == pytest.approx(1.0, rel=1e-12)
    # Default periodic Hann: sum(w) = 4, sum(w^2) = 3, DC 4**2/(8*3) = 2/3.
    hann = SpectralAnalyzer(8).window_averaged_fft([1.0] * 8 + [np.nan], 8)
    assert hann["power"].iloc[0] == pytest.approx(2 / 3, rel=1e-12)
    # The last included sample does reach every bin.
    last = _wfft([1.0] * 7 + [np.nan, 1.0], 8, 8)
    assert np.isnan(last["power"]).all() and np.isnan(last["magnitude"]).all()


@pytest.mark.parametrize("overlap", [-0.125, False, 1.0, np.inf, 0.99])
def test_invalid_overlap_or_zero_step_is_refused(overlap):
    with pytest.raises((TypeError, ValueError), match="overlap"):
        _wfft(np.ones(16), 8, 8, overlap=overlap)


def test_one_sample_step_at_decimal_overlap():
    # N=10, 90% overlap gives two windows with sums 9 and 20.
    spec = _wfft([0] + [1] * 9 + [11], 10, 10, overlap=0.9)
    assert spec.power.iloc[0] == pytest.approx((9**2 + 20**2) / (2 * 100))


def test_exact_sample_overlap_keeps_the_last_sample():
    # 25 * 0.56 = 14 shared samples. Only the block starting at 11 sees 25.
    spec = _wfft([0] * 35 + [25], 25, 25, overlap=0.56)
    assert spec.power.iloc[0] == pytest.approx(25**2 / (2 * 25**2))


def test_real_object_samples_keep_dc_and_propagate_nan():
    samples = np.array([1, np.float32(2), np.int64(3), 4.0], dtype=object)
    spec = _wfft(samples, 4, 4)
    assert spec.power.iloc[0] == pytest.approx(10**2 / (4 * 4))
    assert spec.magnitude.iloc[0] == pytest.approx(10 / 4)
    samples[0] = np.nan
    assert _wfft(samples, 4, 4).power.isna().all()


@pytest.mark.parametrize("size", [True, np.bool_(True), 2.5, 0, np.inf, 10**100])
def test_invalid_window_size_is_refused_before_allocation(size):
    with pytest.raises((TypeError, ValueError), match="window_size|too short"):
        _wfft(np.ones(8), size, 8, window="hann")


@pytest.mark.parametrize("window", [False, np.nan, -1, 0, np.inf, 8.6])
def test_window_name_cannot_silently_select_kaiser(window):
    with pytest.raises(TypeError, match="window_function"):
        _wfft(np.ones(8), 8, 8, window=window)


@pytest.mark.parametrize("window", [
    "8.6", (), (True, 1), ("kaiser", True), ("kaiser", np.nan),
    ("kaiser", np.array(True)), ("kaiser", np.ones(9)),
    ("kaiser", 1e308), ("general_cosine", [0.0, 0.0]),
])
def test_invalid_window_is_refused_even_with_missing_samples(window):
    with pytest.raises((TypeError, ValueError), match="window_function"):
        _wfft(np.full(8, np.nan), 8, 8, window=window)


@pytest.mark.parametrize("scale", [1e-300, 1e300])
def test_window_scale_cancels_in_the_density(scale):
    # A single cosine-series coefficient gives a constant window. For DC
    # with N = fs, (N * scale)**2 / (fs * N * scale**2) = 1 per Hz.
    spec = _wfft(np.ones(8), 8, 8, window=("general_cosine", [scale]))
    assert spec.power.iloc[0] == pytest.approx(1.0)
    assert spec.magnitude.iloc[0] == pytest.approx(1.0)


@pytest.mark.parametrize("samples", [
    [True, False], [1, True], [1, 1j], [1, np.inf],
    [1, np.array(True)], [1, np.ma.masked],
    np.array([1, True], dtype=object), np.array([1, "2"], dtype=object),
    np.array([1, None], dtype=object), np.array([1, 2j], dtype=object),
    np.ma.array([1, 2], mask=[False, True]),
])
def test_one_sided_density_requires_real_samples(samples):
    with pytest.raises((TypeError, ValueError), match="signal"):
        _wfft(samples, 2, 2)


@pytest.mark.parametrize("amplitude, fs, expected", [
    (1.0, 1e308, 8e-308),
    (1e154, 8.0, 1e308),
    (1e-160, 1e-308, 8e-12),
])
def test_extreme_finite_scales_preserve_dc_density(amplitude, fs, expected):
    # Two identical boxcars, DC = (N*A)**2/(fs*N) = N*A**2/fs.
    spec = _wfft(np.full(16, amplitude), 8, fs)
    assert spec.frequency.iloc[-1] == pytest.approx(fs / 2, rel=1e-12, abs=0)
    assert spec.power.iloc[0] == pytest.approx(expected, rel=1e-12, abs=0)
    assert spec.magnitude.iloc[0] == pytest.approx(amplitude, rel=1e-12, abs=0)


def test_unrepresentable_density_is_refused():
    with pytest.raises(ValueError, match="signal"):
        _wfft(np.full(8, 1e308), 8, 8)


def test_unrepresentable_frequency_spacing_is_refused():
    with pytest.raises(ValueError, match="sampling_rate"):
        _wfft(np.zeros(8), 8, np.nextafter(0.0, 1.0))
