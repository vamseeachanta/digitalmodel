# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Issue 6002: the one-sided FFT spectrum keeps the Nyquist bin of an even record.

A one-sided spectrum of an N-sample record has bins 0..floor(N/2), i.e.
floor(N/2) + 1 rows. For even N the last bin is fs/2 and is not doubled,
because it has no negative-frequency twin (MathWorks ``fft`` documentation,
``P1 = P2(1:L/2+1)``).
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


@pytest.mark.parametrize("dtype", [np.float64, np.int32])
def test_inclusive_cutoff_at_inexact_nyquist_keeps_the_row(dtype):
    """N = 22, fs = 100 Hz: fftfreq gives 11 * (1 / (22 * 0.01)) = 50.00000000000001.

    The row is labelled exactly fs/2 = 50 Hz, so an inclusive 50 Hz low-pass
    keeps X[11] = 22 and the inverse returns the input (-1)**n.
    """
    analyzer = SpectralAnalyzer(sampling_rate=100)
    signal = ((-1) ** np.arange(22)).astype(dtype)
    spectrum = analyzer.compute_spectrum(signal, detrend="none")
    assert spectrum["frequency"].iloc[-1] == 50.0
    filtered = analyzer.filter_spectrum(spectrum, "lowpass", high_freq=50)
    np.testing.assert_allclose(
        analyzer.inverse_transform(filtered), signal, rtol=0, atol=1e-12
    )


def _legacy_frame(fft_length=4, coefficient=4 + 0j):
    """Older layout of x = [1, -1, 1, -1]: N/2 rows plus X[2] = 4 in attrs."""
    spectrum = pd.DataFrame(
        {
            "frequency": [0.0, 1.0],
            "fft_complex": [0j, 0j],
            "power": [0.0, 0.0],
            "magnitude": [0.0, 0.0],
            "phase": [0.0, 0.0],
        }
    )
    spectrum.attrs.update(
        fft_length=fft_length,
        nyquist_coefficient=coefficient,
        nyquist_frequency=2.0,
    )
    return spectrum


@pytest.mark.parametrize("fft_length", [4, np.int32(4), np.int64(4)])
def test_legacy_frame_inverse_keeps_stored_nyquist(fft_length):
    """x[n] = (-1)**n = X[2] (-1)**n / 4 with X[2] = 4."""
    restored = SpectralAnalyzer().inverse_transform(_legacy_frame(fft_length))
    np.testing.assert_allclose(restored, [1, -1, 1, -1], rtol=0, atol=1e-15)


def test_legacy_frame_lowpass_removes_stored_nyquist():
    """A 1 Hz low-pass removes the 2 Hz bin, so the inverse is four zeros."""
    analyzer = SpectralAnalyzer(sampling_rate=4)
    filtered = analyzer.filter_spectrum(_legacy_frame(), "lowpass", high_freq=1)
    assert len(filtered) == 3
    assert filtered["frequency"].iloc[-1] == 2.0
    assert filtered["fft_complex"].iloc[-1] == 0
    assert filtered["power"].iloc[-1] == 0
    assert "nyquist_coefficient" not in filtered.attrs
    np.testing.assert_allclose(
        analyzer.inverse_transform(filtered), np.zeros(4), rtol=0, atol=0
    )


def test_legacy_frame_restored_row_uses_current_scaling():
    """Unfiltered: |X[2]| = 4, magnitude 4/4 = 1, power 4**2/4 = 4."""
    analyzer = SpectralAnalyzer(sampling_rate=4)
    kept = analyzer.filter_spectrum(_legacy_frame(), "lowpass", high_freq=2)
    assert kept["magnitude"].iloc[-1] == 1.0
    assert kept["power"].iloc[-1] == 4.0
    assert kept["fft_complex"].iloc[-1] == 4 + 0j


def test_legacy_frame_with_nan_coefficient_propagates_nan():
    restored = SpectralAnalyzer().inverse_transform(
        _legacy_frame(coefficient=complex(np.nan, 0))
    )
    assert np.isnan(restored).all()


def test_fft_psd_is_density_per_hz_at_nonunit_rate():
    """N = fs = 16, x = 2(-1)**n: X[8] = 32.

    power = 32**2 / 16 = 64 and sum(power) / N = 4 = mean square.
    psd = power / fs = 64 / 16 = 4 per Hz and sum(psd) * df = 4 * 1 = 4.
    """
    analyzer = SpectralAnalyzer(sampling_rate=16)
    signal = 2.0 * (-1.0) ** np.arange(16)
    psd = analyzer.compute_psd(signal, method="fft", detrend="none")
    df = 16 / 16
    assert psd["power"].iloc[-1] == pytest.approx(64.0, rel=1e-12)
    assert psd["psd"].iloc[-1] == pytest.approx(4.0, rel=1e-12)
    assert psd["power"].sum() / 16 == pytest.approx(4.0, rel=1e-12)
    assert psd["psd"].sum() * df == pytest.approx(np.mean(signal**2), rel=1e-12)


def test_fft_psd_area_at_non_integer_spacing():
    """N = 10, fs = 25 Hz, x = 3 cos(2 pi 5 n / 10): bin 5 is the 12.5 Hz Nyquist.

    X[5] = 30, power = 900/10 = 90, mean square 9, df = 2.5 Hz,
    psd = 90/25 = 3.6 per Hz and 3.6 * 2.5 = 9.
    """
    analyzer = SpectralAnalyzer(sampling_rate=25)
    signal = 3 * np.cos(np.pi * np.arange(10))
    psd = analyzer.compute_psd(signal, method="fft", detrend="none")
    assert psd["psd"].iloc[-1] == pytest.approx(3.6, rel=1e-12)
    assert psd["psd"].sum() * 2.5 == pytest.approx(9.0, rel=1e-12)


@pytest.mark.parametrize("n", [8, 9])
def test_dc_bin_is_not_doubled(n):
    """n ones: X[0] = n, magnitude n/n = 1, power n**2/n = n, sum(power)/n = 1."""
    spectrum = _fft(np.ones(n, dtype=np.int32))
    assert spectrum["magnitude"].iloc[0] == pytest.approx(1.0, rel=1e-15)
    assert spectrum["power"].iloc[0] == pytest.approx(float(n), rel=1e-15)
    assert spectrum["power"].sum() / n == pytest.approx(1.0, rel=1e-15)


def _fft_psd_16():
    analyzer = SpectralAnalyzer(sampling_rate=16)
    psd = analyzer.compute_psd(
        2.0 * (-1.0) ** np.arange(16), method="fft", detrend="none"
    )
    return analyzer, psd


def test_lowpass_clears_fft_psd_at_rejected_nyquist_row():
    """N = fs = 16, x = 2(-1)**n: psd at 8 Hz is 32**2/(16*16) = 4 per Hz.

    A 7 Hz low-pass removes X[8], so the filtered density there is
    |0|**2/(16*16) = 0, the inverse is zero and sum(psd) * 1 Hz = 0.
    The input frame is not changed.
    """
    analyzer, psd = _fft_psd_16()
    before = psd.copy()
    filtered = analyzer.filter_spectrum(psd, "lowpass", high_freq=7)

    assert filtered["power"].iloc[-1] == filtered["fft_complex"].iloc[-1] == 0
    np.testing.assert_allclose(analyzer.inverse_transform(filtered), 0, atol=1e-12)
    assert filtered["psd"].iloc[-1] == 0
    assert filtered["psd"].sum() * 1.0 == 0
    pd.testing.assert_frame_equal(psd, before)
    assert psd["psd"].iloc[-1] == pytest.approx(4.0, rel=1e-12)


def test_filter_keeps_fft_psd_at_retained_nyquist_row():
    """An inclusive 8 Hz low-pass keeps the 8 Hz row at 4 per Hz."""
    analyzer, psd = _fft_psd_16()
    filtered = analyzer.filter_spectrum(psd, "lowpass", high_freq=8)
    assert filtered["psd"].iloc[-1] == pytest.approx(4.0, rel=1e-12)
    assert filtered["psd"].sum() * 1.0 == pytest.approx(4.0, rel=1e-12)


def test_cached_fft_psd_is_cleared_when_filtered():
    """filter_spectrum() with no frame uses last_spectrum, the same PSD frame."""
    analyzer, psd = _fft_psd_16()
    filtered = analyzer.filter_spectrum(filter_type="lowpass", high_freq=7)
    assert filtered["psd"].iloc[-1] == 0
    assert analyzer.last_spectrum["psd"].iloc[-1] == pytest.approx(4.0, rel=1e-12)


def test_filter_psd_nan_row_rejected_and_kept():
    """A NaN density is set to 0 when rejected and stays NaN when kept."""
    analyzer, psd = _fft_psd_16()
    psd.loc[psd.index[-1], "psd"] = np.nan
    rejected = analyzer.filter_spectrum(psd, "lowpass", high_freq=np.int32(7))
    kept = analyzer.filter_spectrum(psd, "lowpass", high_freq=np.int32(8))
    assert rejected["psd"].iloc[-1] == 0
    assert np.isnan(kept["psd"].iloc[-1])


def _legacy_psd_frame():
    """Older FFT PSD of x = [1, -1, 1, -1] at 4 Hz: psd held power, not density."""
    spectrum = _legacy_frame()
    spectrum["psd"] = spectrum["power"]
    return spectrum


def test_legacy_psd_frame_restored_row_is_density():
    """|X[2]| = 4: power 4**2/4 = 4, fs = 2 * 2 Hz = 4, psd 4/4 = 1 per Hz.

    The kept endpoint integrates to 1 * (4/4 Hz) = 1 = mean square.
    """
    analyzer = SpectralAnalyzer(sampling_rate=4)
    legacy = _legacy_psd_frame()
    kept = analyzer.filter_spectrum(legacy, "lowpass", high_freq=2)
    assert kept["psd"].iloc[-1] == 1.0
    assert kept["psd"].sum() * 1.0 == 1.0
    assert "psd" in legacy.columns and len(legacy) == 2

    rejected = analyzer.filter_spectrum(legacy, "lowpass", high_freq=1)
    assert rejected["psd"].iloc[-1] == 0


def test_legacy_psd_frame_whole_column_is_power_over_fs():
    """Old FFT psd rows held power; restored, every row is power / fs.

    Stored power [8, 2] at fs = 4 Hz becomes psd [2, 0.5]; the Nyquist row
    adds 4/4 = 1.
    """
    legacy = _legacy_psd_frame()
    legacy["power"] = [8.0, 2.0]
    legacy["psd"] = [8.0, 2.0]
    kept = SpectralAnalyzer(sampling_rate=4).filter_spectrum(
        legacy, "lowpass", high_freq=2
    )
    np.testing.assert_array_equal(kept["psd"], [2.0, 0.5, 1.0])
