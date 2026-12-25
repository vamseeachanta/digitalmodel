# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Issue 6002: the one-sided FFT spectrum keeps the Nyquist bin of an even record.

A one-sided spectrum of an N-sample record has bins 0..floor(N/2), i.e.
floor(N/2) + 1 rows. For even N the last bin is fs/2 and is not doubled,
because it has no negative-frequency twin (MathWorks ``fft`` documentation,
``P1 = P2(1:L/2+1)``).
"""

from decimal import Decimal
from fractions import Fraction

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


def _legacy_dc_frame(stored_dc_power):
    """Older FFT PSD of x = [3, 0, 1, 0] at 4 Hz, N = 4.

    X = [4, 2, 4, 2]. Correct one-sided power: DC 4**2/4 = 4, bin 1
    2 * 2**2/4 = 2, Nyquist 4**2/4 = 4. Frames scaled DC by 2/N (power 8,
    magnitude 2) or 1/N (power 4, magnitude 1); psd held power.
    """
    spectrum = _legacy_frame()
    spectrum["fft_complex"] = [4 + 0j, 2 + 0j]
    spectrum["magnitude"] = [stored_dc_power / 4, 1.0]
    spectrum["power"] = [stored_dc_power, 2.0]
    spectrum["psd"] = spectrum["power"]
    return spectrum


@pytest.mark.parametrize("stored_dc_power", [8.0, 4.0])
def test_legacy_psd_frame_is_power_over_fs_with_dc_from_coefficient(
    stored_dc_power,
):
    """Restored psd = power / fs with DC from |X[0]|: [4, 2, 4] / 4 = [1, 0.5, 1].

    Area 2.5 * (4/4 Hz) = 2.5 = mean square of [3, 0, 1, 0] = 10/4.
    """
    analyzer = SpectralAnalyzer(sampling_rate=4)
    kept = analyzer.filter_spectrum(
        _legacy_dc_frame(stored_dc_power), "lowpass", high_freq=2
    )
    signal = analyzer.inverse_transform(kept)
    np.testing.assert_allclose(signal, [3, 0, 1, 0], rtol=0, atol=1e-15)
    np.testing.assert_array_equal(kept["magnitude"], [1.0, 1.0, 1.0])
    np.testing.assert_array_equal(kept["power"], [4.0, 2.0, 4.0])
    np.testing.assert_array_equal(kept["psd"], [1.0, 0.5, 1.0])
    assert kept["psd"].sum() * 1.0 == np.mean(signal**2) == 2.5


@pytest.mark.parametrize("stored_dc_power", [8.0, 4.0])
def test_legacy_psd_frame_lowpass_area_matches_inverse(stored_dc_power):
    """1 Hz low-pass keeps X = [4, 2, 0, 2]: x = 1 + cos(pi n / 2) = [2, 1, 0, 1].

    Mean square (4 + 1 + 0 + 1)/4 = 1.5 = psd area 1 + 0.5 + 0.
    """
    analyzer = SpectralAnalyzer(sampling_rate=4)
    kept = analyzer.filter_spectrum(
        _legacy_dc_frame(stored_dc_power), "lowpass", high_freq=1
    )
    signal = analyzer.inverse_transform(kept)
    np.testing.assert_allclose(signal, [2, 1, 0, 1], rtol=0, atol=1e-15)
    np.testing.assert_array_equal(kept["psd"], [1.0, 0.5, 0.0])
    assert kept["psd"].sum() == pytest.approx(np.mean(signal**2), rel=1e-15)


def test_reviewer_case_alternating_two_zero():
    """x = [2, 0, 2, 0] at 4 Hz, base layout with DC doubled (power 8).

    X[0] = X[2] = 4: each density 4**2/4/4 = 1 per Hz, area 2 = mean square
    (4 + 0 + 4 + 0)/4. At 1 Hz only DC stays: x = [1]*4, area 1.
    """
    analyzer = SpectralAnalyzer(sampling_rate=4)
    legacy = _legacy_psd_frame()
    legacy.loc[0, "fft_complex"] = 4 + 0j
    legacy.loc[0, "magnitude"] = 2.0
    legacy.loc[0, ["power", "psd"]] = 8.0
    kept = analyzer.filter_spectrum(legacy, "lowpass", high_freq=2)
    signal = analyzer.inverse_transform(kept)
    np.testing.assert_allclose(signal, [2, 0, 2, 0], rtol=0, atol=1e-15)
    assert kept["psd"].sum() * (4 / 4) == np.mean(signal**2) == 2.0
    low = analyzer.filter_spectrum(legacy, "lowpass", high_freq=np.int32(1))
    np.testing.assert_allclose(analyzer.inverse_transform(low), [1, 1, 1, 1])
    assert low["psd"].sum() == 1.0


def test_legacy_frame_nan_dc_coefficient_gives_nan_dc_power():
    """A NaN X[0] gives NaN DC magnitude, power and psd; other rows keep theirs."""
    legacy = _legacy_dc_frame(8.0)
    legacy.loc[0, "fft_complex"] = complex(np.nan, 0)
    kept = SpectralAnalyzer(sampling_rate=4).filter_spectrum(
        legacy, "lowpass", high_freq=2
    )
    for column in ("magnitude", "power", "psd"):
        assert np.isnan(kept[column].iloc[0])
    np.testing.assert_array_equal(kept["psd"].iloc[1:], [0.5, 1.0])


def test_legacy_frame_without_coefficient_column_keeps_stored_dc():
    """With no fft_complex column, stored DC power 8 stays: psd 8/4 = 2."""
    legacy = _legacy_dc_frame(8.0).drop(columns="fft_complex")
    restored = SpectralAnalyzer(sampling_rate=4).filter_spectrum(
        legacy, "lowpass", high_freq=2
    )
    assert restored["power"].iloc[0] == 8.0
    assert restored["psd"].iloc[0] == 2.0


@pytest.mark.parametrize(
    "fs", [float("nan"), np.nan, -4.0, np.int32(-4), float("inf")]
)
def test_fft_refuses_non_positive_or_non_finite_rate(fs):
    """Round 5: a NaN rate gave NaN labels and psd, and a -4 Hz rate gave a
    negative psd [-1, -0.5, -1] for [3, 0, 1, 0]. Both must raise."""
    a = SpectralAnalyzer()
    with pytest.raises(ValueError, match="sampling_rate must be finite"):
        a.compute_psd([3, 0, 1, 0], fs, method="fft", detrend="none")


def test_fft_refuses_nan_stored_rate():
    """adapters.py sets 1 / time_step; a NaN time_step gives a NaN rate."""
    a = SpectralAnalyzer(sampling_rate=1.0 / float("nan"), method="fft")
    with pytest.raises(ValueError, match="sampling_rate must be finite"):
        a.compute_spectrum([3, 0, 1, 0, 2], detrend="none")


@pytest.mark.parametrize("fs", [4.0, np.int32(4)])
def test_fft_positive_rate_still_works(fs):
    """[3, 0, 1, 0] at 4 Hz: power [4, 2, 4] / 4 Hz -> psd [1, 0.5, 1]."""
    s = SpectralAnalyzer().compute_psd(
        [3, 0, 1, 0], fs, method="fft", detrend="none")
    np.testing.assert_allclose(s["psd"], [1.0, 0.5, 1.0])
    np.testing.assert_allclose(s["frequency"], [0.0, 1.0, 2.0])


@pytest.mark.parametrize("stored_dc_power", [4.0, 8.0])
def test_resorted_legacy_frame_scales_dc_row_by_frequency(stored_dc_power):
    """Round 6: [3, 0, 1, 0] at 4 Hz, older frame re-sorted by power.

    Sorting puts the 1 Hz row first. X[1] = 2 gives magnitude 2*2/4 = 1,
    power 2*2**2/4 = 2 and psd 2/4 = 0.5; DC X[0] = 4 gives 4/4 = 1,
    4**2/4 = 4 and psd 1. Taking row 0 as DC gave 0.5 / 1.0 / 0.25 at 1 Hz.
    """
    legacy = _legacy_dc_frame(stored_dc_power).sort_values("power")
    assert legacy["frequency"].iloc[0] == 1.0
    kept = SpectralAnalyzer(sampling_rate=4).filter_spectrum(
        legacy, "lowpass", high_freq=2
    )
    one = kept[kept["frequency"] == 1.0].iloc[0]
    assert (one["magnitude"], one["power"], one["psd"]) == (1.0, 2.0, 0.5)
    dc = kept[kept["frequency"] == 0.0].iloc[0]
    assert (dc["magnitude"], dc["power"], dc["psd"]) == (1.0, 4.0, 1.0)
    assert kept["psd"].sum() * 1.0 == 2.5  # mean square 10/4


@pytest.mark.parametrize(
    "fs",
    [True, np.bool_(True), 4 + 0j, "4", np.timedelta64(4, "s"),
     np.datetime64("NaT")],
)
def test_fft_refuses_non_real_rate(fs):
    """Booleans, complex, text, timedeltas and dates are not a rate."""
    with pytest.raises(TypeError, match="sampling_rate must be a real scalar"):
        SpectralAnalyzer().compute_psd(
            [3, 0, 1, 0], fs, method="fft", detrend="none")


@pytest.mark.parametrize("fs", [Fraction(4), Decimal(4), np.float32(4)])
def test_fft_accepts_other_real_rate_types(fs):
    """Fraction was accepted on main; psd [4, 2, 4] / 4 = [1, 0.5, 1]."""
    s = SpectralAnalyzer().compute_psd(
        [3, 0, 1, 0], fs, method="fft", detrend="none")
    np.testing.assert_allclose(s["psd"], [1.0, 0.5, 1.0])


def test_refused_rate_restores_analyzer_method():
    """A refused -4 Hz rate on a welch analyzer leaves the method as welch."""
    a = SpectralAnalyzer(method="welch")
    with pytest.raises(ValueError):
        a.compute_psd([3, 0, 1, 0], -4, method="fft", detrend="none")
    assert a.method == "welch"


def test_legacy_frame_without_frequency_column_still_inverts():
    """With no labels no row is DC; the inverse of X = [4, 2, 4, 2] is [3, 0, 1, 0]."""
    legacy = _legacy_dc_frame(8.0).drop(columns="frequency")
    signal = SpectralAnalyzer(sampling_rate=4).inverse_transform(legacy)
    np.testing.assert_allclose(signal, [3, 0, 1, 0], rtol=0, atol=1e-15)
