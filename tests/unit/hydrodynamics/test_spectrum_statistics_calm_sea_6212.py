"""spectrum_statistics refuses a spectrum with no periods (#6212).

A calm sea (the zero spectrum ``jonswap(hs=0)`` returns) has m0 = m2 = 0, so
Tz = 2 pi sqrt(m0/m2) is undefined. It is refused with the ValueError that
``energy_period_from_spectrum`` raises, not a ZeroDivisionError.
"""

import warnings

import numpy as np
import pytest

from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

WS = WaveSpectra()
W = np.linspace(0.02, 9.42, 200)


@pytest.mark.parametrize("method", ["spectrum_statistics", "zero_crossing_period_from_spectrum"])
def test_calm_sea_raises_value_error_naming_m0(method):
    with pytest.raises(ValueError, match="zero-energy spectrum"):
        getattr(WS, method)(W, np.zeros(200))


def test_jonswap_hs_zero_spectrum_is_refused():
    w, s = WS.jonswap(hs=0.0, tp=10.0)
    assert not s.any()
    with pytest.raises(ValueError, match="m0 = 0"):
        WS.spectrum_statistics(w, s)


@pytest.mark.parametrize("method", ["spectrum_statistics", "zero_crossing_period_from_spectrum"])
def test_energy_only_at_zero_frequency_is_refused(method):
    # m0 = 0.5 but m2 = 0: no zero crossings, Tz undefined.
    with pytest.raises(ValueError, match="m2 = 0"):
        getattr(WS, method)(np.array([0.0, 1.0]), np.array([1.0, 0.0]))


def test_smallest_nonzero_spectrum_still_gives_statistics():
    # One small bin (Hs of about 1 micrometre) is a valid sea state.
    s = np.zeros(200)
    s[100] = 1e-12
    stats = WS.spectrum_statistics(W, s)
    assert stats["m0"] > 0.0 and np.isfinite(stats["Tz_s"])
    assert stats["Tp_s"] == pytest.approx(2 * np.pi / W[100], rel=1e-12)


def test_regular_sea_state_unchanged():
    w, s = WS.jonswap(hs=3.5, tp=10.0)
    stats = WS.spectrum_statistics(w, s)
    assert stats["Hs_m"] == pytest.approx(3.5, rel=1e-9)
    assert stats["Tp_s"] == pytest.approx(10.0, rel=0.02)


def test_int32_arrays_are_accepted():
    w = np.array([1, 2, 3], dtype=np.int32)
    s = np.array([0, 1, 0], dtype=np.int32)
    stats = WS.spectrum_statistics(w, s)
    assert stats["m0"] == pytest.approx(1.0)
    assert stats["Tp_s"] == pytest.approx(np.pi)


GOOD_W = np.array([1.0, 2.0, 3.0])
GOOD_S = np.array([0.5, 1.0, 0.25])
BAD = {
    "nan": np.array([1.0, np.nan, 3.0]),
    "inf": np.array([1.0, np.inf, 3.0]),
    "negative": np.array([1.0, -2.0, 3.0]),
    "bool": np.array([True, True, False]),
    "bool-cell": [1.0, True, 3.0],
    "numpy-bool-cell": [1.0, np.bool_(True), 3.0],
    "masked": np.ma.array([1.0, 2.0, 3.0], mask=[0, 1, 0]),
    "complex": np.array([1.0, 2.0 + 1j, 3.0]),
    "none": None,
    "none-cell": [1.0, None, 3.0],
    "timedelta": np.array([1, 2, 3], dtype="timedelta64[s]"),
    "datetime": np.array(["2026-01-01"] * 3, dtype="datetime64[D]"),
    "text": np.array(["1", "2", "3"]),
    "malformed-text": ["1.0", "x", "3.0"],
}


@pytest.mark.parametrize("method", ["spectrum_statistics", "zero_crossing_period_from_spectrum"])
@pytest.mark.parametrize("bad", BAD.values(), ids=BAD.keys())
@pytest.mark.parametrize("which", ["frequencies", "spectrum"])
def test_bad_input_is_refused(which, bad, method):
    args = {"frequencies": GOOD_W, "spectrum": GOOD_S, which: bad}
    with pytest.raises(ValueError):
        getattr(WS, method)(args["frequencies"], args["spectrum"])


def test_zero_crossing_period_matches_statistics():
    w, s = WS.jonswap(hs=3.5, tp=10.0)
    assert WS.zero_crossing_period_from_spectrum(w, s) == pytest.approx(
        WS.spectrum_statistics(w, s)["Tz_s"], rel=1e-12)


@pytest.mark.parametrize("w, s", [
    (np.array([1.0, 2.0, 3.0]), np.array([0.5, 1.0])),     # length mismatch
    (np.array([[1.0, 2.0]]), np.array([[0.5, 1.0]])),      # not 1-D
    (np.array([1.0]), np.array([1.0])),                     # one point, no band
])
def test_malformed_shapes_are_refused(w, s):
    with pytest.raises(ValueError):
        WS.spectrum_statistics(w, s)


def test_two_points_is_the_smallest_band_and_peak_at_either_end():
    w = np.array([1.0, 2.0])
    first = WS.spectrum_statistics(w, np.array([1.0, 0.0]))
    last = WS.spectrum_statistics(w, np.array([0.0, 1.0]))
    assert first["m0"] == pytest.approx(0.5) and first["Tp_s"] == pytest.approx(2 * np.pi)
    assert last["m0"] == pytest.approx(0.5) and last["Tp_s"] == pytest.approx(np.pi)
    assert WS.zero_crossing_period_from_spectrum(w, np.array([1.0, 1.0])) == pytest.approx(
        2 * np.pi * np.sqrt(1.0 / 2.5), rel=1e-12)  # trapezoid m2 = (1 + 4)/2


def _one_bin(k, value):
    s = np.zeros(200)
    s[k] = value
    return W, s


@pytest.mark.parametrize("w, s", [
    (np.array([1.0, 2.0]), np.array([1e-308, 0.0])),  # m0 = m2 = m4 = 5e-309
    _one_bin(100, 1e-300),
    _one_bin(100, 1e-170),
], ids=["1e-308-two-points", "1e-300-one-bin", "1e-170-one-bin"])
def test_tiny_spectrum_gives_width_not_zero_division(w, s):
    # m2**2 and m0*m4 underflow to 0.0; the old expression was 0.0/0.0 (#6212).
    # One bin at w_k has m_n = a*w_k**n*dw, so m2**2/(m0*m4) = 1: width 0 and
    # Tz = 2*pi/w_k, up to rounding of the subnormal moments.
    stats = WS.spectrum_statistics(w, s)
    k = int(np.argmax(s))
    assert stats["spectral_width"] == pytest.approx(0.0, abs=1e-7)
    assert stats["Tz_s"] == pytest.approx(2 * np.pi / w[k], rel=1e-6)
    assert stats["Tp_s"] == pytest.approx(2 * np.pi / w[k], rel=1e-12)


def test_width_underflow_of_m4_alone_is_nan_not_an_error():
    # w = [1e-100, 1], s = [1, 0]: m0 = 0.5, m2 = 5e-201 and m4 = 5e-401
    # underflows to 0.0, so the width cannot be formed in floats.
    stats = WS.spectrum_statistics(np.array([1e-100, 1.0]), np.array([1.0, 0.0]))
    assert stats["m4"] == 0.0 and np.isnan(stats["spectral_width"])
    assert stats["Tz_s"] == pytest.approx(2 * np.pi * np.sqrt(0.5 / stats["m2"]))


def test_jonswap_width_is_bit_for_bit_the_published_expression():
    w, s = WS.jonswap(hs=3.5, tp=10.0)
    st = WS.spectrum_statistics(w, s)
    assert st["spectral_width"] == np.sqrt(1 - st["m2"] ** 2 / (st["m0"] * st["m4"]))


def test_single_bin_width_rounding_below_zero_is_clipped_not_nan():
    # One bin at w_1 of a 200-point grid: m_n = a*w_1**n*dw, so the true
    # ratio m2**2/(m0*m4) is 1 and the true width is 0. The trapezoid moments
    # round the ratio to 1 + 2.2e-16, which made sqrt return NaN (#7277 s1).
    w = np.linspace(0.02, 9.42, 200)
    s = np.zeros(200)
    s[1] = 1.0
    with warnings.catch_warnings():
        warnings.simplefilter("error")  # no "invalid value encountered in sqrt"
        stats = WS.spectrum_statistics(w, s)
    assert stats["spectral_width"] == 0.0
    assert stats["Tz_s"] == pytest.approx(2 * np.pi / w[1], rel=1e-12)


def test_no_single_bin_or_two_point_input_gives_nan_width():
    w = np.linspace(0.02, 9.42, 200)
    for k in range(200):
        s = np.zeros(200)
        s[k] = 1.0
        stats = WS.spectrum_statistics(w, s)
        assert 0.0 <= stats["spectral_width"] < 1e-7, k
    for k in range(199):
        stats = WS.spectrum_statistics(w[k:k + 2], np.array([1.0, 0.0]))
        assert stats["spectral_width"] == pytest.approx(0.0, abs=1e-7), k


def test_overflow_width_stays_nan_not_clipped_to_zero():
    # m0*m4 overflows to inf and m2**2 to inf: the ratio is inf/inf = NaN.
    # np.maximum keeps that NaN; the builtin max(0.0, nan) would return 0.0.
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)
        stats = WS.spectrum_statistics(np.array([1e80, 2e80]), np.array([1e200, 1e200]))
    assert np.isnan(stats["spectral_width"])


def test_int32_single_bin_width_is_zero():
    w = np.arange(1, 201, dtype=np.int32)
    s = np.zeros(200, dtype=np.int32)
    s[5] = 1
    assert 0.0 <= WS.spectrum_statistics(w, s)["spectral_width"] < 1e-7


def test_width_for_nonzero_subnormal_products():
    # Trapezoid weights times unscaled density are 3/40, 1/2 and 1/10.
    # Thus (m0, m2, m4) = (27/40, 119/160, 647/640) times the same scale.
    # Squaring that scale leaves nonzero subnormals with little precision.
    s = np.array([0.3, 1.0, 0.4]) * 2.0**-530
    stats = WS.spectrum_statistics(np.array([0.5, 1.0, 1.5]), s)
    assert 0 < stats["m2"] ** 2 < np.finfo(float).tiny
    assert stats["spectral_width"] == pytest.approx(np.sqrt(3308 / 17469), rel=1e-13)
