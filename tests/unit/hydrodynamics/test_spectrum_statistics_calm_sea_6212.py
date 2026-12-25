"""spectrum_statistics refuses a spectrum with no periods (#6212).

A calm sea (the zero spectrum ``jonswap(hs=0)`` returns) has m0 = m2 = 0, so
Tz = 2 pi sqrt(m0/m2) is undefined. It is refused with the ValueError that
``energy_period_from_spectrum`` raises, not a ZeroDivisionError.
"""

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
