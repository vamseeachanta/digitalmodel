# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Input domain of the FFT path of SpectralAnalyzer (#6002 follow-up, PR 6095).

The Nyquist row and the one-sided PSD are on main (#6000). These checks
cover what this PR adds on top: the sampling rate of every method is
checked with digitalmodel.common.validate (non-real rates raise TypeError),
and compute_psd puts the analyzer's method back when an input is refused.
The detrend check is main's (#7847). NaN and infinite samples are not
checked: with detrend 'none' or 'mean' they propagate, as main's #5994 and
#6000 tests require; with the default 'linear', scipy raises ValueError.

Reference record: x = [3, 0, 1, 0] at 4 Hz, detrend 'none'. X = [4, 2, 4]
for bins 0, 1 Hz and 2 Hz (Nyquist). PSD = [4**2 / (4 * 4),
2 * 2**2 / (4 * 4), 4**2 / (4 * 4)] = [1, 0.5, 1] per Hz; its area
(1 + 0.5 + 1) * 4 / 4 = 2.5 equals the mean square (9 + 1) / 4.
"""

import datetime
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.core.spectral import (
    SpectralAnalyzer,
)

RECORD = [3.0, 0.0, 1.0, 0.0]
EXPECTED_PSD = [1.0, 0.5, 1.0]

NON_REAL_RATES = [
    True,
    np.bool_(True),
    4 + 0j,
    "4",
    "four",
    np.timedelta64(4, "s"),
    np.datetime64("NaT"),
    datetime.timedelta(seconds=4),
    datetime.datetime(2026, 12, 25),
    np.array([4.0]),
]


def _psd(fs=None, analyzer_fs=None, signal=RECORD, **kwargs):
    kwargs.setdefault("detrend", "none")
    return SpectralAnalyzer(sampling_rate=analyzer_fs).compute_psd(
        signal, fs, method="fft", **kwargs
    )


@pytest.mark.parametrize("fs", NON_REAL_RATES, ids=repr)
def test_non_real_rate_argument_raises_type_error(fs):
    """Main took True as 1 Hz (psd [4, 2, 4]) and timedelta64 as ValueError."""
    with pytest.raises(TypeError, match="sampling_rate must be a real scalar"):
        _psd(fs)


@pytest.mark.parametrize("fs", NON_REAL_RATES, ids=repr)
def test_non_real_analyzer_rate_raises_type_error(fs):
    with pytest.raises(TypeError, match="sampling_rate must be a real scalar"):
        _psd(analyzer_fs=fs)


@pytest.mark.parametrize(
    "fs", [False, np.bool_(False), np.ma.masked, ""], ids=repr
)
def test_falsy_non_real_rate_raises_type_error(fs):
    """Main reads these as 0 Hz and raises ValueError; they are not rates."""
    with pytest.raises(TypeError, match="sampling_rate must be a real scalar"):
        _psd(fs, analyzer_fs=4)


@pytest.mark.parametrize("method", ["welch", "periodogram"])
@pytest.mark.parametrize("fs", NON_REAL_RATES + [np.ma.masked], ids=repr)
def test_non_real_rate_refused_on_scipy_methods(fs, method):
    """The rate check sits in _resolve_rate, shared by every method."""
    analyzer = SpectralAnalyzer(sampling_rate=4, method=method)
    with pytest.raises(TypeError, match="sampling_rate must be a real scalar"):
        analyzer.compute_spectrum(RECORD, fs)


@pytest.mark.parametrize("fs", NON_REAL_RATES, ids=repr)
def test_non_real_rate_refused_on_window_averaged_fft(fs):
    with pytest.raises(TypeError, match="sampling_rate must be a real scalar"):
        SpectralAnalyzer(sampling_rate=4).window_averaged_fft(
            RECORD, window_size=4, sampling_rate=fs
        )


@pytest.mark.parametrize("fs", [np.nan, np.inf, -4, 0, 0.0, np.int32(0)], ids=repr)
def test_bad_real_rate_raises_value_error_not_fallback(fs):
    """Main's #7847 refuses an explicit 0; it is not replaced by 4 Hz."""
    with pytest.raises(ValueError, match="sampling_rate must be finite"):
        _psd(fs, analyzer_fs=4)


@pytest.mark.parametrize(
    "fs",
    [4, 4.0, np.int32(4), np.int64(4), np.float32(4), Fraction(4), Decimal(4)],
    ids=repr,
)
def test_real_rate_types_accepted(fs):
    s = _psd(fs)
    np.testing.assert_allclose(s["psd"], EXPECTED_PSD, rtol=0, atol=1e-15)
    np.testing.assert_allclose(s["frequency"], [0.0, 1.0, 2.0], rtol=0, atol=0)


def test_refused_rate_restores_analyzer_method():
    """A refused -4 Hz rate on a welch analyzer leaves the method as welch."""
    analyzer = SpectralAnalyzer(method="welch")
    with pytest.raises(ValueError):
        analyzer.compute_psd(RECORD, -4, method="fft", detrend="none")
    assert analyzer.method == "welch"


@pytest.mark.filterwarnings("ignore:invalid value:RuntimeWarning")
@pytest.mark.parametrize("bad", [np.nan, np.inf])
def test_non_finite_sample_by_detrend(bad):
    """The docstring's claim: 'none' and 'mean' propagate, 'linear' raises."""
    signal = np.array([3.0, bad, 1.0, 0.0])
    analyzer = SpectralAnalyzer(sampling_rate=4.0)
    for detrend in ("none", "mean"):
        power = analyzer.compute_spectrum(signal, detrend=detrend)["power"]
        assert not np.isfinite(power).all()
    with pytest.raises(ValueError):
        analyzer.compute_spectrum(signal)
