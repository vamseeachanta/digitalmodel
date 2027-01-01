# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Degenerate GEV fits: lower-endpoint ridge and extreme shapes (issue #9766).

The ridge threshold xi > (n - k) / k is derived in the module docstring of
``digitalmodel.hydrodynamics.extreme_value`` from the SciPy genextreme density.
"""

from importlib import import_module

import numpy as np
import pytest
from scipy.stats import genextreme


@pytest.fixture
def eva():
    return import_module("digitalmodel.hydrodynamics.extreme_value")


# Six minima tied at 1.0 m with five other annual maxima (synthetic, metres).
OTHERS = [1.869, 1.242, 1.503, 1.018, 1.093]


def _record(spread):
    return np.concatenate([1.0 + spread * np.arange(6), OTHERS])



def test_ridge_log_likelihood_grows_as_scale_shrinks():
    # Independent check of the derivation: with k = 6 of n = 11 values at the
    # minimum, the profile grows without bound for xi > 5/6 and falls for xi < 5/6.
    data = _record(0.0)
    above = [genextreme.logpdf(data, -1.0, 1.0, s).sum() for s in (1e-2, 1e-7, 1e-10)]
    below = [genextreme.logpdf(data, -0.7, 1.0, s).sum() for s in (1e-2, 1e-7, 1e-10)]
    assert above[0] < above[1] < above[2]
    assert below[0] > below[1] > below[2]
    # Slope in log(scale) is (n - k)/xi - k: -1.0 at xi = 1, +1.142857 at xi = 0.7.
    slope_above = (above[2] - above[1]) / (np.log(1e-10) - np.log(1e-7))
    slope_below = (below[2] - below[1]) / (np.log(1e-10) - np.log(1e-7))
    assert slope_above == pytest.approx(5 / 1.0 - 6, abs=1e-3)
    assert slope_below == pytest.approx(5 / 0.7 - 6, abs=1e-3)


def test_fit_gev_refuses_tied_minima_ridge(eva):
    # SciPy returns xi about 0.91 with a scale near zero here, past the ridge
    # threshold (11 - 6) / 6 = 5/6 for six values tied at the minimum.
    with pytest.raises(ValueError, match=r"6 of 11 .* \(n - k\) / k = 0.833333"):
        eva.fit_gev(_record(0.0))


def test_fit_gev_warns_for_near_tied_minima(eva):
    # With 1 mm spacing the likelihood is bounded, but the fit moves to
    # xi about 2.45, against about 0.19 with 0.1 m spacing: it carries the
    # infinite-mean warning instead of reading as an ordinary fit.
    near = eva.fit_gev(_record(1e-3))
    wide = eva.fit_gev(_record(0.1))
    assert near.xi >= 1
    assert len(near.warnings) == 1 and "near-tied minima" in near.warnings[0]
    assert 0 < wide.xi < 1
    assert wide.warnings == ()


def test_ridge_threshold_is_strict(eva, monkeypatch):
    # k = 2 values equal the minimum, n = 6: threshold (6 - 2) / 2 = 2.
    data = [0.6, 0.6, 3.0, 4.0, 5.0, 6.0]
    monkeypatch.setattr(eva.genextreme, "fit", lambda d: (-2.0, 1.0, 1.0))
    fit = eva.fit_gev(data)
    assert fit.xi == 2.0
    assert len(fit.warnings) == 1 and "infinite mean" in fit.warnings[0]
    monkeypatch.setattr(eva.genextreme, "fit", lambda d: (-2.000001, 1.0, 1.0))
    with pytest.raises(ValueError, match=r"2 of 6 .* \(n - k\) / k = 2,"):
        eva.fit_gev(data)


def test_single_minimum_ridge_starts_at_n_minus_one(eva, monkeypatch):
    # k = 1, n = 4: threshold 3.
    data = [1.0, 3.0, 4.0, 5.0]
    monkeypatch.setattr(eva.genextreme, "fit", lambda d: (-3.0, 1.1, 0.5))
    assert eva.fit_gev(data).xi == 3.0
    monkeypatch.setattr(eva.genextreme, "fit", lambda d: (-3.5, 1.1, 0.5))
    with pytest.raises(ValueError, match="likelihood ridge"):
        eva.fit_gev(data)


def test_fit_gev_warns_for_infinite_mean(eva):
    data = genextreme.rvs(-1.5, loc=5, scale=1, size=400,
                         random_state=np.random.default_rng(9766))
    fit = eva.fit_gev(data)
    assert fit.xi >= 1
    assert len(fit.warnings) == 1
    assert "infinite mean" in fit.warnings[0]


def test_fit_gev_warns_for_density_unbounded_at_upper_endpoint(eva, monkeypatch):
    monkeypatch.setattr(eva.genextreme, "fit", lambda d: (1.2, 5.0, 1.0))
    fit = eva.fit_gev([4.0, 4.5, 5.5])
    assert fit.xi == pytest.approx(-1.2)
    assert len(fit.warnings) == 1
    assert "upper endpoint" in fit.warnings[0]


def test_regular_fit_has_no_warnings(eva):
    data = genextreme.rvs(-0.1, loc=5, scale=1, size=500,
                         random_state=np.random.default_rng(211))
    assert eva.fit_gev(data).warnings == ()


@pytest.mark.parametrize("value", [["text"], "text", ("ok", 1), None])
def test_gev_fit_refuses_bad_warnings(eva, value):
    with pytest.raises(ValueError, match="warnings"):
        eva.GEVFit(loc=5.0, scale=1.0, xi=0.1, n=10, ks_statistic=0.1, warnings=value)
