"""ISO 19901-2 simplified site spectrum (#1184), hand-worked checks.

Site: Sa,map(0.2) = 0.5 g, Sa,map(1.0) = 0.2 g, Ca = 1.2, Cv = 1.5, so
Ca*Sa,map(0.2) = 0.6 g, Cv*Sa,map(1.0) = 0.3 g and T0 = 0.3/0.6 = 0.5 s.
Expected ordinates are worked by hand from the branches, not taken from
the implementation.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.seismic.design_spectra import iso19901_site_spectrum

SITE = {"sa_map_02_g": 0.5, "sa_map_10_g": 0.2, "ca": 1.2, "cv": 1.5}


@pytest.mark.parametrize(
    "period, expected",
    [
        (0.0, 0.24),    # 0.4*0.6
        (0.1, 0.42),    # (0.3 + 0.4)*0.6
        (0.2, 0.6),     # (0.6 + 0.4)*0.6, end of the rising branch
        (0.3, 0.6),     # capped at Ca*Sa,map(0.2)
        (0.5, 0.6),     # T0: cap and 0.3/T agree
        (1.0, 0.3),     # 0.3/1.0
        (2.0, 0.15),    # 0.3/2.0
        (4.0, 0.075),   # 0.3/4, both long branches agree
        (5.0, 0.048),   # 4*0.3/5**2
    ],
)
def test_horizontal_ordinates(period, expected):
    spectrum = iso19901_site_spectrum([period], **SITE)
    assert spectrum.sa_g[0] == pytest.approx(expected, rel=1e-12)
    assert spectrum.sa_vertical_g[0] == pytest.approx(expected / 2, rel=1e-12)


def test_corner_period_and_five_percent_damping():
    spectrum = iso19901_site_spectrum(0.5, **SITE)
    assert spectrum.t0_s == pytest.approx(0.5, rel=1e-12)
    assert spectrum.damping_factor == 1.0


@pytest.mark.parametrize(
    "damping, factor",
    [(2.0, 1.3058654), (10.0, 0.7686218)],  # ln(100/eta)/ln(20)
)
def test_damping_factor_scales_every_ordinate(damping, factor):
    periods = [0.0, 0.5, 2.0, 5.0]
    base = iso19901_site_spectrum(periods, **SITE)
    damped = iso19901_site_spectrum(periods, **SITE, damping_percent=damping)
    assert damped.damping_factor == pytest.approx(factor, rel=1e-6)
    np.testing.assert_allclose(damped.sa_g, base.sa_g * damped.damping_factor)


def test_step_down_at_02_s_when_t0_is_short():
    # Ca*Sa,map(0.2) = 0.5 g, Cv*Sa,map(1.0) = 0.05 g, T0 = 0.1 s.
    site = {"sa_map_02_g": 0.5, "sa_map_10_g": 0.05, "ca": 1.0, "cv": 1.0}
    edge = 3 * 0.1 - 0.1  # 0.20000000000000004, built as callers build it
    spectrum = iso19901_site_spectrum([0.2, edge, 0.25], **site)
    np.testing.assert_allclose(spectrum.sa_g, [0.5, 0.5, 0.2], rtol=1e-12)
    assert spectrum.t0_s == pytest.approx(0.1, rel=1e-12)


def test_numpy_integer_and_array_ends():
    periods = np.array([0, 1, 5], dtype=np.int32)
    spectrum = iso19901_site_spectrum(periods, **SITE)
    np.testing.assert_allclose(spectrum.sa_g, [0.24, 0.3, 0.048], rtol=1e-12)
    assert spectrum.period_s.dtype == float


@pytest.mark.parametrize(
    "periods", [[], [math.nan], [-0.1], [math.inf], [True], ["1.0"], [1j],
                np.ma.masked_array([0.1, 0.2], mask=[False, True])],
)
def test_bad_periods_refused(periods):
    with pytest.raises((TypeError, ValueError)):
        iso19901_site_spectrum(periods, **SITE)


@pytest.mark.parametrize("name", ["sa_map_02_g", "sa_map_10_g", "ca", "cv"])
@pytest.mark.parametrize(
    "bad",
    [0.0, -0.1, math.nan, math.inf, True, np.bool_(True), None, "0.5", 1j,
     datetime.timedelta(seconds=1)],
)
def test_bad_site_values_refused(name, bad):
    with pytest.raises((TypeError, ValueError)):
        iso19901_site_spectrum([0.5], **{**SITE, name: bad})


@pytest.mark.parametrize(
    "bad", [0.0, 100.0, -1.0, math.nan, True, None, "5", 1j],
)
def test_bad_damping_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        iso19901_site_spectrum([0.5], **SITE, damping_percent=bad)
