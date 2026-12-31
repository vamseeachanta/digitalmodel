"""ASCE 7 two-period design response spectrum (#1184), hand-worked checks.

Site values SDS = 1.0 g, SD1 = 0.6 g, TL = 8 s give T0 = 0.2*0.6/1.0 =
0.12 s and TS = 0.6/1.0 = 0.6 s. Expected ordinates are worked by hand from
the four branches, not taken from the implementation.
"""

from __future__ import annotations

import datetime

import numpy as np
import pytest

from digitalmodel.seismic.design_spectra import asce7_design_spectrum

SITE = {"sds_g": 1.0, "sd1_g": 0.6, "long_period_tl_s": 8.0}


def test_corner_periods():
    spectrum = asce7_design_spectrum([1.0], **SITE)
    assert spectrum.t0_s == pytest.approx(0.12)
    assert spectrum.ts_s == pytest.approx(0.6)
    assert spectrum.tl_s == 8.0


@pytest.mark.parametrize(
    "period, expected",
    [
        (0.0, 0.4),     # 0.4*SDS at T = 0
        (0.06, 0.7),    # 1.0*(0.4 + 0.6*0.06/0.12)
        (0.12, 1.0),    # plateau starts at T0
        (0.3, 1.0),     # plateau SDS
        (0.6, 1.0),     # plateau ends at TS = SD1/T = 1.0
        (1.2, 0.5),     # 0.6/1.2
        (8.0, 0.075),   # 0.6/8, both long-period branches agree at TL
        (10.0, 0.048),  # 0.6*8/10**2
    ],
)
def test_branch_ordinates(period, expected):
    spectrum = asce7_design_spectrum([period], **SITE)
    assert spectrum.sa_g[0] == pytest.approx(expected, rel=1e-12)


def test_array_and_numpy_integer_inputs():
    periods = np.array([0, 1, 10], dtype=np.int32)
    spectrum = asce7_design_spectrum(
        periods, sds_g=np.float32(1.0), sd1_g=0.6, long_period_tl_s=np.int32(8)
    )
    np.testing.assert_allclose(spectrum.sa_g, [0.4, 0.6, 0.048], rtol=1e-6)
    np.testing.assert_array_equal(spectrum.period_s, [0.0, 1.0, 10.0])


def test_scalar_period_is_accepted():
    assert asce7_design_spectrum(1.2, **SITE).sa_g.tolist() == pytest.approx([0.5])


@pytest.mark.parametrize(
    "periods",
    [[], [-0.1], [np.nan], [np.inf], [None], [True], ["1.0"], [1 + 0j],
     np.ma.masked_array([1.0, 2.0], mask=[False, True]),
     [datetime.timedelta(seconds=1)], np.array([1], dtype="timedelta64[s]")],
)
def test_bad_periods_refused(periods):
    with pytest.raises(ValueError):
        asce7_design_spectrum(periods, **SITE)


@pytest.mark.parametrize("name", ["sds_g", "sd1_g", "long_period_tl_s"])
@pytest.mark.parametrize(
    "value",
    [0.0, -1.0, np.nan, np.inf, None, True, np.bool_(True), "1.0", 1 + 0j,
     datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1)],
)
def test_bad_site_values_refused(name, value):
    with pytest.raises((TypeError, ValueError)):
        asce7_design_spectrum([1.0], **{**SITE, name: value})


def test_tl_below_ts_refused():
    # TS = 0.6/1.0 = 0.6 s; a TL below it would reorder the branches.
    with pytest.raises(ValueError, match="long_period_tl_s"):
        asce7_design_spectrum([1.0], sds_g=1.0, sd1_g=0.6, long_period_tl_s=0.5)
