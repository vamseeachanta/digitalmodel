"""Eurocode 8 horizontal elastic response spectrum (#1184), hand-worked checks.

Type 1, ground type C: S = 1.15, TB = 0.20 s, TC = 0.6 s, TD = 2.0 s.
With ag = 0.3 g and 5 % damping (eta = 1), the plateau is
ag*S*2.5 = 0.3*1.15*2.5 = 0.8625 g. Expected ordinates are worked by hand
from the four branches, not taken from the implementation.
"""

from __future__ import annotations

import datetime

import numpy as np
import pytest

from digitalmodel.seismic.design_spectra import ec8_elastic_spectrum

SITE = {"ag_g": 0.3, "ground_type": "C", "spectrum_type": 1}


def test_corner_periods_and_soil_factor():
    spectrum = ec8_elastic_spectrum([1.0], **SITE)
    assert (spectrum.soil_factor, spectrum.tb_s, spectrum.tc_s, spectrum.td_s) == (
        1.15, 0.20, 0.6, 2.0,
    )
    assert spectrum.eta == 1.0


@pytest.mark.parametrize(
    "period, expected",
    [
        (0.0, 0.345),      # ag*S = 0.3*1.15
        (0.1, 0.60375),    # 0.345*(1 + 0.1/0.2*(2.5 - 1))
        (0.2, 0.8625),     # plateau starts at TB
        (0.6, 0.8625),     # plateau ends at TC
        (1.2, 0.43125),    # 0.8625*0.6/1.2
        (2.0, 0.25875),    # 0.8625*0.6/2.0, both branches agree at TD
        (4.0, 0.0646875),  # 0.8625*0.6*2.0/4**2
    ],
)
def test_branch_ordinates(period, expected):
    spectrum = ec8_elastic_spectrum([period], **SITE)
    assert spectrum.sa_g[0] == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize(
    "ground, spectrum_type, expected",
    [
        ("A", 1, (1.0, 0.15, 0.4, 2.0)),
        ("B", 1, (1.2, 0.15, 0.5, 2.0)),
        ("D", 1, (1.35, 0.20, 0.8, 2.0)),
        ("E", 1, (1.4, 0.15, 0.5, 2.0)),
        ("A", 2, (1.0, 0.05, 0.25, 1.2)),
        ("B", 2, (1.35, 0.05, 0.25, 1.2)),
        ("C", 2, (1.5, 0.10, 0.25, 1.2)),
        ("D", 2, (1.8, 0.10, 0.30, 1.2)),
        ("E", 2, (1.6, 0.05, 0.25, 1.2)),
    ],
)
def test_recommended_ground_parameters(ground, spectrum_type, expected):
    s = ec8_elastic_spectrum(
        [0.0], ag_g=0.1, ground_type=ground, spectrum_type=spectrum_type
    )
    assert (s.soil_factor, s.tb_s, s.tc_s, s.td_s) == expected


def test_damping_correction_and_floor():
    # eta = sqrt(10/(5 + 10)) = 0.8165 at 10 %; plateau 0.8625*0.8165.
    ten = ec8_elastic_spectrum([0.4], damping_percent=10.0, **SITE)
    assert ten.eta == pytest.approx(np.sqrt(10.0 / 15.0), rel=1e-12)
    assert ten.sa_g[0] == pytest.approx(0.8625 * np.sqrt(10.0 / 15.0), rel=1e-12)
    # sqrt(10/(5 + 40)) = 0.471 is below the 0.55 floor.
    assert ec8_elastic_spectrum([0.4], damping_percent=40.0, **SITE).eta == 0.55


def test_array_and_numpy_integer_inputs():
    spectrum = ec8_elastic_spectrum(
        np.array([0, 4], dtype=np.int32), ag_g=np.float32(0.3),
        ground_type="c", spectrum_type=np.int32(1), damping_percent=np.int64(5),
    )
    np.testing.assert_allclose(spectrum.sa_g, [0.345, 0.0646875], rtol=1e-6)


@pytest.mark.parametrize(
    "periods",
    [[], [-0.1], [4.01], [np.nan], [np.inf], [None], [True], ["1.0"], [1 + 0j],
     np.ma.masked_array([1.0, 2.0], mask=[False, True]),
     [datetime.timedelta(seconds=1)], np.array([1], dtype="timedelta64[s]")],
)
def test_bad_periods_refused(periods):
    with pytest.raises(ValueError):
        ec8_elastic_spectrum(periods, **SITE)


BAD_SCALARS = [np.nan, np.inf, None, True, np.bool_(True), "1.0", 1 + 0j,
               datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1)]


@pytest.mark.parametrize("value", [0.0, -0.1, *BAD_SCALARS])
def test_bad_ag_refused(value):
    with pytest.raises((TypeError, ValueError)):
        ec8_elastic_spectrum([1.0], **{**SITE, "ag_g": value})


@pytest.mark.parametrize("value", [-1.0, *BAD_SCALARS])
def test_bad_damping_refused(value):
    with pytest.raises((TypeError, ValueError)):
        ec8_elastic_spectrum([1.0], damping_percent=value, **SITE)


@pytest.mark.parametrize("value", ["F", "S1", "", " C", None, 1, True, np.nan])
def test_bad_ground_type_refused(value):
    with pytest.raises((TypeError, ValueError)):
        ec8_elastic_spectrum([1.0], **{**SITE, "ground_type": value})


@pytest.mark.parametrize("value", [0, 3, 1.5, "1", None, True, np.bool_(True), np.nan])
def test_bad_spectrum_type_refused(value):
    with pytest.raises((TypeError, ValueError)):
        ec8_elastic_spectrum([1.0], **{**SITE, "spectrum_type": value})
