# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Representative k and eps50 for stiff clay, by average su band (#7317).

Comparator: the values printed in three public restatements of the Reese et
al. (1975) tables (FHWA-SA-91-048 Tables 3.2 and 3.3): Caltrans, Geotechnical
Design Parameters for p-y Curves (September 2026) Table 4; OpenSeesPy
ReeseStiffClayBelowWS; Bentley STAAD Foundation Advanced, Soil Section page,
Tables 1 and 2. Unit conversions are worked here from the exact definitions
(1 lbf = 4.4482216152605 N, 1 ft = 0.3048 m, 1 in = 0.0254 m).
"""

import datetime
import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.geotechnical.reese_stiff_clay_py import (
    ReeseStiffClay,
    reese_1975_stiff_clay_static_py,
)
from digitalmodel.geotechnical.reese_stiff_clay_tables import (
    reese_stiff_clay_eps50,
    reese_stiff_clay_k_kn_m3,
)

LBF = 4.4482216152605                    # N
TSF_KPA = 2000 * LBF / 0.3048 ** 2 / 1000  # 1 ton/ft^2 = 95.760518... kPa
PCI_KN_M3 = LBF / 0.0254 ** 3 / 1000       # 1 lb/in^3 = 271.447137... kN/m^3

# Band mid-points (0.75, 1.5, 3 ton/ft^2) and the printed values.
MIDS_TSF = (0.75, 1.5, 3.0)
K_STATIC_PCI = (500, 1000, 2000)
K_CYCLIC_PCI = (200, 400, 800)
EPS50 = (0.007, 0.005, 0.004)


def test_conversion_constants_worked_by_hand():
    assert TSF_KPA == pytest.approx(95.76052, rel=1e-6)
    assert PCI_KN_M3 == pytest.approx(271.4471, rel=1e-6)


@pytest.mark.parametrize("band", range(3))
def test_printed_values_at_band_midpoints(band):
    su = MIDS_TSF[band] * TSF_KPA
    assert reese_stiff_clay_k_kn_m3(su) == pytest.approx(
        K_STATIC_PCI[band] * PCI_KN_M3, rel=1e-12)
    assert reese_stiff_clay_k_kn_m3(su, loading="static") == pytest.approx(
        K_STATIC_PCI[band] * PCI_KN_M3, rel=1e-12)
    assert reese_stiff_clay_k_kn_m3(su, loading="cyclic") == pytest.approx(
        K_CYCLIC_PCI[band] * PCI_KN_M3, rel=1e-12)
    assert reese_stiff_clay_eps50(su) == EPS50[band]


def test_static_500_pci_is_about_136_mn_m3():
    # Rocscience RSPile prints 135 MN/m^3 for this band (truncated).
    assert reese_stiff_clay_k_kn_m3(0.75 * TSF_KPA) == pytest.approx(135723.6, rel=1e-6)


@pytest.mark.parametrize("su_tsf, band", [
    (0.5, 0),            # lowest edge, inclusive
    (1.0, 0),            # shared edge goes to the lower-strength band (assumed)
    (1.0 + 1e-6, 1),
    (2.0, 1),
    (2.0 + 1e-6, 2),
    (4.0, 2),            # highest edge, inclusive
])
def test_band_edges(su_tsf, band):
    su = su_tsf * TSF_KPA
    assert reese_stiff_clay_eps50(su) == EPS50[band]
    assert reese_stiff_clay_k_kn_m3(su, loading="cyclic") == pytest.approx(
        K_CYCLIC_PCI[band] * PCI_KN_M3, rel=1e-12)


def test_edges_built_from_decimal_steps_count_as_on_the_edge():
    # A caller summing ten 0.1 ton/ft^2 steps, or working in psf, lands on 1 tsf
    # within rounding; it must count as on the edge, not above it.
    summed = sum([0.1 * TSF_KPA] * 10)
    assert summed != TSF_KPA
    assert reese_stiff_clay_eps50(summed) == 0.007
    from_psf = 2000 * (LBF / 0.3048 ** 2) / 1000
    assert reese_stiff_clay_eps50(from_psf) == 0.007
    assert reese_stiff_clay_eps50(4 * TSF_KPA * (1 + 1e-12)) == 0.004
    assert reese_stiff_clay_eps50(0.5 * TSF_KPA * (1 - 1e-12)) == 0.007


@pytest.mark.parametrize("su_tsf", [0.5 * (1 - 1e-6), 0.25, 4 * (1 + 1e-6), 8.0])
def test_outside_the_table_is_refused(su_tsf):
    with pytest.raises(ValueError, match="not established"):
        reese_stiff_clay_eps50(su_tsf * TSF_KPA)
    with pytest.raises(ValueError, match="not established"):
        reese_stiff_clay_k_kn_m3(su_tsf * TSF_KPA)


@pytest.mark.parametrize("value", [
    np.int32(100), np.int64(100), np.float32(100.0), np.array(100.0), Decimal("100"), 100,
])
def test_numpy_and_integer_scalars_accepted(value):
    assert reese_stiff_clay_eps50(value) == 0.005
    assert reese_stiff_clay_k_kn_m3(value) == pytest.approx(1000 * PCI_KN_M3, rel=1e-12)


@pytest.mark.parametrize("value, error", [
    (float("nan"), ValueError), (float("inf"), ValueError), (0.0, ValueError),
    (-100.0, ValueError), (None, TypeError), (True, TypeError), (np.bool_(True), TypeError),
    (100 + 0j, TypeError), ("100", TypeError), (np.ma.masked, TypeError),
    (datetime.timedelta(1), TypeError), (datetime.datetime(2026, 1, 1), TypeError),
    ([100.0], TypeError), (np.array([100.0]), TypeError),
])
def test_bad_strengths_refused(value, error):
    with pytest.raises(error):
        reese_stiff_clay_eps50(value)
    with pytest.raises(error):
        reese_stiff_clay_k_kn_m3(value)


@pytest.mark.parametrize("loading", ["Static", "", "dynamic", None, True, 1, np.bool_(False)])
def test_bad_loading_refused(loading):
    with pytest.raises((TypeError, ValueError), match="loading"):
        reese_stiff_clay_k_kn_m3(100.0, loading=loading)


def test_lookups_feed_the_static_curve():
    su = 1.5 * TSF_KPA
    soil = ReeseStiffClay(su_kpa=su, effective_unit_weight_kn_m3=9.0,
                          eps50=reese_stiff_clay_eps50(su), a_s=0.5,
                          k_kn_m3=reese_stiff_clay_k_kn_m3(su))
    out = reese_1975_stiff_clay_static_py(soil, depth_m=2.0, diameter_m=1.0,
                                          displacements_m=(0.0, 1e-4))
    assert out.y50_m == pytest.approx(0.005, rel=1e-12)       # Eq. 3.17: eps50 b
    # Initial line k x y (Eq. 3.16) governs at a small displacement.
    assert out.curve.resistances[1] == pytest.approx(
        1000 * PCI_KN_M3 * 2.0 * 1e-4, rel=1e-12)
    assert math.isfinite(out.ultimate_kn_m)
