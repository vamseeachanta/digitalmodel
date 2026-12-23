"""PowerCurve.at_density below the reference table (issue #6019).

Site power at V equals reference power at V_eq = V (rho / rho_ref)^(1/3)
(IEC 61400-12-1 normalisation). For rho < rho_ref the first table point maps
below the reference table, where the reference power is zero.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wind_energy.power_curve import PowerCurve


@pytest.fixture()
def generic():
    return PowerCurve.generic(5000, 126, 90)  # Cp 0.45, rho_ref 1.225, cut-in 3 m/s


# factor (1.1 / 1.225)^(1/3) = 0.964759060; site cut-in 3 / 0.964759060 = 3.110 m/s
FACTOR_11 = (1.1 / 1.225) ** (1.0 / 3.0)


def test_table_starts_at_site_cut_in(generic):
    assert generic.power_kw[0] == pytest.approx(92.79, abs=0.01)  # reference value
    site = generic.at_density(1.1)
    assert site.wind_speed[0] == pytest.approx(3.110, abs=0.001)
    # at the site cut-in V_eq is 3 m/s, so the power is the reference 92.79 kW
    assert site.power_kw[0] == pytest.approx(92.79, abs=0.01)
    assert site.cut_in == pytest.approx(3.110, abs=0.001)


def test_returned_curve_is_zero_below_site_cut_in(generic):
    # second reader, round 2: 3.05 m/s maps to V_eq 2.942515 m/s, below the table
    site = generic.at_density(1.1)
    assert generic.power(3.05 * FACTOR_11) == 0.0
    assert site.power(3.0) == 0.0
    assert site.power(3.05) == 0.0
    assert site.power(3.109) == 0.0
    assert site.aep_mwh_from_series([3.05]) == 0.0


def test_returned_curve_positive_just_above_site_cut_in(generic):
    site = generic.at_density(1.1)
    # 3.11 m/s: V_eq 3.000401, reference 92.7926 + 0.000401 x 100.74 kW/(m/s) = 92.833 kW
    assert site.power(3.11) == pytest.approx(92.833, abs=0.001)
    # 3.2 m/s, inside the old 3.0-3.25 gap: V_eq 3.087229 gives 101.580 kW
    assert site.power(3.2) == pytest.approx(101.580, abs=0.001)


def test_returned_curve_matches_reference_at_equivalent_speed(generic):
    site = generic.at_density(1.1)
    u = np.linspace(0.0, 25.0, 5001)
    u = u[np.abs(u - site.wind_speed[0]) > 1e-6]
    np.testing.assert_allclose(site.power(u), generic.power(u * FACTOR_11), atol=1e-9)


def test_controls_unchanged(generic):
    site = generic.at_density(1.1)
    assert site.power(8.0) == pytest.approx(1580.62, abs=0.01)  # V_eq 7.718072
    assert site.power(11.5) == pytest.approx(4695.22, abs=0.01)  # V_eq 11.094729
    assert site.power_kw.max() <= 5000.0


def test_reference_density_is_identity(generic):
    same = generic.at_density(1.225)
    np.testing.assert_allclose(same.wind_speed, generic.wind_speed)
    np.testing.assert_allclose(same.power_kw, generic.power_kw)


@pytest.mark.parametrize("rho", [np.float32(1.1), np.int32(1), 1])
def test_numpy_and_integer_density(generic, rho):
    site = generic.at_density(rho)
    assert site.power(3.0) == 0.0  # V_eq 2.894277 (1.1) or 2.803771 (1) m/s
    assert site.wind_speed[0] > 3.0
    assert np.all(np.isfinite(site.power_kw))


@pytest.mark.parametrize("rho", [math.nan, math.inf, 0.0, -1.1])
def test_invalid_density_raises(generic, rho):
    with pytest.raises(ValueError, match="density"):
        generic.at_density(rho)


def test_density_too_low_to_reach_cut_in_raises(generic):
    # cut-in 3 / factor > 25 m/s needs factor < 0.12, rho < 1.225 x 0.12^3 = 0.0021
    with pytest.raises(ValueError, match="density"):
        generic.at_density(0.001)


def test_nan_speed_gives_zero_power(generic):
    site = generic.at_density(1.1)
    assert np.all(site.power(np.array([np.nan, np.inf, 3.05])) == 0.0)
