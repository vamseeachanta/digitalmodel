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


def test_first_point_is_zero_below_site_cut_in(generic):
    assert generic.power_kw[0] == pytest.approx(92.79, abs=0.01)  # reference value
    site = generic.at_density(1.1)
    # site cut-in is 3 (1.225/1.1)^(1/3) = 3.109 m/s, so 3 m/s gives no power
    assert site.power_kw[0] == 0.0
    assert site.cut_in == pytest.approx(3.25)


def test_controls_unchanged(generic):
    site = generic.at_density(1.1)
    assert site.power_kw[20] == pytest.approx(1580.62, abs=0.01)  # 8 m/s
    assert site.power_kw[34] == pytest.approx(4695.22, abs=0.01)  # 11.5 m/s
    assert site.power_kw.max() <= 5000.0


def test_reference_density_is_identity(generic):
    np.testing.assert_allclose(generic.at_density(1.225).power_kw, generic.power_kw)


@pytest.mark.parametrize("rho", [np.float32(1.1), np.int32(1), 1])
def test_numpy_and_integer_density(generic, rho):
    site = generic.at_density(rho)
    assert site.power_kw[0] == 0.0
    assert np.all(np.isfinite(site.power_kw))


@pytest.mark.parametrize("rho", [math.nan, math.inf, 0.0, -1.1])
def test_invalid_density_raises(generic, rho):
    with pytest.raises(ValueError, match="density"):
        generic.at_density(rho)
