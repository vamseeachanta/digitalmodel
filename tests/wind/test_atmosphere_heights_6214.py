"""Wind profiles refuse a non-finite height (#6214).

Control, from the metocean benchmark case profile-wind-power-law-1-7:
U 10 m/s at 10 m, alpha 1/7, z = 100 m gives 10 x 10^(1/7) = 13.894955 m/s.
Log law: z0 = 0.0002 m gives U(100) = 10 ln(100/0.0002) / ln(10/0.0002).
"""

import math

import pytest

from digitalmodel.wind_energy.atmosphere import log_law, power_law


@pytest.mark.parametrize("z_ref, z", [(10.0, math.nan), (math.nan, 100.0), (10.0, math.inf)])
def test_power_law_refuses_a_non_finite_height(z_ref, z):
    with pytest.raises(ValueError, match="must be finite"):
        power_law(10.0, z_ref, z, 1 / 7)


@pytest.mark.parametrize("z_ref, z, z0", [(10.0, math.nan, 0.0002), (math.nan, 100.0, 0.0002),
                                          (10.0, 100.0, math.nan)])
def test_log_law_refuses_a_non_finite_height(z_ref, z, z0):
    with pytest.raises(ValueError, match="must be finite"):
        log_law(10.0, z_ref, z, z0)


def test_zero_height_still_refused():
    with pytest.raises(ValueError, match="heights must be positive"):
        power_law(10.0, 10.0, 0.0, 1 / 7)


def test_controls():
    assert float(power_law(10.0, 10.0, 100.0, 1 / 7)) == pytest.approx(13.894955, rel=1e-7)
    expected = 10.0 * math.log(100 / 0.0002) / math.log(10 / 0.0002)
    assert float(log_law(10.0, 10.0, 100.0, 0.0002)) == pytest.approx(expected, rel=1e-15)
