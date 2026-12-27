"""Spudcan reference pressures by hand and number checks (#7103, revision AB).

clay_resistance_kpa, Hu et al. (2015) Eq. 5 at zero sand thickness:
    q = 6.34 su + 0.56 k D;  su 20 kPa, k 1.5 kPa/m, D 10 m:
    q = 126.8 + 8.4 = 135.2 kPa
sand_resistance_kpa, circular-plate expression (1961, Eqs. 3 and 5), Nq and
Ngamma of the 1970 bulletin (Eqs. 2 and 4); D 10 m, d 5 m, gamma' 10 kN/m3, phi 30:
    Nq = exp(pi tan 30) tan^2 60 = 6.133707 x 3 = 18.401122
    Ngamma = 1.5 (Nq - 1) tan 30 = 15.069814
    q = 0.3 x 10 x 10 x 15.069814 + 1.2 x 10 x 5 x 1.05 x 18.401122
      = 452.094 + 1159.271 = 1611.365 kPa
F52: an integer too large for a float raised OverflowError from math.isfinite.
"""
import math

import pytest

from digitalmodel.geotechnical.spudcan import clay_resistance_kpa, sand_resistance_kpa


def test_clay_reference_pressure_by_hand():
    assert clay_resistance_kpa(20.0, 1.5, 10.0) == pytest.approx(135.2, rel=1e-12)
    assert clay_resistance_kpa(20.0, 0.0, 10.0) == pytest.approx(6.34 * 20.0, rel=1e-12)


def test_sand_reference_pressure_by_hand():
    nq = math.exp(math.pi * math.tan(math.radians(30.0))) * 3.0
    assert nq == pytest.approx(18.401122, rel=1e-7)
    assert sand_resistance_kpa(10.0, 5.0, 10.0, 30.0) == pytest.approx(1611.3651, rel=1e-7)


@pytest.mark.parametrize("call", [
    lambda: clay_resistance_kpa(10**400, 0.0, 10.0),
    lambda: clay_resistance_kpa(20.0, 10**400, 10.0),
    lambda: clay_resistance_kpa(20.0, 0.0, 10**400),
    lambda: sand_resistance_kpa(10.0, 5.0, 10**400, 30.0),
    lambda: sand_resistance_kpa(10**400, 5.0, 10.0, 30.0),
])
def test_huge_integers_are_refused_with_value_error(call):
    with pytest.raises(ValueError, match="finite"):
        call()


@pytest.mark.parametrize("call", [
    lambda: clay_resistance_kpa(True, 0.0, 10.0),
    lambda: clay_resistance_kpa(20.0, -1.0, 10.0),
    lambda: sand_resistance_kpa(10.0, 11.0, 10.0, 30.0),
    lambda: sand_resistance_kpa(10.0, 5.0, 10.0, 50.0),
])
def test_existing_refusals_stay(call):
    with pytest.raises(ValueError):
        call()
