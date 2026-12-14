"""DNV-RP-B401 Table 10-7 anode resistance regression cases."""

import math

import pytest

from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeType,
    calculate_anode_resistance,
)


def test_standoff_uses_long_logarithm_at_four_radii():
    radius_m = 0.08
    length_m = 4.0 * radius_m
    result = calculate_anode_resistance(AnodeType.STAND_OFF, length_m, radius_m, 0.30)
    expected_ohm = 0.30 * (math.log(16.0) - 1.0) / (2.0 * math.pi * length_m)
    assert result == pytest.approx(expected_ohm, rel=1e-12)


def test_bracelet_rejects_zero_exposed_area():
    with pytest.raises(ValueError, match="exposed_area_m2"):
        calculate_anode_resistance(AnodeType.BRACELET, 0.30, 0.20, 0.30, exposed_area_m2=0.0)
