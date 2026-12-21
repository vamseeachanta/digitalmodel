"""Legacy plate buckling squares the exact t/s (#5434, PRO-118)."""

import math

import pytest

from digitalmodel.infrastructure.base_solvers.structural.plate_buckling import PlateBuckling


def _plate(thickness, breadth, length=2.4):
    return {
        "length": length, "breadth": breadth, "thickness": thickness,
        "yield_strength": 355.0, "young_modulus": 206000.0,
        "poisson_ratio": 0.3, "water_depth": 100.0,
    }


@pytest.mark.parametrize("t, s", [(0.020, 0.8), (0.012, 0.75), (0.025, 0.6)])
def test_elastic_resistance_uses_the_exact_thickness_ratio(t, s):
    # t = 20 mm, s = 0.8 m: t/s = 0.025 was rounded to 0.03, so sigma_E was 1.44x exact.
    legacy = PlateBuckling()
    props = legacy.get_plate_properties(_plate(t, s))
    assert props["t/s"] == pytest.approx(t / s, rel=1e-12)
    res = legacy.get_elastic_resistance(
        {}, props, legacy.get_buckling_coefficient({"buckling_coefficient": 4.0}, props)
    )
    exact = math.pi**2 * 206000.0 / (12 * (1 - 0.3**2)) * 4.0 * (t / s) ** 2
    assert res["elastic_resistance_longtudinal_stress"] == pytest.approx(exact, abs=0.05)
