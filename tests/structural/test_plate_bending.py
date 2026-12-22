"""Hand-worked checks of the Roark rectangular plate bending screens."""
import math

import pytest

from digitalmodel.structural import plate_bending as PB


def test_uniform_load():
    assert PB.plate_self_weight_pressure(0.01, 7.85, 9.81) == pytest.approx(0.770085)
    assert PB.uniform_load_stress(0.5, 0.01, 1000.0, 10.0) == pytest.approx(50.0)
    assert PB.uniform_load_deflection(0.03, 0.01, 1000.0, 2.0e5, 10.0) == pytest.approx(1.5)


def test_central_load_and_radius():
    assert PB.equivalent_load_radius(20.0, 10.0) == 20.0
    assert PB.equivalent_load_radius(2.0, 10.0) == pytest.approx(math.sqrt(1.6 * 4 + 100) - 6.75)
    # 2 b / (pi r) = e: stress = 3 W / (2 pi t^2) (1.3 + beta)
    r = 2 * 500.0 / (math.pi * math.e)
    assert PB.central_load_stress(1000.0, 10.0, 500.0, r, 0.2) == pytest.approx(3000 / (200 * math.pi) * 1.5)
    assert PB.central_load_deflection(0.1, 1000.0, 500.0, 2.0e5, 10.0) == pytest.approx(0.125)
    assert PB.patch_load_stress(1.5, 1000.0, 10.0) == pytest.approx(15.0)


def test_deflection_limit():
    assert PB.deflection_limit(1000.0) == 5.0
    assert PB.deflection_limit(2000.0) == 6.0
    assert PB.deflection_limit(2000.0, 200.0, None) == 10.0
    # the cap is a length in mm: a 2 m span is passed as 2000 mm and capped at 6 mm
    assert PB.deflection_limit(span_mm=2000.0, cap_mm=6.0) == 6.0
    assert PB.deflection_limit(2000.0, 250.0, cap_mm=12.0) == 8.0
    with pytest.raises(ValueError):
        PB.deflection_limit(2000.0, 200.0, 0.0)
