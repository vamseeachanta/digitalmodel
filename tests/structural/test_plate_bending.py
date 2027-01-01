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


@pytest.mark.parametrize("function,args", [
    (PB.plate_self_weight_pressure, (True, 7850)),
    (PB.uniform_load_stress, (0.5, False, 1000, 10)),
    (PB.uniform_load_deflection, (0.03, math.nan, 1000, 200000, 10)),
    (PB.equivalent_load_radius, (True, 10)),
    (PB.central_load_stress, (1000, 10, 500, 10, math.nan)),
    (PB.central_load_deflection, (False, 1000, 500, 200000, 10)),
    (PB.patch_load_stress, (1.5, False, 10)),
    (PB.deflection_limit, (2000, True, None)),
])
def test_refuse_nonphysical_scalars(function, args):
    with pytest.raises((TypeError, ValueError)):
        function(*args)


@pytest.mark.parametrize("radius,poisson", [(400, 0.3), (10, -2), (10, 0.7)])
def test_central_circle_must_fit_and_material_must_be_stable(radius, poisson):
    # Diameter <= b. Positive shear and bulk moduli require 1+nu > 0, 1-2nu > 0 (nu=0.5 is the incompressible limit).
    with pytest.raises(ValueError):
        PB.central_load_stress(1000, 10, 500, radius, 0.2, poisson)


def test_self_weight_uses_full_product():
    import numpy as np

    # 7850 kg/m³ * 10 m/s² * 0.010 m = 785 Pa.
    assert PB.plate_self_weight_pressure(0.01, np.int16(7850), np.int16(10)) == pytest.approx(785)


def test_decimal_dimensions_use_the_validated_values():
    from decimal import Decimal

    # Same hand calculations as the uniform and central load cases above.
    t = Decimal("10")
    assert PB.uniform_load_stress(0.5, 0.01, Decimal("1000"), t) == pytest.approx(50)
    assert PB.uniform_load_deflection(0.03, 0.01, 1000, 200000, t) == pytest.approx(1.5)
    assert PB.central_load_deflection(0.1, 1000, 500, 200000, t) == pytest.approx(0.125)
    assert PB.equivalent_load_radius(2, t) == pytest.approx(math.sqrt(106.4) - 6.75)
    r = 1000 / (math.pi * math.e)
    assert PB.central_load_stress(1000, t, 500, r, 0.2) == pytest.approx(22.5 / math.pi)
    assert PB.patch_load_stress(1.5, 1000, t) == pytest.approx(15)
    assert PB.deflection_limit(Decimal("1000")) == 5
