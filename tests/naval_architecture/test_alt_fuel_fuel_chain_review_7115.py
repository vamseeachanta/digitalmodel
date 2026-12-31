"""Code-review fixes in alt_fuel_ship_sizing.lh2_fuel_chain (#7115, report revision B).

F6: ``cylindrical_tank_geometry`` checked ``gross_volume_m3 <= 0`` and
``length_to_diameter <= 0`` only, so NaN passed and gave a NaN diameter and
surface, an infinite volume gave an infinite tank, and an infinite L/D gave
D = 0 m with a NaN length and surface.
F7: ``size_fuel_chain_voyage`` and ``size_fuel_chain`` checked
``fuel_margin_fraction < 0`` only, so a NaN or infinite margin passed and the
tank iteration ended in "did not converge" (RuntimeError) instead of naming
the bad input.
"""

import math

import pytest

from digitalmodel.alt_fuel_ship_sizing import (
    SeaLeg,
    TankParameters,
    cylindrical_tank_geometry,
    size_fuel_chain,
    size_fuel_chain_voyage,
)

TANK = TankParameters(insulation_heat_flux_w_per_m2=1.0)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_tank_geometry_refuses_non_finite_volume(bad):
    with pytest.raises(ValueError, match="gross_volume_m3"):
        cylindrical_tank_geometry(bad, 5.0)


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_tank_geometry_refuses_non_finite_slenderness(bad):
    with pytest.raises(ValueError, match="length_to_diameter"):
        cylindrical_tank_geometry(100.0, bad)


def test_tank_geometry_by_hand():
    # V = pi D^2 L / 4 with L = 4 D gives V = pi D^3, so V = pi m3 gives D = 1 m,
    # L = 4 m and A = pi x 1 x 4 + pi x 1 / 2 = 4.5 pi m2.
    geometry = cylindrical_tank_geometry(math.pi, 4.0)
    assert geometry.diameter_m == pytest.approx(1.0, rel=1e-12)
    assert geometry.length_m == pytest.approx(4.0, rel=1e-12)
    assert geometry.surface_area_m2 == pytest.approx(4.5 * math.pi, rel=1e-12)


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_voyage_refuses_non_finite_margin(bad):
    with pytest.raises(ValueError, match="fuel_margin_fraction"):
        size_fuel_chain_voyage([SeaLeg(100.0, 10.0)], 1000.0, 100.0, 0.95, 0.5, TANK,
                               fuel_margin_fraction=bad)


def test_single_passage_refuses_nan_margin():
    with pytest.raises(ValueError, match="fuel_margin_fraction"):
        size_fuel_chain(100.0, 10.0, 1000.0, 100.0, 0.95, 0.5, TANK, fuel_margin_fraction=math.nan)


def test_zero_margin_still_accepted():
    result = size_fuel_chain(100.0, 10.0, 1000.0, 100.0, 0.95, 0.5, TANK, fuel_margin_fraction=0.0)
    assert math.isfinite(result.required_fuel_mass_kg)
