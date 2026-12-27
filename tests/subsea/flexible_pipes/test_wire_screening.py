"""Synthetic wire geometry and hand checks for the flexible pipe screen."""

import math
from dataclasses import replace

import pytest

from digitalmodel.subsea.flexible_pipes.bend_stiffener import screen_bend_stiffener
from digitalmodel.subsea.flexible_pipes.cross_section import FlexiblePipeSection, Layer, LayerType
from digitalmodel.subsea.flexible_pipes.design_checks_17J import TensileArmour, verify_flexible_pipe
from digitalmodel.subsea.flexible_pipes.static_configuration import supported_shape


def test_sag_contact():
    # Equal and opposite 120 kN excursions return to the seabed.
    with pytest.raises(ValueError, match="sag"):
        supported_shape(1000, 500, horizontal_n=100000, lower_m=240, uplift_n_m=600, buoyed_m=400)


WIRE = Layer(LayerType.TENSILE_ARMOUR, 0.195, 0.005, 7850, 200e9, 0.002, 45)


def test_net_wire_area_required():
    # Even full packing at 45 degrees leaves only 0.004554 m² normal to the wires.
    section = FlexiblePipeSection([
        replace(WIRE, metallic_area=None),
        replace(WIRE, inner_diameter=0.205, metallic_area=None, lay_angle_deg=-45),
    ])
    with pytest.raises(ValueError, match="metallic_area"):
        section.tensile_armour_area()


def test_no_slip_wire_bending():
    # Wang and Ji (2017), no slip. EA cos³(45°) times the mean square lever R²/2.
    ei = WIRE.bending_stiffness()
    assert ei == pytest.approx(707106.781)
    result = screen_bend_stiffener(ei, 1e6, 0.2, 5)
    assert result.r_min == pytest.approx(4.20448)
    assert not result.passes


def test_boolean_override():
    armour = TensileArmour(0.002, 30, 1400e6, 0.12, 0.006)
    with pytest.raises(ValueError, match="utilisation_factor"):
        verify_flexible_pipe(armour, 1.5e6, 5, 4, edition="2008", utilisation_factor=True)
    # 0.67 normal-operation factor, assumed from API 17J (2008), Table 6: the row is not confirmed from the
    # standard (the February 2009 errata do not establish it). (866.025 + 124.2) / 938 MPa.
    result = verify_flexible_pipe(armour, 1.5e6, 5, 4, edition="2008")
    assert result.u_combined == pytest.approx(1.05568, abs=1e-5)
    assert not result.passes


@pytest.mark.parametrize("ei, radius", [(math.inf, 4), (1e5, True)])
def test_invalid_bend_inputs(ei, radius):
    with pytest.raises(ValueError):
        screen_bend_stiffener(ei, 1e6, 0.2, radius)
    assert screen_bend_stiffener(1e5, 1e6, 0.2, 4).u_curvature == pytest.approx(2.529822)


def test_wire_mass():
    # One metre of pipe contains sqrt(2) metres of each wire.
    assert WIRE.mass_per_length() == pytest.approx(7850 * 0.002 * math.sqrt(2))


def test_sheath_excluded_from_metallic_stiffness():
    sheath = Layer(LayerType.OUTER_SHEATH, 0.205, 0.01, 950, 1e9)
    section = FlexiblePipeSection([WIRE, sheath])
    assert section.axial_stiffness() == pytest.approx(141.421356e6)
    assert section.bending_stiffness() == pytest.approx(707106.781)


@pytest.mark.parametrize("changes", [dict(lay_angle_deg=120), dict(lay_angle_deg=-120),
                                     dict(metallic_area=0), dict(metallic_area=-0.002)])
def test_wire_geometry(changes):
    with pytest.raises(ValueError):
        replace(WIRE, **changes)


@pytest.mark.parametrize("density", [-900, True, math.inf])
def test_fluid_density(density):
    section = FlexiblePipeSection([Layer(LayerType.CARCASS, 0.2, 0.008, 7850)])
    with pytest.raises(ValueError):
        section.submerged_weight_per_length(content_density=density)
    with pytest.raises(ValueError):
        section.displaced_mass_per_length(density)
    # Archimedes, flooded bore. (41.0367 + 9 pi - 37.5596) g.
    assert section.submerged_weight_per_length(900) == pytest.approx(311.375, abs=0.001)
