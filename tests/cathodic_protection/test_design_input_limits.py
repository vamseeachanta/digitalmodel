"""Hand checks for pipe, structure and ICCP design boundaries."""

import math

import pytest

from digitalmodel.cathodic_protection import iccp_design as iccp
from digitalmodel.cathodic_protection import iso_15589_2 as iso
from digitalmodel.cathodic_protection import marine_cp, pipeline_cp
from digitalmodel.cathodic_protection._experimental import ExperimentalModelError
from digitalmodel.cathodic_protection.reference_electrodes import convert_potential
from digitalmodel.cathodic_protection.seawater_resistivity import seawater_resistivity_ohm_m


def test_iso_zinc_measurement():
    zinc = dict(reference_electrode="zinc", zinc_potential_she_V=-0.8)
    assert iso.check_protection_potential(0.0, **zinc)["pass"]
    with pytest.raises(ValueError):
        iso.check_protection_potential(False, **zinc)


def test_iso_environment():
    assert not iso.check_protection_potential(-0.85, anaerobic=True)["pass"]
    with pytest.raises(ValueError):
        iso.check_protection_potential(-0.85, anaerobic=None)


def test_cable_rectifier_threshold():
    resistance = iccp.cable_sizing(100, 8, 0.25)["cable_resistance_ohm"]
    result = iccp.rectifier_sizing(iccp.RectifierSizingInput(
        total_current_A=100, ground_bed_resistance_ohm=0.0737,
        structure_coating_resistance_ohm=0, cable_resistance_ohm=resistance,
    ))
    # Copper round trip at 20 C. 1.25 * (100 * R_total + 2) = 12.00417 V.
    assert result.recommended_rating_V == 24
    assert resistance == pytest.approx(0.0175 * 16 / 120)


def test_marine_coating():
    zone = dict(name="A", zone_type="submerged", surface_area_m2=1000)
    with pytest.raises(ValueError):
        marine_cp.Zone(**zone, coating_breakdown_factor=False)
    bare = marine_cp.MarineCPInput(zones=[marine_cp.Zone(**zone)])
    result = marine_cp.design_marine_cp(bare, edition="2021")
    assert result.total_current_demand_A == pytest.approx(1000 * 0.08)
    assert result.total_anode_mass_kg == pytest.approx(9733.3333)
    assert result.number_of_anodes == 49


def test_deep_well_volume():
    # Even without voids, 15 * 0.075² * 1.5 > 0.1² * 10.
    with pytest.raises(ValueError, match="column"):
        iccp.anode_bed_design(50, 50, bed_type="deep_well",
                              backfill_column_length_m=10, backfill_column_diameter_m=0.1)


@pytest.mark.parametrize("diameter,length", [(-0.5, -1000), (0, 1000), (1, 0), (math.inf, 1)])
def test_pipe_dimensions(diameter, length):
    with pytest.raises(ValueError):
        iso.pipeline_current_demand(diameter, length, 0.1, 100)


def _life(count, experimental=True):
    return iccp.iccp_anode_life(5, count, "graphite", anode_mass_kg=25,
                                consumption_rate_kg_A_yr=1, experimental=experimental)


@pytest.mark.parametrize("count", [1.5, True, math.nan])
def test_discrete_anodes(count):
    assert _life(2) == 5
    with pytest.raises(ValueError):
        _life(count)
    with pytest.raises(ValueError):
        iccp.multiple_vertical_anode_resistance(50, 1.5, 0.075, count, 5)
    with pytest.raises(ValueError):
        iccp.anode_bed_design(10, 50, anode_spacing_m=5, number_of_anodes=count)


def test_coating_fraction():
    assert iso.coating_breakdown_factor(0.1, 0.30, 1, 20) == pytest.approx(0.11)
    with pytest.raises(ValueError):
        iso.coating_breakdown_factor(0.1, 30, 1, 20)


def test_life_opt_in():
    with pytest.raises(ExperimentalModelError):
        _life(1, "false")
    with pytest.raises(ValueError):
        iccp.anode_bed_design(10, 50, anode_spacing_m=5, experimental="false")


def test_pipeline_zinc_measurement():
    with pytest.raises(ValueError):
        pipeline_cp.check_potential_criteria(False, reference_electrode="zinc",
                                             zinc_potential_she_V=-0.780)
    with pytest.raises(ValueError):
        convert_potential(-0.85, "CSE", "zinc", zinc_potential_she_V=False)


def test_buried_demand():
    result = pipeline_cp.design_pipeline_cp(pipeline_cp.PipelineCPInput(
        outer_diameter_m=0.1, wall_thickness_m=0.005, length_m=10,
        coating_breakdown_factor=0.001,
    ))
    assert result.current_demand_A == pytest.approx(math.pi * 0.001 * 10 / 1000)
    assert result.required_charge_Ah == pytest.approx(result.current_demand_A * 25 * 8760)


def test_seawater_temperature():
    with pytest.raises(ValueError):
        seawater_resistivity_ohm_m(35, True)
