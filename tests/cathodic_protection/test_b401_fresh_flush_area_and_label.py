"""Fresh short flush-mounted area and the DNV-RP-B401 2010 edition label.

Hand calculations; the same values as the public MCP server (aceengineer-website,
tool cathodic_protection_anode_design) for the flange case.
"""

import math

import pytest

from digitalmodel.cathodic_protection._edition import standard_for_edition
from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeSizingInput,
    AnodeType,
    design_cp_system,
    fresh_short_flush_area,
)

RHO = 0.30


def _plate(**update):
    params = AnodeSizingInput(
        surface_area_m2=3.2, coating_breakdown_factor=1.0, current_density_mA_m2=70.0,
        design_life_years=20.0, anode_type=AnodeType.FLUSH_MOUNT, anode_length_m=0.5,
        anode_radius_m=0.1, anode_width_m=0.2, anode_thickness_m=0.05,
        anode_net_mass_kg=10.0, resistivity_ohm_m=RHO, anode_capacity_Ah_kg=2000.0,
        utilization_factor=0.80,
    )
    return params.model_copy(update=update)


def test_fresh_short_flush_plate_exposes_face_and_four_sides():
    # L = 0.5, w = 0.2, t = 0.05: A = 0.1 + 2 (0.7) 0.05 = 0.17 m2.
    assert fresh_short_flush_area(0.5, 0.2, 0.05) == pytest.approx(0.17)
    result = design_cp_system(_plate(), edition="2010")
    assert result.anode_resistance_ohm == round(0.315 * RHO / math.sqrt(0.17), 6) == 0.229196
    # End of life: face only, L w = 0.1 m2 (7.9.6).
    assert result.final_anode_resistance_ohm == round(0.315 * RHO / math.sqrt(0.10), 6) == 0.298835


def test_explicit_fresh_exposed_area_still_wins():
    result = design_cp_system(_plate(anode_exposed_area_m2=0.25), edition="2010")
    assert result.anode_resistance_ohm == pytest.approx(round(0.315 * RHO / 0.5, 6))


def test_long_flush_fresh_resistance_is_unchanged():
    # L >= 4 w and 4 t: long flush formula rho / (L + w), no area involved.
    params = _plate(anode_length_m=1.2, anode_width_m=0.15, anode_thickness_m=0.06,
                    anode_radius_m=0.075, anode_net_mass_kg=25.0, utilization_factor=0.85)
    assert design_cp_system(params, edition="2005").anode_resistance_ohm == round(RHO / 1.35, 6)


def test_b401_2010_edition_label_carries_the_april_2011_amendment():
    assert standard_for_edition("2010") == "DNV-RP-B401 (October 2010, amended April 2011)"
