"""Depleted-anode geometry in design_cp_system, DNV-RP-B401 (2010) Sec. 7.9.3 to 7.9.6.

Expected values are hand calculations from the clause geometry. They are the
same values the public MCP server (aceengineer-website, tool
cathodic_protection_anode_design) returns for these inputs.
"""

import math

import pytest

from digitalmodel.cathodic_protection._edition import standard_for_edition
from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeSizingInput,
    AnodeType,
    depleted_anode_resistance,
    design_cp_system,
    fresh_short_flush_area,
)

RHO = 0.30
DENSITY = 2750.0


def _flush(length, width, thickness, mass, u, area=3.2):
    return AnodeSizingInput(
        surface_area_m2=area, coating_breakdown_factor=1.0, current_density_mA_m2=70.0,
        design_life_years=20.0, anode_type=AnodeType.FLUSH_MOUNT,
        anode_length_m=length, anode_radius_m=width / 2, anode_width_m=width,
        anode_thickness_m=thickness, anode_net_mass_kg=mass, resistivity_ohm_m=RHO,
        anode_capacity_Ah_kg=2000.0, utilization_factor=u,
    )


def test_standoff_depleted_length_is_ninety_percent():
    """Sec. 7.9.4: cylinder of the remaining mass, length 0.9 L."""
    # L = 2.0 m, m = 200 kg, u = 0.90: 20 kg left on L_f = 1.8 m.
    r_f = math.sqrt(20.0 / (math.pi * 1.8 * DENSITY))
    expected = RHO / (2 * math.pi * 1.8) * (math.log(4 * 1.8 / r_f) - 1)
    actual = depleted_anode_resistance(AnodeType.STAND_OFF, 2.0, 0.1076, RHO, 200.0, 0.90)
    assert actual == pytest.approx(expected, rel=1e-12)
    assert round(actual, 6) == 0.114118


def test_long_flush_depleted_anode_is_a_semicylinder():
    """Sec. 7.9.4: semicylinder of length 0.9 L in the long flush formula."""
    # L = 1.2, w = 0.15, t = 0.06, m = 25 kg, u = 0.85.
    r_f = math.sqrt(2 * 0.15 * 25.0 / (math.pi * 1.08 * DENSITY))
    expected = RHO / (1.08 + 2 * r_f)  # rho / (2 S), S = (L_f + 2 r_f) / 2
    result = design_cp_system(_flush(1.2, 0.15, 0.06, 25.0, 0.85, area=900.0), edition="2005")
    assert result.anode_resistance_ohm == pytest.approx(round(RHO / 1.35, 6))
    assert result.final_anode_resistance_ohm == pytest.approx(round(expected, 6))
    assert result.final_anode_resistance_ohm == 0.263921


def test_short_flush_fresh_area_has_sides_and_final_area_is_footprint():
    """Fresh plate exposes face and sides; final area is the face L w (Sec. 7.9.6)."""
    # L = 0.5, w = 0.2, t = 0.05: A_fresh = 0.1 + 2 (0.7) 0.05 = 0.17 m2.
    assert fresh_short_flush_area(0.5, 0.2, 0.05) == pytest.approx(0.17)
    result = design_cp_system(_flush(0.5, 0.2, 0.05, 10.0, 0.80), edition="2010")
    assert result.anode_resistance_ohm == pytest.approx(round(0.315 * RHO / math.sqrt(0.17), 6))
    assert result.final_anode_resistance_ohm == pytest.approx(round(0.315 * RHO / math.sqrt(0.10), 6))
    assert (result.anode_resistance_ohm, result.final_anode_resistance_ohm) == (0.229196, 0.298835)


def test_explicit_exposed_area_still_describes_the_fresh_anode():
    params = _flush(0.5, 0.2, 0.05, 10.0, 0.80).model_copy(update={"anode_exposed_area_m2": 0.25})
    result = design_cp_system(params, edition="2010")
    assert result.anode_resistance_ohm == pytest.approx(round(0.315 * RHO / 0.5, 6))
    assert result.final_anode_resistance_ohm == 0.298835


def test_depleted_semicylinder_outside_long_flush_formula_is_refused():
    # Square section at the long-flush limit, solid alloy (0.4 x 0.1 x 0.1 m,
    # 11 kg), u = 0.5: r_f = sqrt(2 x 5.5 / (pi 0.36 x 2750)) = 0.0595 m, so
    # the depleted width 0.119 m exceeds L_f / 4 = 0.09 m.
    with pytest.raises(ValueError, match="long_flush requires"):
        depleted_anode_resistance(
            AnodeType.FLUSH_MOUNT, 0.4, 0.05, RHO, 11.0, 0.5, width_m=0.1, thickness_m=0.1,
        )


def test_b401_2010_edition_label_carries_the_april_2011_amendment():
    assert standard_for_edition("2010") == "DNV-RP-B401 (October 2010, amended April 2011)"
