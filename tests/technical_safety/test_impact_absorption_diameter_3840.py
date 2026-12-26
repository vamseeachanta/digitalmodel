"""D in DNV-RP-C204 (October 2010) Eq. (3.6): what the source states (#3840).

The free publisher copy (rules.dnv.com, read 26 Dec 2026) defines D in
Sec. 1.6 Symbols, page 8, as the diameter of circular sections, and Sec. 3.6,
page 14, uses D without saying outer or mid-wall. The outer-diameter reading
is therefore an assumption, and every dent result carries that status.
"""

import pytest

from digitalmodel.technical_safety.impact_absorption import (
    DEFAULT_EDITION,
    DENT_CURVES,
    TubularDentInput,
    dent_depth_for_energy,
    residual_axial_after_impact,
)


def _tube():
    return TubularDentInput(diameter_m=1.0, wall_thickness_m=0.025,
                            yield_strength_pa=355e6, contact_width_m=0.0)


def test_curve_records_where_d_is_defined_and_that_outer_is_assumed():
    curve = DENT_CURVES[DEFAULT_EDITION]
    assert curve.diameter_status == "assumed"
    assert curve.diameter_reading == "outer"
    assert "Sec. 1.6" in curve.diameter_locator
    assert "page 8" in curve.diameter_locator


def test_constants_match_the_publisher_copy_of_eq_3_6():
    # Sec. 3.6, page 14: c1 = 22 + 1.2 B/D, c2 = 1.925 / (3.5 + B/D);
    # Figure 3-8 plots B/D 0 to 2 and w_d/D 0 to 0.5.
    curve = DENT_CURVES[DEFAULT_EDITION]
    assert (curve.c1_base, curve.c1_slope) == (22.0, 1.2)
    assert (curve.c2_numerator, curve.c2_offset) == (1.925, 3.5)
    assert (curve.b_over_d_max, curve.dent_ratio_max) == (2.0, 0.5)


def test_dent_result_carries_the_diameter_status():
    dent = dent_depth_for_energy(_tube(), 0.1403e6)
    assert dent.dent_depth_m == pytest.approx(0.100, abs=5e-4)
    assert dent.diameter_status == "assumed"
    assert "outer" in dent.diameter_basis and "Sec. 1.6" in dent.diameter_basis


def test_residual_axial_hand_off_keeps_the_status():
    result = residual_axial_after_impact(
        _tube(), 0.05e6, reduced_slenderness=0.5, neutral_axis_bow_ratio=0.001,
        elastic_to_yield_ratio=600.0, axial_demand_ratio=0.5, simply_supported=True,
        sharp_midspan_dent=True, bow_at_plastic_neutral_axis=True,
        has_applied_bending=False, has_hydrostatic_pressure=False)
    assert result.dent.diameter_status == "assumed"
