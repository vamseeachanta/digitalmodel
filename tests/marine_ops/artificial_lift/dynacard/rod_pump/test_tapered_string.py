"""Section mechanics from Hooke's law and the published rod-size weights."""

import math
from dataclasses import replace

import pytest

from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump import (
    API_ROD_SIZES,
    YOUNGS_MODULUS_PSI,
    ValidityError,
    analyse,
    analyse_rod_string,
    spring_rate,
)

# Use the upper two Takacs sections as a two-spring hand calculation.
SECTIONS = ((0.750, 2115), (0.625, 2020))
LENGTH = sum(length for _, length in SECTIONS)
WELL = dict(
    rod_diameter_in=0.750, rod_length_ft=LENGTH, surface_stroke_in=120,
    strokes_per_minute=10, plunger_diameter_in=1.5, fluid_level_ft=4800,
    specific_gravity=0.95,
)
# RP 11L Table 4.1, rod No. 76 row (the API form example string): tabulated
# whole-string Er and average weight.
TABLE_ER = 0.804e-6
TABLE_WEIGHT = 1.833
# Hand calculation, E = 3.1e7 psi: 3/4 in, A = 0.44179 in2, 12 x 2115 /
# (A E) = 1.8532e-3 in/lb; 5/8 in, A = 0.30680 in2, 12 x 2020 / (A E) =
# 2.5487e-3 in/lb. Series sum 1/kr = 4.4019e-3 in/lb.
HAND_INV_KR = 4.4019e-3


def test_two_sections_from_hookes_law():
    result = analyse(**WELL, rod_sections=SECTIONS, taper_factor=1.17)
    rod = result.rod_string
    compliances = [
        12 * length / (math.pi * (diameter / 2) ** 2 * YOUNGS_MODULUS_PSI)
        for diameter, length in SECTIONS
    ]
    compliance = sum(compliances)
    weight = (API_ROD_SIZES["3/4"].weight_lb_per_ft * SECTIONS[0][1]
              + API_ROD_SIZES["5/8"].weight_lb_per_ft * SECTIONS[1][1])
    skr = WELL["surface_stroke_in"] / compliance
    assert rod.elastic_constant == pytest.approx(compliance / LENGTH)
    assert rod.spring_rate_lb_per_in == pytest.approx(1 / compliance)
    assert 1 / rod.spring_rate_lb_per_in == pytest.approx(HAND_INV_KR, rel=2e-5)
    assert rod.stroke_spring_product_lb == pytest.approx(skr)
    assert rod.weight_in_air_lb == pytest.approx(weight)
    assert rod.fo_over_skr == pytest.approx(rod.fluid_load_lb / skr)
    assert rod.wrf_over_skr == pytest.approx(rod.buoyant_weight_lb / skr)
    assert [(s.diameter_in, s.length_ft) for s in rod.rod_sections] == list(SECTIONS)
    assert [s.stretch_in for s in rod.rod_sections] == pytest.approx(
        [rod.fluid_load_lb * c for c in compliances]
    )
    assert sum(s.stretch_in for s in rod.rod_sections) == pytest.approx(result.rod_stretch_in)


def test_reciprocal_spring_rates_add_in_series():
    rod = analyse_rod_string(0.75, LENGTH, 120, 1.5, 4800, 0.95, rod_sections=SECTIONS)
    assert 1 / rod.spring_rate_lb_per_in == pytest.approx(
        sum(1 / spring_rate(d, length) for d, length in SECTIONS)
    )


@pytest.mark.parametrize("offset", [-0.1, 0.1])
def test_length_at_tolerance_boundary(offset):
    rod = analyse_rod_string(0.75, LENGTH + offset, 120, 1.5, 4800, 0.95,
                             rod_sections=SECTIONS)
    assert rod.length_ft == LENGTH + offset


def test_length_mismatch():
    with pytest.raises(ValueError, match="length"):
        analyse(**{**WELL, "rod_length_ft": LENGTH + 1}, rod_sections=SECTIONS, taper_factor=1.17)


def test_sections_and_tabulated_elastic_constant_are_exclusive():
    with pytest.raises(ValueError, match="rod_sections.*rod_elastic_constant"):
        analyse(**WELL, rod_sections=SECTIONS, rod_elastic_constant_in_per_lb_ft=TABLE_ER,
                taper_factor=1.17)


@pytest.mark.parametrize("spec", [
    {"rod_sections": SECTIONS}, {"rod_elastic_constant_in_per_lb_ft": TABLE_ER},
])
def test_taper_input_requires_frequency_factor(spec):
    with pytest.raises(ValidityError, match="taper factor"):
        analyse(**WELL, **spec)


def test_single_section_reproduces_all_existing_results_exactly():
    plain = analyse(**WELL)
    section = analyse(**WELL, rod_sections=[(0.75, LENGTH)], taper_factor=1.0)
    assert plain.rod_string.rod_sections is None
    assert replace(section, rod_string=replace(section.rod_string, rod_sections=None)) == plain


def test_weight_override_applies_to_total_length():
    # The 1/2 in Takacs section has no weight entry in API_ROD_SIZES.
    sections = (*SECTIONS, (0.5, 865))
    rod = analyse_rod_string(0.75, 5000, 120, 1.5, 4800, 0.95, rod_sections=sections,
                             weight_lb_per_ft=1.275)
    assert rod.weight_in_air_lb == 1.275 * 5000
    with pytest.raises(ValueError, match="weight_lb_per_ft"):
        analyse_rod_string(0.75, 5000, 120, 1.5, 4800, 0.95, rod_sections=sections)


def test_tabulated_constant_sets_stiffness_without_section_geometry():
    rod = analyse_rod_string(0.875, 5000, 54, 1.5, 4500, 0.90,
                             rod_elastic_constant_in_per_lb_ft=TABLE_ER,
                             weight_lb_per_ft=TABLE_WEIGHT)
    assert rod.rod_sections is None
    assert rod.elastic_constant == TABLE_ER
    assert rod.spring_rate_lb_per_in == 1 / (TABLE_ER * 5000)
    assert rod.weight_in_air_lb == TABLE_WEIGHT * 5000


@pytest.mark.parametrize("er", [0, -TABLE_ER, math.nan, math.inf])
def test_invalid_tabulated_constant(er):
    with pytest.raises(ValueError, match="rod_elastic_constant"):
        analyse_rod_string(0.875, 5000, 54, 1.5, 4500, 0.90, rod_elastic_constant_in_per_lb_ft=er,
                           weight_lb_per_ft=TABLE_WEIGHT)


def test_tabulated_constant_requires_string_weight():
    # Without the tabulated average, the top-rod (7/8 in) weight would be
    # applied to the whole tapered string.
    with pytest.raises(ValueError, match="weight_lb_per_ft"):
        analyse_rod_string(0.875, 5000, 54, 1.5, 4500, 0.90,
                           rod_elastic_constant_in_per_lb_ft=TABLE_ER)


def test_top_diameter_must_match_first_section():
    with pytest.raises(ValueError, match="diameter"):
        analyse_rod_string(0.625, LENGTH, 120, 1.5, 4800, 0.95, rod_sections=SECTIONS)


@pytest.mark.parametrize("sections", [
    [(0.75, LENGTH)], [(0.75, SECTIONS[0][1]), (0.75, SECTIONS[1][1])],
])
def test_single_diameter_sections_are_not_tapered(sections):
    result = analyse(**WELL, rod_sections=sections)
    plain = analyse(**WELL)
    assert result.rod_string.spring_rate_lb_per_in == pytest.approx(
        plain.rod_string.spring_rate_lb_per_in)


@pytest.mark.parametrize("sections", [
    [], [(0.75, LENGTH), (0.625, 0)], [(0.75, LENGTH + 1), (0.625, -1)],
    [(math.nan, LENGTH)], [(math.inf, LENGTH)], [(0.75, math.nan)],
])
def test_invalid_sections(sections):
    with pytest.raises(ValueError):
        analyse_rod_string(0.75, LENGTH, 120, 1.5, 4800, 0.95, rod_sections=sections,
                           weight_lb_per_ft=TABLE_WEIGHT)
