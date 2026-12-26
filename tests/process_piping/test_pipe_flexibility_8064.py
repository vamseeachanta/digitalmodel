"""Independent hand checks for the pipe flexibility and wall-thickness screen (#8064).

Reference pipe: NPS 12 (OD 323.9 mm), ordered wall 17.48 mm, 10 MPa internal
gauge pressure, design temperature 200 C, installed at 20 C, 3 mm corrosion
allowance, 12.5 % negative mill tolerance, seamless (E = W = 1, Y = 0.4).
B31.3 allowable stress at temperature 138 MPa, cold allowable 138 MPa, hot
allowable 130 MPa, stress range factor f = 1, modulus 193 GPa, linear thermal
expansion coefficient 1.2e-5 /C. Every allowable is a test input, not a value
read from a code table.
"""

import math

import pytest

from digitalmodel.process_piping.pipe_flexibility import (
    FlexibilityCase,
    allowable_displacement_stress_range,
    guided_cantilever_leg,
    pipe_flexibility_screen,
    screen_flexibility,
)
from digitalmodel.subsea.pipeline.thermal_expansion import free_thermal_expansion

EXACT = {"rel": 1e-9}


@pytest.fixture
def case():
    return FlexibilityCase(
        outside_diameter_m=0.3239,
        nominal_wall_m=0.01748,
        corrosion_allowance_m=0.003,
        mill_tolerance_fraction=0.125,
        design_pressure_pa=10e6,
        design_temperature_c=200.0,
        install_temperature_c=20.0,
        anchor_spacing_m=30.0,
        leg_lengths_m=(6.0, 4.0),
        thermal_expansion_coefficient_per_c=1.2e-5,
        elastic_modulus_pa=193e9,
        cold_allowable_stress_pa=138e6,
        hot_allowable_stress_pa=130e6,
        stress_range_factor=1.0,
        allowable_stress_pa=138e6,
        quality_factor=1.0,
        weld_strength_factor=1.0,
        y=0.4,
    )


def test_allowable_displacement_stress_range_eq_1a():
    """S_A = f(1.25 Sc + 0.25 Sh): 1.0*(1.25*138 + 0.25*130) = 205.0 MPa."""
    r = allowable_displacement_stress_range(
        cold_allowable_stress_pa=138e6,
        hot_allowable_stress_pa=130e6,
        stress_range_factor=1.0,
    )
    assert r.stress_range_pa == pytest.approx(205.0e6, **EXACT)
    assert r.liberal_allowance_applied is False


def test_allowable_displacement_stress_range_eq_1b_liberal():
    """Eq. (1b) with S_L = 40 MPa: 1.0*[1.25*(138+130) - 40] = 295.0 MPa."""
    r = allowable_displacement_stress_range(
        cold_allowable_stress_pa=138e6,
        hot_allowable_stress_pa=130e6,
        stress_range_factor=1.0,
        sustained_longitudinal_stress_pa=40e6,
    )
    assert r.stress_range_pa == pytest.approx(295.0e6, **EXACT)
    assert r.liberal_allowance_applied is True


def test_guided_cantilever_closed_form():
    """L_req = sqrt(3 E D delta / S_A) and the stress at L_req equals S_A."""
    e, d, delta, sa = 193e9, 0.3239, 0.0648, 205.0e6
    expected = math.sqrt(3 * e * d * delta / sa)
    r = guided_cantilever_leg(
        leg_length_m=expected,
        outside_diameter_m=d,
        nominal_wall_m=0.01748,
        absorbed_growth_m=delta,
        elastic_modulus_pa=e,
        allowable_stress_range_pa=sa,
    )
    assert r.required_leg_length_m == pytest.approx(expected, **EXACT)
    assert r.bending_stress_range_pa == pytest.approx(sa, **EXACT)
    assert r.utilisation == pytest.approx(1.0, **EXACT)


def test_guided_cantilever_anchor_force_closed_form():
    """F = 12 E I delta / L^3 for the fixed-guided leg; I from the nominal wall."""
    e, d, t, delta, lgth = 193e9, 0.3239, 0.01748, 0.0648, 8.0
    inertia = math.pi * (d**4 - (d - 2 * t) ** 4) / 64
    r = guided_cantilever_leg(
        leg_length_m=lgth,
        outside_diameter_m=d,
        nominal_wall_m=t,
        absorbed_growth_m=delta,
        elastic_modulus_pa=e,
        allowable_stress_range_pa=205.0e6,
    )
    assert r.second_moment_of_area_m4 == pytest.approx(inertia, **EXACT)
    assert r.anchor_force_n == pytest.approx(12 * e * inertia * delta / lgth**3, **EXACT)
    # Bending stress 3 E D delta / L^2 at this leg, below the allowable.
    assert r.bending_stress_range_pa == pytest.approx(
        3 * e * d * delta / lgth**2, **EXACT
    )
    assert r.utilisation < 1.0


def test_free_growth_agrees_with_thermal_expansion_function(case):
    """The screen reuses free_thermal_expansion; no second growth formula."""
    r = screen_flexibility(case)
    assert r.free_thermal_growth_m == pytest.approx(
        free_thermal_expansion(30.0, 1.2e-5, 180.0), **EXACT
    )
    assert r.free_thermal_growth_m == pytest.approx(0.0648, **EXACT)


def test_wall_thickness_matches_b31_3_pressure_thickness(case):
    """Wall results come from pressure_thickness: 10e6*0.3239/(2*(138e6+0.4*10e6))."""
    r = screen_flexibility(case)
    assert r.pressure_design_thickness_m == pytest.approx(0.01140492958, rel=1e-9)
    assert r.minimum_finished_thickness_m == pytest.approx(0.01440492958, rel=1e-9)
    assert r.minimum_nominal_thickness_m == pytest.approx(0.01646277666, rel=1e-9)
    assert r.nominal_wall_adequate is True


def test_mawp_round_trip_at_the_ordered_wall(case):
    """MAWP inverts eq. (3a) at the available wall: P = 2 S E W t/(D - 2 Y t)."""
    r = screen_flexibility(case)
    t = 0.01748 * (1 - 0.125) - 0.003
    assert r.available_wall_m == pytest.approx(t, **EXACT)
    assert r.mawp_pa == pytest.approx(
        2 * 138e6 * t / (0.3239 - 2 * 0.4 * t), **EXACT
    )
    assert r.mawp_pa > case.design_pressure_pa


def test_governing_leg_is_the_shortest_and_drives_the_verdict(case):
    """Each leg is screened for the whole free growth; the shortest governs."""
    r = screen_flexibility(case)
    assert [leg.leg_length_m for leg in r.legs] == [6.0, 4.0]
    assert r.governing_leg.leg_length_m == 4.0
    assert r.governing_leg.utilisation == max(leg.utilisation for leg in r.legs)
    assert r.formal_analysis_required is True
    assert any("utilisation" in note for note in r.notes)


def test_long_legs_pass_but_no_code_exemption_without_the_constant(case):
    """A passing utilisation is not a 319.4.1 exemption on its own."""
    long_case = type(case)(**{**case.__dict__, "leg_lengths_m": (30.0, 30.0)})
    r = screen_flexibility(long_case)
    assert r.governing_leg.utilisation < 1.0
    assert r.formal_analysis_required is True
    assert any("319.4.1" in note for note in r.notes)


def test_simplified_criterion_is_screened_only_from_a_supplied_constant(case):
    """D y/(L - U)^2 <= K1 is evaluated only with the caller's K1 (#8064)."""
    passing = type(case)(
        **{
            **case.__dict__,
            "leg_lengths_m": (30.0, 30.0),
            "simplified_criterion_constant": 208000.0,
            "straight_line_distance_m": 20.0,
        }
    )
    r = screen_flexibility(passing)
    # D in mm, y in mm, (L - U) in m: 323.9*64.8/(30-20)^2 = 209.8872
    assert r.simplified_criterion_value == pytest.approx(209.8872, rel=1e-9)
    assert r.simplified_criterion_satisfied is True
    assert r.formal_analysis_required is False


def test_simplified_criterion_failure_requires_formal_analysis(case):
    strict = type(case)(
        **{
            **case.__dict__,
            "leg_lengths_m": (30.0, 30.0),
            "simplified_criterion_constant": 100.0,
            "straight_line_distance_m": 20.0,
        }
    )
    r = screen_flexibility(strict)
    assert r.simplified_criterion_satisfied is False
    assert r.formal_analysis_required is True


def test_equal_length_and_distance_is_refused(case):
    """(L - U) = 0 is indeterminate; the screen refuses it rather than dividing."""
    bad = type(case)(
        **{
            **case.__dict__,
            "simplified_criterion_constant": 208000.0,
            "straight_line_distance_m": 30.0,
        }
    )
    with pytest.raises(ValueError, match="straight_line_distance_m"):
        screen_flexibility(bad)


def test_cooling_case_uses_the_growth_magnitude(case):
    """Contraction is screened on the same displacement range."""
    cold = type(case)(**{**case.__dict__, "design_temperature_c": -160.0})
    r = screen_flexibility(cold)
    assert r.free_thermal_growth_m < 0
    assert r.absorbed_growth_m == pytest.approx(abs(r.free_thermal_growth_m), **EXACT)


def test_citations_name_the_code_and_the_method(case):
    r = screen_flexibility(case)
    ids = {c.code_id for c in r.citations}
    assert "asme-b31-3" in ids
    assert "guided-cantilever" in ids
    for c in r.citations:
        assert c.section


@pytest.mark.parametrize(
    "field,value",
    [
        ("outside_diameter_m", 0.0),
        ("nominal_wall_m", -0.01),
        ("elastic_modulus_pa", 0.0),
        ("anchor_spacing_m", -1.0),
        ("stress_range_factor", 1.5),
        ("cold_allowable_stress_pa", 0.0),
    ],
)
def test_invalid_inputs_are_refused(case, field, value):
    bad = type(case)(**{**case.__dict__, field: value})
    with pytest.raises(ValueError):
        screen_flexibility(bad)


def test_leg_lengths_must_be_supplied(case):
    bad = type(case)(**{**case.__dict__, "leg_lengths_m": ()})
    with pytest.raises(ValueError, match="leg_lengths_m"):
        screen_flexibility(bad)


def test_named_tool_signature_in_practical_units(case):
    """The mcp-candidate signature of #8064: mm, barg, C, m."""
    r = pipe_flexibility_screen(
        outside_diameter_mm=323.9,
        wall_thickness_mm=17.48,
        design_pressure_barg=100.0,
        design_temp_c=200.0,
        install_temp_c=20.0,
        leg_lengths_m=(6.0, 4.0),
        anchor_spacing_m=30.0,
        corrosion_allowance_mm=3.0,
        mill_tolerance_fraction=0.125,
        allowable_stress_mpa=138.0,
        cold_allowable_stress_mpa=138.0,
        hot_allowable_stress_mpa=130.0,
        elastic_modulus_gpa=193.0,
        thermal_expansion_coefficient_per_c=1.2e-5,
        quality_factor=1.0,
        weld_strength_factor=1.0,
        y=0.4,
        stress_range_factor=1.0,
    )
    assert r["free_thermal_growth_mm"] == pytest.approx(64.8, rel=1e-9)
    assert r["allowable_stress_range_mpa"] == pytest.approx(205.0, rel=1e-9)
    assert r["pressure_design_thickness_mm"] == pytest.approx(11.40492958, rel=1e-9)
    assert r["governing_leg_length_m"] == 4.0
    assert r["formal_analysis_required"] is True
    assert r["edition_basis"]
    assert r["review_block"] == []
