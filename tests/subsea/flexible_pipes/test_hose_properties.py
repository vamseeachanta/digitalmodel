"""Hose equivalent diameter, mass balance, property transfer and buoyancy.

All inputs are neutral illustrative values. Expected values are hand formulas,
closed-form identities or limiting cases written in the test.
"""

from math import inf, isclose, nan, pi, sqrt

import pytest

from digitalmodel.subsea.flexible_pipes.hose_properties import (
    AnnularSection,
    BendRadiusInput,
    BuoyancyRequirementInput,
    DiameterSegment,
    FloatMassInput,
    HoseMassInput,
    PropertyScaleInput,
    TransitionInput,
    equivalent_buoyancy_diameter,
    float_mass,
    hose_mass,
    minimum_bend_radius,
    required_displaced_mass,
    scale_annular_property,
    transition_property,
)

REL = 1e-12


def test_equivalent_diameter_preserves_volume():
    segments = (DiameterSegment(3.0, 0.4), DiameterSegment(1.0, 0.8))
    result = equivalent_buoyancy_diameter(segments)
    assert isclose(result.total_length_m, 4.0, rel_tol=REL)
    assert isclose(result.diameter_m, sqrt((3 * 0.16 + 0.64) / 4), rel_tol=REL)
    # Identity: pi*D_eq**2/4*sum(L) equals the summed cylinder volumes.
    volume = sum(pi * s.outer_diameter_m**2 / 4 * s.length_m for s in segments)
    assert isclose(pi * result.diameter_m**2 / 4 * 4.0, volume, rel_tol=REL)


def test_equivalent_diameter_of_uniform_profile_is_that_diameter():
    result = equivalent_buoyancy_diameter([DiameterSegment(2.0, 0.5), DiameterSegment(7.0, 0.5)])
    assert isclose(result.diameter_m, 0.5, rel_tol=REL)


def test_hose_mass_balance():
    result = hose_mass(HoseMassInput(10.0, 1500.0, 0.2, 0.5, 800.0, 1000.0))
    contents = 800.0 * pi * 0.2**2 / 4 * 10.0
    displaced = 1000.0 * pi * 0.5**2 / 4 * 10.0
    assert isclose(result.dry_mass_per_length_kg_m, 150.0, rel_tol=REL)
    assert isclose(result.contents_mass_kg, contents, rel_tol=REL)
    assert isclose(result.displaced_mass_kg, displaced, rel_tol=REL)
    assert isclose(result.empty_submerged_mass_kg, 1500.0 - displaced, rel_tol=REL)
    assert isclose(result.filled_submerged_mass_kg, 1500.0 + contents - displaced, rel_tol=REL)


def test_hose_mass_negative_submerged_mass_is_net_uplift():
    result = hose_mass(HoseMassInput(10.0, 100.0, 0.0, 0.5, 0.0, 1000.0))
    assert result.filled_submerged_mass_kg < 0
    assert result.contents_mass_kg == 0.0


def test_scale_by_area_and_second_moment():
    reference, target = AnnularSection(0.4, 0.2), AnnularSection(0.5, 0.3)
    area = scale_annular_property(PropertyScaleInput(1000.0, reference, target, "area"))
    assert isclose(area.ratio, (0.25 - 0.09) / (0.16 - 0.04), rel_tol=REL)
    assert isclose(area.value, 1000.0 * area.ratio, rel_tol=REL)
    inertia = scale_annular_property(PropertyScaleInput(50.0, reference, target, "second_moment"))
    assert isclose(inertia.ratio, (0.5**4 - 0.3**4) / (0.4**4 - 0.2**4), rel_tol=REL)
    assert isclose(inertia.value, 50.0 * inertia.ratio, rel_tol=REL)


def test_scale_to_same_section_is_identity():
    section = AnnularSection(0.4, 0.2)
    for basis in ("area", "second_moment"):
        assert isclose(scale_annular_property(PropertyScaleInput(7.0, section, section, basis)).value, 7.0, rel_tol=REL)


def test_transition_property_end_points_and_midpoint():
    assert transition_property(TransitionInput(100.0, 3.0, 0.0)) == 100.0
    assert isclose(transition_property(TransitionInput(100.0, 3.0, 1.0)), 300.0, rel_tol=REL)
    assert isclose(transition_property(TransitionInput(100.0, 3.0, 0.5)), 200.0, rel_tol=REL)


def test_minimum_bend_radius():
    assert isclose(minimum_bend_radius(BendRadiusInput(0.3, 6.0)), 1.8, rel_tol=REL)


def test_float_mass():
    result = float_mass(FloatMassInput(2.0, 1200.0, 1000.0))
    assert isclose(result.displaced_mass_kg, 2000.0, rel_tol=REL)
    assert isclose(result.dry_mass_kg, 800.0, rel_tol=REL)


def test_required_displaced_mass():
    value = required_displaced_mass(BuoyancyRequirementInput(300.0, 100.0, 0.25))
    assert isclose(value, 1.25 * 400.0, rel_tol=REL)


@pytest.mark.parametrize("bad", [nan, inf, -0.1, True, "0.2"])
def test_section_rejects_invalid_diameter(bad):
    with pytest.raises(ValueError):
        AnnularSection(bad, 0.1)


def test_section_requires_bore_below_outer():
    with pytest.raises(ValueError):
        AnnularSection(0.3, 0.3)


def test_segment_and_profile_validation():
    with pytest.raises(ValueError):
        DiameterSegment(0.0, 0.5)
    with pytest.raises(ValueError):
        equivalent_buoyancy_diameter([])
    with pytest.raises(ValueError):
        equivalent_buoyancy_diameter([(1.0, 0.5)])


@pytest.mark.parametrize("data", [
    HoseMassInput(0.0, 100.0, 0.2, 0.5, 800.0, 1000.0),
    HoseMassInput(10.0, -1.0, 0.2, 0.5, 800.0, 1000.0),
    HoseMassInput(10.0, 100.0, 0.6, 0.5, 800.0, 1000.0),
    HoseMassInput(10.0, 100.0, 0.2, 0.5, -1.0, 1000.0),
    HoseMassInput(10.0, 100.0, 0.2, 0.5, 800.0, 0.0),
])
def test_hose_mass_rejects_invalid_inputs(data):
    with pytest.raises(ValueError):
        hose_mass(data)


def test_scale_rejects_unknown_basis():
    section = AnnularSection(0.4, 0.2)
    with pytest.raises(ValueError):
        scale_annular_property(PropertyScaleInput(1.0, section, section, "polar"))


def test_other_validation():
    with pytest.raises(ValueError):
        transition_property(TransitionInput(100.0, 3.0, 1.5))
    with pytest.raises(ValueError):
        transition_property(TransitionInput(100.0, 0.0, 0.5))
    with pytest.raises(ValueError):
        minimum_bend_radius(BendRadiusInput(0.3, 0.0))
    with pytest.raises(ValueError):
        float_mass(FloatMassInput(1.0, 1500.0, 1000.0))
    with pytest.raises(ValueError):
        required_displaced_mass(BuoyancyRequirementInput(0.0, 0.0, 0.25))
    with pytest.raises(ValueError):
        required_displaced_mass(BuoyancyRequirementInput(300.0, 100.0, -0.1))
