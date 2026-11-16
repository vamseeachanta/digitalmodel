"""Illustrative example inputs; independent geometry and mass-balance checks."""

from dataclasses import FrozenInstanceError, replace
import math

import pytest

from digitalmodel.drilling_riser.global_model.build import MIN_OD_M, hydrodynamic_od_m
from digitalmodel.drilling_riser.section import cross_sectional_area, moment_of_inertia
from digitalmodel.subsea.capping_stack.deployment import G, submerged_weight
from digitalmodel.subsea.flexible_pipes.hose_properties import (
    AnnularStiffnessInput,
    DiameterSegment,
    HoseMassInput,
    annular_stiffness_ratio,
    hose_mass_properties,
    volume_equivalent_diameter,
)


def illustrative_hose():
    """Illustrative example: supplied aggregate dry mass, independent densities."""
    return HoseMassInput(
        length_m=4.0,
        dry_mass_kg=800.0,
        bore_diameter_m=0.3,
        buoyancy_diameter_m=0.5,
        contents_density_kg_m3=900.0,
        water_density_kg_m3=1000.0,
    )


def test_hose_contents_and_displacement_from_cylinder_volumes():
    result = hose_mass_properties(illustrative_hose())
    # Illustrative example: V = pi*r^2*L, evaluated independently in radius form.
    assert result.dry_mass_per_length_kg_m == pytest.approx(200.0)
    assert result.contents_mass_kg == pytest.approx(81 * math.pi)
    assert result.displaced_water_mass_kg == pytest.approx(250 * math.pi)
    assert result.empty_submerged_mass_kg_equivalent == pytest.approx(800 - 250 * math.pi)
    assert result.filled_submerged_mass_kg_equivalent == pytest.approx(800 - 169 * math.pi)


def test_contents_density_and_dry_mass_are_independent():
    data = illustrative_hose()
    result = hose_mass_properties(data)
    changed = hose_mass_properties(replace(data, contents_density_kg_m3=1800.0))
    assert changed.contents_mass_kg == pytest.approx(2 * result.contents_mass_kg)
    assert changed.empty_submerged_mass_kg_equivalent == result.empty_submerged_mass_kg_equivalent
    assert changed.filled_submerged_mass_kg_equivalent - result.filled_submerged_mass_kg_equivalent == pytest.approx(result.contents_mass_kg)


def test_buoyant_hose_preserves_negative_apparent_mass():
    result = hose_mass_properties(replace(illustrative_hose(), dry_mass_kg=100.0))
    assert result.empty_submerged_mass_kg_equivalent == pytest.approx(100 - 250 * math.pi)
    assert result.empty_submerged_mass_kg_equivalent < 0


def test_empty_contents_and_zero_bore_limits():
    for update in ({"contents_density_kg_m3": 0.0}, {"bore_diameter_m": 0.0}):
        result = hose_mass_properties(replace(illustrative_hose(), **update))
        assert result.contents_mass_kg == 0.0
        assert math.copysign(1.0, result.contents_mass_kg) == 1.0
        assert result.filled_submerged_mass_kg_equivalent == result.empty_submerged_mass_kg_equivalent


def test_doubling_length_and_total_dry_mass_preserves_linear_density():
    data = illustrative_hose()
    a = hose_mass_properties(data)
    b = hose_mass_properties(replace(data, length_m=8.0, dry_mass_kg=1600.0))
    assert b.dry_mass_per_length_kg_m == a.dry_mass_per_length_kg_m
    assert b.filled_submerged_mass_kg_equivalent == pytest.approx(2 * a.filled_submerged_mass_kg_equivalent)


@pytest.mark.parametrize("field,value", [
    ("length_m", 0), ("length_m", -2),
    ("dry_mass_kg", -2), ("bore_diameter_m", -0.1),
    ("bore_diameter_m", 0.5), ("buoyancy_diameter_m", 0.1),
    ("buoyancy_diameter_m", 0), ("contents_density_kg_m3", -2),
    ("water_density_kg_m3", 0), ("water_density_kg_m3", -2),
])
def test_rejects_invalid_hose_dimensions_and_densities(field, value):
    with pytest.raises(ValueError):
        replace(illustrative_hose(), **{field: value})


@pytest.mark.parametrize("field", list(HoseMassInput.__dataclass_fields__))
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf, True])
def test_rejects_nonfinite_and_boolean_hose_inputs(field, value):
    with pytest.raises(ValueError):
        replace(illustrative_hose(), **{field: value})


def test_requires_explicit_densities():
    with pytest.raises(TypeError):
        HoseMassInput(length_m=4.0, dry_mass_kg=800.0,
                      bore_diameter_m=0.3, buoyancy_diameter_m=0.5)


def test_input_and_output_are_frozen():
    data = illustrative_hose()
    with pytest.raises(FrozenInstanceError):
        data.length_m = 8.0
    result = hose_mass_properties(data)
    with pytest.raises(FrozenInstanceError):
        result.contents_mass_kg = 0.0


def test_equivalent_diameter_conserves_total_displaced_volume():
    # Illustrative example: weighted squared diameter is 13/25 m^2.
    result = volume_equivalent_diameter((DiameterSegment(2.0, 0.4), DiameterSegment(6.0, 0.8)))
    assert result == pytest.approx(math.sqrt(13) / 5)
    assert math.pi * (result / 2) ** 2 * 8 == pytest.approx(
        math.pi * 0.2**2 * 2 + math.pi * 0.4**2 * 6
    )


def test_equivalent_diameter_matches_existing_per_metre_conversion():
    # Illustrative example: average displaced volume over an 8 m assembly.
    segments = (DiameterSegment(2.0, 0.4), DiameterSegment(6.0, 0.8))
    volume_per_m = sum(
        cross_sectional_area(segment.buoyancy_diameter_m, 0.0) * segment.length_m
        for segment in segments
    ) / 8.0
    assert volume_equivalent_diameter(segments) == pytest.approx(
        hydrodynamic_od_m(volume_per_m)
    )


def test_zero_displacement_differs_from_existing_minimum_diameter():
    assert hydrodynamic_od_m(0.0) == MIN_OD_M
    assert volume_equivalent_diameter((DiameterSegment(4.0, 0.0),)) == 0.0


def test_equivalent_diameter_segmentation_and_equal_diameter_identities():
    one = volume_equivalent_diameter((DiameterSegment(8.0, 0.4),))
    split = volume_equivalent_diameter((DiameterSegment(2.0, 0.4), DiameterSegment(6.0, 0.4)))
    assert split == pytest.approx(one)
    assert one == pytest.approx(0.4)


def test_zero_displacement_length_contributes_to_average():
    result = volume_equivalent_diameter((DiameterSegment(4.0, 0.0), DiameterSegment(4.0, 0.6)))
    assert result == pytest.approx(0.6 / math.sqrt(2))
    assert volume_equivalent_diameter((DiameterSegment(4.0, 0.0),)) == 0.0


def test_equivalent_diameter_avoids_unnecessary_overflow():
    assert volume_equivalent_diameter((DiameterSegment(1e200, 1e200),) * 2) == pytest.approx(1e200)


def test_rejects_empty_segments():
    with pytest.raises(ValueError):
        volume_equivalent_diameter(())


@pytest.mark.parametrize("length,diameter", [
    (0, 0.4), (-2, 0.4), (2, -0.1), (math.inf, 0.4),
    (2, math.nan), (True, 0.4), (2, False),
])
def test_rejects_invalid_equivalent_diameter_segments(length, diameter):
    with pytest.raises(ValueError):
        DiameterSegment(length, diameter)


def test_annular_ratio_uses_existing_geometry_and_unchanged_bore():
    data = AnnularStiffnessInput(outer_diameter_m=0.4, inner_diameter_m=0.2,
                                enlarged_outer_diameter_m=0.6)
    # Illustrative example: subtract the fourth powers of the radii.
    assert annular_stiffness_ratio(data) == pytest.approx(16 / 3)
    assert annular_stiffness_ratio(replace(data, enlarged_outer_diameter_m=0.4)) == pytest.approx(1)
    solid = AnnularStiffnessInput(outer_diameter_m=0.4, inner_diameter_m=0.0,
                                 enlarged_outer_diameter_m=0.8)
    assert annular_stiffness_ratio(solid) == pytest.approx(16)


@pytest.mark.parametrize("outer,inner,enlarged", [
    (0, 0, 1), (0.4, -0.1, 0.6), (0.4, 0.4, 0.6),
    (0.4, 0.2, 0.3), (0.4, 0.2, math.inf),
    (math.nan, 0.2, 0.6), (True, 0.2, 2), (0.4, False, 0.6),
])
def test_rejects_invalid_annular_ratio_inputs(outer, inner, enlarged):
    with pytest.raises(ValueError):
        AnnularStiffnessInput(outer_diameter_m=outer, inner_diameter_m=inner,
                             enlarged_outer_diameter_m=enlarged)


def test_rejects_unrepresentable_mass_and_inertia_outputs():
    with pytest.raises(ValueError):
        hose_mass_properties(replace(illustrative_hose(), length_m=1e300,
                                     buoyancy_diameter_m=1e100))
    with pytest.raises(ValueError):
        annular_stiffness_ratio(AnnularStiffnessInput(
            outer_diameter_m=1e100, inner_diameter_m=0.0,
            enlarged_outer_diameter_m=2e100))


def test_existing_geometry_reuse_patterns():
    # Illustrative example: SI circle identities.
    assert cross_sectional_area(2.0, 0.0) == pytest.approx(math.pi)
    assert moment_of_inertia(2.0, 0.0) == pytest.approx(math.pi / 4)


def test_existing_float_balance_and_annular_projected_area_reuse_patterns():
    # Illustrative example: a float displaces 1 m^3 and has 750 kg net uplift.
    displaced_kg = -submerged_weight(0.0, 1.0, 1000.0) / G
    dry_kg = -submerged_weight(750.0, 1.0, 1000.0) / G
    assert displaced_kg == pytest.approx(1000.0)
    assert dry_kg == pytest.approx(250.0)
    assert -submerged_weight(dry_kg, 1.0, 1000.0) / G == pytest.approx(750.0)
    assert cross_sectional_area(2.0, 1.0) == pytest.approx(3 * math.pi / 4)


def test_equivalent_diameter_retains_small_weighted_contributions():
    # Illustrative numerical limit: two equal contributions after L*D^2 weighting.
    segments = (DiameterSegment(1e300, 1e-100), DiameterSegment(1e-300, 1e200))
    assert volume_equivalent_diameter(segments) == pytest.approx(
        math.sqrt(2) * 1e-100, rel=1e-12, abs=0.0
    )
