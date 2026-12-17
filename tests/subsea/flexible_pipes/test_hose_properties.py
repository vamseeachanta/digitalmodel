"""Hose equivalent diameter, mass balance, property transfer and buoyancy.

All inputs are neutral illustrative values. Expected values are hand formulas,
closed-form identities or limiting cases written in the test.
"""

import importlib
import math
from dataclasses import FrozenInstanceError, replace
from math import inf, isclose, nan, pi, sqrt

import numpy as np
import pytest

from digitalmodel.common.units import length_in_metres
from digitalmodel.drilling_riser.global_model.build import MIN_OD_M, hydrodynamic_od_m
from digitalmodel.drilling_riser.section import cross_sectional_area, moment_of_inertia
from digitalmodel.hydrostatics.fluid_column import ft_to_m
from digitalmodel.installation.pipelay.integrity import displaced_weight_per_length
from digitalmodel.subsea.capping_stack.deployment import G, submerged_weight
from digitalmodel.subsea.flexible_pipes.cross_section import (
    GRAVITY,
    FlexiblePipeSection,
    Layer,
    LayerType,
)
from digitalmodel.subsea.flexible_pipes.hose_properties import (
    AnnularGeometry,
    AnnularSection,
    AnnularStiffnessInput,
    BendRadiusInput,
    BuoyancyRequirementInput,
    DiameterSegment,
    FloatBuoyancyInput,
    FloatMassInput,
    HoseMassInput,
    HoseReferenceProperties,
    HoseStiffness,
    PropertyScaleInput,
    SubmergedHoseInput,
    TransitionInput,
    _annular_power,
    annular_stiffness_ratio,
    compute_float_mass,
    compute_submerged_hose_mass,
    equivalent_buoyancy_diameter,
    equivalent_buoyancy_diameter_m,
    feet_to_metres,
    flange_stiffness_ratio,
    flange_transition_stiffness,
    float_mass,
    hose_mass,
    hose_mass_properties,
    millimetres_to_metres,
    minimum_bend_radius,
    minimum_bend_radius_m,
    required_displaced_mass,
    scale_annular_property,
    scale_hose_properties,
    total_hose_length_m,
    transition_property,
    volume_equivalent_diameter,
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
    result = equivalent_buoyancy_diameter(
        [DiameterSegment(2.0, 0.5), DiameterSegment(7.0, 0.5)]
    )
    assert isclose(result.diameter_m, 0.5, rel_tol=REL)


def test_hose_mass_balance():
    result = hose_mass(HoseMassInput(10.0, 1500.0, 0.2, 0.5, 800.0, 1000.0))
    contents = 800.0 * pi * 0.2**2 / 4 * 10.0
    displaced = 1000.0 * pi * 0.5**2 / 4 * 10.0
    assert isclose(result.dry_mass_per_length_kg_m, 150.0, rel_tol=REL)
    assert isclose(result.contents_mass_kg, contents, rel_tol=REL)
    assert isclose(result.displaced_mass_kg, displaced, rel_tol=REL)
    assert isclose(result.empty_submerged_mass_kg, 1500.0 - displaced, rel_tol=REL)
    assert isclose(
        result.filled_submerged_mass_kg, 1500.0 + contents - displaced, rel_tol=REL
    )


def test_hose_mass_negative_submerged_mass_is_net_uplift():
    result = hose_mass(HoseMassInput(10.0, 100.0, 0.0, 0.5, 0.0, 1000.0))
    assert result.filled_submerged_mass_kg < 0
    assert result.contents_mass_kg == 0.0


def test_scale_by_area_and_second_moment():
    reference, target = AnnularSection(0.4, 0.2), AnnularSection(0.5, 0.3)
    area = scale_annular_property(PropertyScaleInput(1000.0, reference, target, "area"))
    assert isclose(area.ratio, (0.25 - 0.09) / (0.16 - 0.04), rel_tol=REL)
    assert isclose(area.value, 1000.0 * area.ratio, rel_tol=REL)
    inertia = scale_annular_property(
        PropertyScaleInput(50.0, reference, target, "second_moment")
    )
    assert isclose(inertia.ratio, (0.5**4 - 0.3**4) / (0.4**4 - 0.2**4), rel_tol=REL)
    assert isclose(inertia.value, 50.0 * inertia.ratio, rel_tol=REL)


def test_scale_to_same_section_is_identity():
    section = AnnularSection(0.4, 0.2)
    for basis in ("area", "second_moment"):
        assert isclose(
            scale_annular_property(
                PropertyScaleInput(7.0, section, section, basis)
            ).value,
            7.0,
            rel_tol=REL,
        )


def test_transition_property_end_points_and_midpoint():
    assert transition_property(TransitionInput(100.0, 3.0, 0.0)) == 100.0
    assert isclose(
        transition_property(TransitionInput(100.0, 3.0, 1.0)), 300.0, rel_tol=REL
    )
    assert isclose(
        transition_property(TransitionInput(100.0, 3.0, 0.5)), 200.0, rel_tol=REL
    )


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


@pytest.mark.parametrize(
    "data",
    [
        lambda: HoseMassInput(0.0, 100.0, 0.2, 0.5, 800.0, 1000.0),
        lambda: HoseMassInput(10.0, -1.0, 0.2, 0.5, 800.0, 1000.0),
        lambda: HoseMassInput(10.0, 100.0, 0.6, 0.5, 800.0, 1000.0),
        lambda: HoseMassInput(10.0, 100.0, 0.2, 0.5, -1.0, 1000.0),
        lambda: HoseMassInput(10.0, 100.0, 0.2, 0.5, 800.0, 0.0),
    ],
)
def test_hose_mass_rejects_invalid_inputs(data):
    with pytest.raises(ValueError):
        hose_mass(data())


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


"""Illustrative example inputs; expected values follow independent identities."""


def reference_properties_q0003():
    """Illustrative example, independent of any supplier or measured hose."""
    return HoseReferenceProperties(
        geometry=AnnularGeometry(0.8, 0.4),
        bending_empty_n_m2=16000.0,
        bending_pressurized_n_m2=32000.0,
        torsional_n_m2=48000.0,
        axial_empty_n=800000.0,
        axial_pressurized_n=1200000.0,
        breaking_strength_n=200000.0,
    )


def test_equivalent_diameter_preserves_cylinder_volume_q0003():
    segments = (DiameterSegment(2.0, 0.2), DiameterSegment(6.0, 0.4))
    diameter = equivalent_buoyancy_diameter_m(segments)
    volume_m3 = pi * 0.1**2 * 2.0 + pi * 0.2**2 * 6.0
    assert total_hose_length_m(segments) == 8.0
    assert pi * (diameter / 2.0) ** 2 * 8.0 == pytest.approx(volume_m3)
    assert diameter == pytest.approx(sqrt(13) / 10, rel=1e-12)


def test_equivalent_diameter_is_independent_of_subdivision_and_order_q0003():
    one = (DiameterSegment(8.0, 0.4),)
    split = (DiameterSegment(3.0, 0.4), DiameterSegment(5.0, 0.4))
    assert equivalent_buoyancy_diameter_m(one) == pytest.approx(0.4)
    assert equivalent_buoyancy_diameter_m(split) == pytest.approx(0.4)
    assert equivalent_buoyancy_diameter_m(split[::-1]) == pytest.approx(0.4)
    assert equivalent_buoyancy_diameter_m((DiameterSegment(2.0, 0.0),)) == 0


@pytest.mark.parametrize(
    "function", [total_hose_length_m, equivalent_buoyancy_diameter_m]
)
def test_empty_profile_is_rejected_q0003(function):
    with pytest.raises(ValueError):
        function(())


def test_uniform_geometric_scale_gives_fourth_and_second_power_laws_q0003():
    reference = reference_properties_q0003()
    result = scale_hose_properties(reference, AnnularGeometry(0.4, 0.2))
    assert result.bending_empty_n_m2 == pytest.approx(1000.0)
    assert result.bending_pressurized_n_m2 == pytest.approx(2000.0)
    assert result.torsional_n_m2 == pytest.approx(3000.0)
    assert result.axial_empty_n == pytest.approx(200000.0)
    assert result.axial_pressurized_n == pytest.approx(300000.0)
    assert result.breaking_strength_n == pytest.approx(50000.0)


def test_identity_and_different_bore_scaling_q0003():
    reference = reference_properties_q0003()
    assert scale_hose_properties(reference, reference.geometry) == reference
    solid = scale_hose_properties(reference, AnnularGeometry(0.8, 0.0))
    assert solid.axial_empty_n == pytest.approx(reference.axial_empty_n * 4 / 3)
    assert solid.bending_empty_n_m2 == pytest.approx(
        reference.bending_empty_n_m2 * 16 / 15
    )


def test_scaling_ratios_match_existing_section_properties_q0003():
    reference = reference_properties_q0003()
    result = scale_hose_properties(reference, AnnularGeometry(0.5, 0.3))
    assert result.axial_empty_n / reference.axial_empty_n == pytest.approx(
        cross_sectional_area(0.5, 0.3) / cross_sectional_area(0.8, 0.4), rel=1e-12
    )
    assert result.bending_empty_n_m2 / reference.bending_empty_n_m2 == pytest.approx(
        moment_of_inertia(0.5, 0.3) / moment_of_inertia(0.8, 0.4), rel=1e-12
    )


@pytest.mark.parametrize("power", [0, 3, 6])
def test_unsupported_annular_powers_are_rejected_q0003(power):
    with pytest.raises(ValueError):
        _annular_power(AnnularGeometry(0.4, 0.2), power)


def test_submerged_hose_mass_by_volume_balance_q0003():
    inputs = SubmergedHoseInput(
        length_m=8.0,
        dry_mass_kg=120.0,
        geometry=AnnularGeometry(0.4, 0.2),
        internal_density_kg_m3=800.0,
        external_density_kg_m3=1000.0,
    )
    result = compute_submerged_hose_mass(inputs)
    fluid = pi * 0.1**2 * 8 * 800
    displacement = pi * 0.2**2 * 8 * 1000
    assert result.dry_mass_per_length_kg_m == 15.0
    assert result.internal_fluid_mass_kg == pytest.approx(fluid)
    assert result.displaced_fluid_mass_kg == pytest.approx(displacement)
    assert result.submerged_mass_kg == pytest.approx(120 + fluid - displacement)
    assert result.submerged_mass_kg == pytest.approx(120 - 256 * pi)
    assert result.submerged_mass_kg < 0


def test_submerged_hose_mass_matches_existing_flexible_pipe_section_q0003():
    section = FlexiblePipeSection(
        [
            Layer(
                layer_type=LayerType.PRESSURE_SHEATH,
                inner_diameter=0.2,
                thickness=0.1,
                density=15 / (pi * (0.2**2 - 0.1**2)),
            )
        ]
    )
    result = compute_submerged_hose_mass(
        SubmergedHoseInput(8, 120, AnnularGeometry(0.4, 0.2), 800, 1000)
    )
    assert section.dry_mass_per_length() == pytest.approx(15)
    assert result.submerged_mass_kg / 8 * GRAVITY == pytest.approx(
        section.submerged_weight_per_length(800, 1000)
    )


def test_displaced_hose_mass_matches_existing_pipelay_displacement_q0003():
    result = compute_submerged_hose_mass(
        SubmergedHoseInput(8, 120, AnnularGeometry(0.4, 0.2), 800, 1000)
    )
    assert result.displaced_fluid_mass_kg / 8 * 9.80665 == pytest.approx(
        displaced_weight_per_length(0.4, 1000)
    )


def test_zero_density_and_neutral_buoyancy_limits_q0003():
    base = SubmergedHoseInput(5.0, 0.0, AnnularGeometry(0.4, 0.0), 0.0, 0.0)
    assert compute_submerged_hose_mass(base).submerged_mass_kg == 0
    assert (
        compute_submerged_hose_mass(replace(base, dry_mass_kg=80)).submerged_mass_kg
        == 80
    )
    displaced = 1000 * pi * 0.2**2 * 5
    neutral = replace(base, dry_mass_kg=displaced, external_density_kg_m3=1000)
    assert compute_submerged_hose_mass(neutral).submerged_mass_kg == pytest.approx(0)


def test_float_mass_and_signed_net_buoyancy_q0003():
    result = compute_float_mass(FloatBuoyancyInput(0.8, 500.0, 1000.0))
    assert result.displaced_fluid_mass_kg == 800
    assert result.dry_mass_kg == 300
    heavy = compute_float_mass(FloatBuoyancyInput(0.8, -100.0, 1000.0))
    assert heavy.dry_mass_kg == 900


def test_bend_radius_requires_an_explicit_dimensionless_factor_q0003():
    assert minimum_bend_radius_m(BendRadiusInput(0.2, 7.0)) == pytest.approx(1.4)


def test_exact_boundary_unit_definitions_q0003():
    assert feet_to_metres(1250.0) == 381.0
    assert millimetres_to_metres(1250.0) == 1.25


@pytest.mark.parametrize("length_ft", [0.0, 1.0, 1250.0])
def test_feet_conversion_matches_existing_converter_q0003(length_ft):
    assert feet_to_metres(length_ft) == ft_to_m(length_ft)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -float("inf"), True, "2"])
def test_nonphysical_numeric_types_are_rejected_q0003(bad):
    constructors = [
        lambda: DiameterSegment(bad, 0.2),
        lambda: DiameterSegment(2.0, bad),
        lambda: AnnularGeometry(bad, 0.1),
        lambda: AnnularGeometry(0.4, bad),
        lambda: BendRadiusInput(0.2, bad),
        lambda: FloatBuoyancyInput(0.8, bad, 1000),
        lambda: replace(reference_properties_q0003(), axial_empty_n=bad),
        lambda: SubmergedHoseInput(8, bad, AnnularGeometry(0.4, 0.2), 800, 1000),
        lambda: feet_to_metres(bad),
        lambda: millimetres_to_metres(bad),
    ]
    for construct in constructors:
        with pytest.raises(ValueError):
            construct()


@pytest.mark.parametrize(
    "construct",
    [
        lambda: DiameterSegment(0, 0.2),
        lambda: DiameterSegment(-2, 0.2),
        lambda: DiameterSegment(2, -0.2),
        lambda: AnnularGeometry(0, 0),
        lambda: AnnularGeometry(0.4, 0.4),
        lambda: AnnularGeometry(0.4, 0.5),
        lambda: AnnularGeometry(0.4, -0.1),
        lambda: BendRadiusInput(0.2, 0),
        lambda: BendRadiusInput(0, 7),
        lambda: FloatBuoyancyInput(0, 0, 1000),
        lambda: FloatBuoyancyInput(0.8, 900, 1000),
        lambda: FloatBuoyancyInput(0.8, 0, 0),
        lambda: replace(reference_properties_q0003(), breaking_strength_n=-1),
        lambda: SubmergedHoseInput(0, 80, AnnularGeometry(0.4, 0.2), 800, 1000),
        lambda: SubmergedHoseInput(8, -1, AnnularGeometry(0.4, 0.2), 800, 1000),
        lambda: SubmergedHoseInput(8, 80, AnnularGeometry(0.4, 0.2), -1, 1000),
        lambda: SubmergedHoseInput(8, 80, AnnularGeometry(0.4, 0.2), 800, -1),
        lambda: feet_to_metres(-1),
        lambda: millimetres_to_metres(-1),
    ],
)
def test_invalid_physical_domains_are_rejected_q0003(construct):
    with pytest.raises(ValueError):
        construct()


def test_inputs_are_frozen_and_coefficients_have_no_defaults_q0003():
    segment = DiameterSegment(2.0, 0.2)
    with pytest.raises(FrozenInstanceError):
        segment.length_m = 3.0
    with pytest.raises(TypeError):
        BendRadiusInput(0.2)
    with pytest.raises(TypeError):
        FloatBuoyancyInput(0.8, 500)


"""Illustrative example inputs; independent geometry and mass-balance checks."""


def illustrative_hose_q0015():
    """Illustrative example: supplied aggregate dry mass, independent densities."""
    return HoseMassInput(
        length_m=4.0,
        dry_mass_kg=800.0,
        bore_diameter_m=0.3,
        buoyancy_diameter_m=0.5,
        contents_density_kg_m3=900.0,
        water_density_kg_m3=1000.0,
    )


def test_hose_contents_and_displacement_from_cylinder_volumes_q0015():
    result = hose_mass_properties(illustrative_hose_q0015())
    assert result.dry_mass_per_length_kg_m == pytest.approx(200.0)
    assert result.contents_mass_kg == pytest.approx(81 * math.pi)
    assert result.displaced_water_mass_kg == pytest.approx(250 * math.pi)
    assert result.empty_submerged_mass_kg_equivalent == pytest.approx(
        800 - 250 * math.pi
    )
    assert result.filled_submerged_mass_kg_equivalent == pytest.approx(
        800 - 169 * math.pi
    )


def test_contents_density_and_dry_mass_are_independent_q0015():
    data = illustrative_hose_q0015()
    result = hose_mass_properties(data)
    changed = hose_mass_properties(replace(data, contents_density_kg_m3=1800.0))
    assert changed.contents_mass_kg == pytest.approx(2 * result.contents_mass_kg)
    assert (
        changed.empty_submerged_mass_kg_equivalent
        == result.empty_submerged_mass_kg_equivalent
    )
    assert (
        changed.filled_submerged_mass_kg_equivalent
        - result.filled_submerged_mass_kg_equivalent
        == pytest.approx(result.contents_mass_kg)
    )


def test_buoyant_hose_preserves_negative_apparent_mass_q0015():
    result = hose_mass_properties(replace(illustrative_hose_q0015(), dry_mass_kg=100.0))
    assert result.empty_submerged_mass_kg_equivalent == pytest.approx(
        100 - 250 * math.pi
    )
    assert result.empty_submerged_mass_kg_equivalent < 0


def test_empty_contents_and_zero_bore_limits_q0015():
    for update in ({"contents_density_kg_m3": 0.0}, {"bore_diameter_m": 0.0}):
        result = hose_mass_properties(replace(illustrative_hose_q0015(), **update))
        assert result.contents_mass_kg == 0.0
        assert math.copysign(1.0, result.contents_mass_kg) == 1.0
        assert (
            result.filled_submerged_mass_kg_equivalent
            == result.empty_submerged_mass_kg_equivalent
        )


def test_doubling_length_and_total_dry_mass_preserves_linear_density_q0015():
    data = illustrative_hose_q0015()
    a = hose_mass_properties(data)
    b = hose_mass_properties(replace(data, length_m=8.0, dry_mass_kg=1600.0))
    assert b.dry_mass_per_length_kg_m == a.dry_mass_per_length_kg_m
    assert b.filled_submerged_mass_kg_equivalent == pytest.approx(
        2 * a.filled_submerged_mass_kg_equivalent
    )


@pytest.mark.parametrize(
    "field,value",
    [
        ("length_m", 0),
        ("length_m", -2),
        ("dry_mass_kg", -2),
        ("bore_diameter_m", -0.1),
        ("bore_diameter_m", 0.5),
        ("buoyancy_diameter_m", 0.1),
        ("buoyancy_diameter_m", 0),
        ("contents_density_kg_m3", -2),
        ("water_density_kg_m3", 0),
        ("water_density_kg_m3", -2),
    ],
)
def test_rejects_invalid_hose_dimensions_and_densities_q0015(field, value):
    with pytest.raises(ValueError):
        replace(illustrative_hose_q0015(), **{field: value})


@pytest.mark.parametrize("field", list(HoseMassInput.__dataclass_fields__))
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf, True])
def test_rejects_nonfinite_and_boolean_hose_inputs_q0015(field, value):
    with pytest.raises(ValueError):
        replace(illustrative_hose_q0015(), **{field: value})


def test_requires_explicit_densities_q0015():
    with pytest.raises(TypeError):
        HoseMassInput(
            length_m=4.0,
            dry_mass_kg=800.0,
            bore_diameter_m=0.3,
            buoyancy_diameter_m=0.5,
        )


def test_input_and_output_are_frozen_q0015():
    data = illustrative_hose_q0015()
    with pytest.raises(FrozenInstanceError):
        data.length_m = 8.0
    result = hose_mass_properties(data)
    with pytest.raises(FrozenInstanceError):
        result.contents_mass_kg = 0.0


def test_equivalent_diameter_conserves_total_displaced_volume_q0015():
    result = volume_equivalent_diameter(
        (DiameterSegment(2.0, 0.4), DiameterSegment(6.0, 0.8))
    )
    assert result == pytest.approx(math.sqrt(13) / 5)
    assert math.pi * (result / 2) ** 2 * 8 == pytest.approx(
        math.pi * 0.2**2 * 2 + math.pi * 0.4**2 * 6
    )


def test_equivalent_diameter_matches_existing_per_metre_conversion_q0015():
    segments = (DiameterSegment(2.0, 0.4), DiameterSegment(6.0, 0.8))
    volume_per_m = (
        sum(
            (
                cross_sectional_area(segment.buoyancy_diameter_m, 0.0)
                * segment.length_m
                for segment in segments
            )
        )
        / 8.0
    )
    assert volume_equivalent_diameter(segments) == pytest.approx(
        hydrodynamic_od_m(volume_per_m)
    )


def test_zero_displacement_differs_from_existing_minimum_diameter_q0015():
    assert hydrodynamic_od_m(0.0) == MIN_OD_M
    assert volume_equivalent_diameter((DiameterSegment(4.0, 0.0),)) == 0.0


def test_equivalent_diameter_segmentation_and_equal_diameter_identities_q0015():
    one = volume_equivalent_diameter((DiameterSegment(8.0, 0.4),))
    split = volume_equivalent_diameter(
        (DiameterSegment(2.0, 0.4), DiameterSegment(6.0, 0.4))
    )
    assert split == pytest.approx(one)
    assert one == pytest.approx(0.4)


def test_zero_displacement_length_contributes_to_average_q0015():
    result = volume_equivalent_diameter(
        (DiameterSegment(4.0, 0.0), DiameterSegment(4.0, 0.6))
    )
    assert result == pytest.approx(0.6 / math.sqrt(2))
    assert volume_equivalent_diameter((DiameterSegment(4.0, 0.0),)) == 0.0


def test_equivalent_diameter_avoids_unnecessary_overflow_q0015():
    assert volume_equivalent_diameter(
        (DiameterSegment(1e200, 1e200),) * 2
    ) == pytest.approx(1e200)


def test_rejects_empty_segments_q0015():
    with pytest.raises(ValueError):
        volume_equivalent_diameter(())


@pytest.mark.parametrize(
    "length,diameter",
    [
        (0, 0.4),
        (-2, 0.4),
        (2, -0.1),
        (math.inf, 0.4),
        (2, math.nan),
        (True, 0.4),
        (2, False),
    ],
)
def test_rejects_invalid_equivalent_diameter_segments_q0015(length, diameter):
    with pytest.raises(ValueError):
        DiameterSegment(length, diameter)


def test_annular_ratio_uses_existing_geometry_and_unchanged_bore_q0015():
    data = AnnularStiffnessInput(
        outer_diameter_m=0.4, inner_diameter_m=0.2, enlarged_outer_diameter_m=0.6
    )
    assert annular_stiffness_ratio(data) == pytest.approx(16 / 3)
    assert annular_stiffness_ratio(
        replace(data, enlarged_outer_diameter_m=0.4)
    ) == pytest.approx(1)
    solid = AnnularStiffnessInput(
        outer_diameter_m=0.4, inner_diameter_m=0.0, enlarged_outer_diameter_m=0.8
    )
    assert annular_stiffness_ratio(solid) == pytest.approx(16)


@pytest.mark.parametrize(
    "outer,inner,enlarged",
    [
        (0, 0, 1),
        (0.4, -0.1, 0.6),
        (0.4, 0.4, 0.6),
        (0.4, 0.2, 0.3),
        (0.4, 0.2, math.inf),
        (math.nan, 0.2, 0.6),
        (True, 0.2, 2),
        (0.4, False, 0.6),
    ],
)
def test_rejects_invalid_annular_ratio_inputs_q0015(outer, inner, enlarged):
    with pytest.raises(ValueError):
        AnnularStiffnessInput(
            outer_diameter_m=outer,
            inner_diameter_m=inner,
            enlarged_outer_diameter_m=enlarged,
        )


def test_rejects_unrepresentable_mass_and_inertia_outputs_q0015():
    with pytest.raises(ValueError):
        hose_mass_properties(
            replace(
                illustrative_hose_q0015(), length_m=1e300, buoyancy_diameter_m=1e100
            )
        )
    with pytest.raises(ValueError):
        annular_stiffness_ratio(
            AnnularStiffnessInput(
                outer_diameter_m=1e100,
                inner_diameter_m=0.0,
                enlarged_outer_diameter_m=2e100,
            )
        )


def test_existing_geometry_reuse_patterns_q0015():
    assert cross_sectional_area(2.0, 0.0) == pytest.approx(math.pi)
    assert moment_of_inertia(2.0, 0.0) == pytest.approx(math.pi / 4)


def test_existing_float_balance_and_annular_projected_area_reuse_patterns_q0015():
    displaced_kg = -submerged_weight(0.0, 1.0, 1000.0) / G
    dry_kg = -submerged_weight(750.0, 1.0, 1000.0) / G
    assert displaced_kg == pytest.approx(1000.0)
    assert dry_kg == pytest.approx(250.0)
    assert -submerged_weight(dry_kg, 1.0, 1000.0) / G == pytest.approx(750.0)
    assert cross_sectional_area(2.0, 1.0) == pytest.approx(3 * math.pi / 4)


def test_equivalent_diameter_retains_small_weighted_contributions_q0015():
    segments = (DiameterSegment(1e300, 1e-100), DiameterSegment(1e-300, 1e200))
    assert volume_equivalent_diameter(segments) == pytest.approx(
        math.sqrt(2) * 1e-100, rel=1e-12, abs=0.0
    )


"""Illustrative example inputs; analytical identities independent of source data."""


def test_equivalent_diameter_preserves_displaced_volume_q0027():
    segments = (DiameterSegment(2.0, 0.5), DiameterSegment(6.0, 1.5))
    diameter = equivalent_buoyancy_diameter_m(segments)
    assert diameter == pytest.approx(sqrt(1.75), rel=1e-14)
    assert pi / 4 * diameter**2 * 8 == pytest.approx(3.5 * pi)


def test_equivalent_diameter_is_invariant_to_segmentation_q0027():
    whole = (DiameterSegment(8.0, 1.0),)
    split = (DiameterSegment(3.0, 1.0), DiameterSegment(5.0, 1.0))
    assert equivalent_buoyancy_diameter_m(whole) == 1.0
    assert equivalent_buoyancy_diameter_m(split) == 1.0


def test_diameter_segment_accepts_numpy_integer_inputs_q0027():
    segment = DiameterSegment(np.int64(2), np.int64(1))
    assert equivalent_buoyancy_diameter_m((segment,)) == 1.0


def test_equivalent_diameter_lies_between_extremes_q0027():
    segments = (DiameterSegment(1.0, 0.4), DiameterSegment(9.0, 1.2))
    result = equivalent_buoyancy_diameter_m(segments)
    assert 0.4 < result < 1.2


def test_empty_segments_rejected_q0027():
    with pytest.raises(ValueError, match="segment"):
        equivalent_buoyancy_diameter_m(())


@pytest.mark.parametrize(
    "field,value",
    [
        pytest.param(
            field,
            value,
            marks=pytest.mark.xfail(
                strict=True,
                reason="Zero displacement diameter is accepted by the other conversions",
            ),
        )
        if field == "buoyancy_diameter_m" and value == 0
        else (field, value)
        for field in ["length_m", "buoyancy_diameter_m"]
        for value in [0, -1, float("nan"), float("inf"), True, "2"]
    ],
)
def test_invalid_diameter_segment_q0027(field, value):
    args = {"length_m": 2.0, "buoyancy_diameter_m": 1.0, field: value}
    with pytest.raises(ValueError):
        DiameterSegment(**args)


def mass_input_q0027(**changes):
    args = dict(
        length_m=8.0,
        bore_diameter_m=0.4,
        buoyancy_diameter_m=0.9,
        dry_mass_kg=800.0,
        water_density_kg_m3=1000.0,
        contents_density_kg_m3=800.0,
    )
    return HoseMassInput(**args | changes)


def test_hose_mass_uses_supplied_dry_mass_and_distinct_fluid_densities_q0027():
    result = hose_mass_properties(mass_input_q0027())
    assert result.dry_mass_per_length_kg_m == 100.0
    assert result.contents_mass_kg == pytest.approx(256 * pi)
    assert result.displaced_mass_kg == pytest.approx(1620 * pi)
    assert result.submerged_mass_kg == pytest.approx(800 - 1364 * pi)
    assert result.empty_submerged_mass_kg == pytest.approx(800 - 1620 * pi)


def test_empty_hose_and_negative_effective_mass_are_supported_q0027():
    result = hose_mass_properties(mass_input_q0027(contents_density_kg_m3=0.0))
    assert result.contents_mass_kg == 0.0
    assert result.submerged_mass_kg == result.empty_submerged_mass_kg
    assert result.submerged_mass_kg < 0


def test_hose_mass_scales_with_length_when_dry_mass_scales_q0027():
    a = hose_mass_properties(mass_input_q0027())
    b = hose_mass_properties(mass_input_q0027(length_m=16.0, dry_mass_kg=1600.0))
    assert b.submerged_mass_kg == pytest.approx(2 * a.submerged_mass_kg)
    assert b.dry_mass_per_length_kg_m == a.dry_mass_per_length_kg_m


@pytest.mark.parametrize(
    "field",
    [
        "length_m",
        "bore_diameter_m",
        "buoyancy_diameter_m",
        "dry_mass_kg",
        "water_density_kg_m3",
        "contents_density_kg_m3",
    ],
)
@pytest.mark.parametrize("value", [-1, float("nan"), float("inf"), True, "1"])
def test_invalid_mass_inputs_q0027(field, value):
    with pytest.raises(ValueError):
        mass_input_q0027(**{field: value})


@pytest.mark.parametrize(
    "changes",
    [
        dict(length_m=0),
        pytest.param(
            dict(bore_diameter_m=0),
            marks=pytest.mark.xfail(
                strict=True,
                reason="Zero bore is supported by the other mass conversions",
            ),
        ),
        dict(buoyancy_diameter_m=0.4),
        dict(buoyancy_diameter_m=0.3),
        dict(water_density_kg_m3=0),
    ],
)
def test_mass_geometry_and_zero_length_rejected_q0027(changes):
    with pytest.raises(ValueError):
        mass_input_q0027(**changes)


def test_inputs_are_frozen_and_fluid_density_is_required_q0027():
    inputs = mass_input_q0027()
    with pytest.raises(FrozenInstanceError):
        inputs.length_m = 1.0
    with pytest.raises(TypeError):
        HoseMassInput(
            length_m=8.0,
            bore_diameter_m=0.4,
            buoyancy_diameter_m=0.9,
            dry_mass_kg=800.0,
            water_density_kg_m3=1000.0,
        )
    with pytest.raises(FrozenInstanceError):
        DiameterSegment(2.0, 1.0).length_m = 3.0


def test_existing_area_and_inertia_solid_limit_q0027():
    assert cross_sectional_area(2.0, 0.0) == pytest.approx(pi)
    assert moment_of_inertia(2.0, 0.0) == pytest.approx(pi / 4)
    assert cross_sectional_area(2.0, 1.0) == pytest.approx(3 * pi / 4)


def test_existing_exact_international_foot_conversion_q0027():
    assert length_in_metres(25.0, "ft") == 7.62
    assert length_in_metres(7.62, "m") == 7.62
    with pytest.raises(ValueError):
        length_in_metres(-1.0, "ft")


def test_flange_ratio_and_transition_endpoints_q0027():
    ratio = flange_stiffness_ratio(2.0, 1.0, 0.5)
    assert ratio == pytest.approx(17.0)
    base = HoseStiffness(1200.0, 5000.0, 800.0)
    start = flange_transition_stiffness(base, ratio, 0.0)
    end = flange_transition_stiffness(base, ratio, 1.0)
    mid = flange_transition_stiffness(base, ratio, 0.5)
    assert start == base
    assert end == HoseStiffness(20400.0, 85000.0, 13600.0)
    assert mid == HoseStiffness(10800.0, 45000.0, 7200.0)
    assert flange_stiffness_ratio(1.0, 1.0, 0.5) == 1.0


def test_flange_transition_third_points_q0027():
    base = HoseStiffness(1500.0, 6000.0, 900.0)
    first = flange_transition_stiffness(base, 4.0, 1 / 3)
    second = flange_transition_stiffness(base, 4.0, 2 / 3)
    assert first == HoseStiffness(3000.0, 12000.0, 1800.0)
    assert second == HoseStiffness(4500.0, 18000.0, 2700.0)


@pytest.mark.parametrize(
    "args",
    [(1, 0.5, 0.5), (0.5, 1, 0.5), (2, 1, -1), (float("nan"), 1, 0.5), (True, 1, 0.5)],
)
def test_invalid_flange_geometry_q0027(args):
    with pytest.raises(ValueError):
        flange_stiffness_ratio(*args)


@pytest.mark.parametrize("fraction", [-0.1, 1.1, float("nan"), float("inf"), True])
def test_transition_does_not_extrapolate_q0027(fraction):
    with pytest.raises(ValueError):
        flange_transition_stiffness(HoseStiffness(1, 2, 3), 2.0, fraction)


@pytest.mark.parametrize("ratio", [0, -1, float("nan"), float("inf"), True])
def test_invalid_stiffness_ratio_q0027(ratio):
    with pytest.raises(ValueError):
        flange_transition_stiffness(HoseStiffness(1, 2, 3), ratio, 0.5)


@pytest.mark.parametrize(
    "field", ["bending_stiffness_n_m2", "axial_stiffness_n", "torsional_stiffness_n_m2"]
)
@pytest.mark.parametrize("value", [-1, float("nan"), float("inf"), True])
def test_invalid_stiffness_q0027(field, value):
    with pytest.raises(ValueError):
        replace(HoseStiffness(1, 2, 3), **{field: value})


"""Illustrative examples; expected values follow independent geometric identities."""


def methods_q0033():
    return importlib.import_module("digitalmodel.subsea.flexible_pipes.hose_properties")


def test_equivalent_diameter_preserves_volume_q0033():
    h = methods_q0033()
    segments = (h.HoseSegment(2.0, 0.8), h.HoseSegment(7.0, 0.3))
    diameter = h.equivalent_buoyancy_diameter_m(segments)
    assert diameter == pytest.approx(math.sqrt(1.91 / 9), rel=1e-12)
    volume = math.pi * ((0.8 / 2) ** 2 * 2 + (0.3 / 2) ** 2 * 7)
    assert math.pi * (diameter / 2) ** 2 * 9 == pytest.approx(volume, rel=1e-13)


def test_equivalent_diameter_subdivision_and_bounds_q0033():
    h = methods_q0033()
    original = (h.HoseSegment(7.0, 0.8), h.HoseSegment(2.0, 0.3))
    divided = (h.HoseSegment(3.0, 0.8), h.HoseSegment(4.0, 0.8), original[1])
    diameter = h.equivalent_buoyancy_diameter_m(original)
    assert 0.3 < diameter < 0.8
    assert h.equivalent_buoyancy_diameter_m(divided) == pytest.approx(diameter)
    assert h.equivalent_buoyancy_diameter_m(
        (h.HoseSegment(7.0, 0.8),)
    ) == pytest.approx(0.8, rel=1e-15)


def test_reference_property_homothetic_scaling_and_basis_q0033():
    h = methods_q0033()
    reference = h.AnnularSection(0.8, 0.3)
    target = h.AnnularSection(1.6, 0.6)
    force = h.ForceReference(70000.0, reference)
    rotation = h.RigidityReference(30000.0, reference)
    assert h.scale_force_property_n(force, target) == pytest.approx(280000.0)
    by_area = h.scale_rotational_rigidity_n_m2(rotation, target, basis="area")
    by_moment = h.scale_rotational_rigidity_n_m2(
        rotation, target, basis="second_moment"
    )
    assert by_area == pytest.approx(120000.0)
    assert by_moment == pytest.approx(480000.0)
    assert by_area != by_moment
    assert h.scale_force_property_n(force, reference) == force.value_n


def test_existing_annulus_properties_against_hand_integrals_q0033():
    from digitalmodel.subsea.connectors.section_properties import PipeSection

    section = PipeSection(0.8, 0.25)
    assert section.area == pytest.approx(math.pi * (0.4**2 - 0.15**2))
    assert section.moment_of_inertia == pytest.approx(math.pi * (0.4**4 - 0.15**4) / 4)


def test_existing_content_mass_and_length_conversion_q0033():
    section = FlexiblePipeSection([Layer(LayerType.OUTER_SHEATH, 0.3, 0.25, 800.0)])
    assert section.content_mass_per_length(1100.0) == pytest.approx(
        1100 * math.pi * 0.15**2
    )
    assert section.displaced_mass_per_length(1100.0) == pytest.approx(
        1100 * math.pi * 0.4**2
    )
    assert length_in_metres(7.0, "ft") == pytest.approx(7 * 3048 / 10000)
    with pytest.raises(ValueError):
        length_in_metres(7.0, "unknown")


def test_existing_anchor_coordinates_cardinal_direction_q0033():
    from digitalmodel.subsea.mooring_analysis.dynmoor import (
        DynmoorLine,
        anchor_position,
    )

    line = DynmoorLine(1, 2.0, 7.0, 180.0, 0.0)
    assert anchor_position(line, 80.0) == pytest.approx((-78.0, 7.0))


def test_buoyancy_reserve_round_trip_q0033():
    h = methods_q0033()
    inputs = h.BuoyancyRequirement(90.0, 70.0, 1100.0, 0.25)
    mass = h.required_displaced_mass_kg_m(inputs)
    diameter = h.required_buoyancy_diameter_m(inputs)
    assert diameter == pytest.approx(math.sqrt(800 / (1100 * math.pi)), rel=1e-12)
    assert mass == 200.0
    assert 1100 * math.pi * diameter**2 / 4 == pytest.approx(200.0, rel=1e-13)
    unreserved = h.BuoyancyRequirement(90.0, 70.0, 1100.0, 0.0)
    assert h.required_buoyancy_diameter_m(unreserved) < diameter


@pytest.mark.parametrize(
    "values", [(90.0, 70.0, 1100.0, 0.25), (1e308, 0.0, 1100.0, 0.0)]
)
def test_buoyancy_diameter_matches_existing_circular_geometry_q0033(values):
    from digitalmodel.drilling_riser.global_model.build import hydrodynamic_od_m

    h = methods_q0033()
    inputs = h.BuoyancyRequirement(*values)
    volume = h.required_displaced_mass_kg_m(inputs) / inputs.fluid_density_kg_m3
    expected = math.sqrt(volume * (4 / math.pi))
    assert hydrodynamic_od_m(volume) == pytest.approx(expected, rel=1e-12)
    assert h.required_buoyancy_diameter_m(inputs) == pytest.approx(
        hydrodynamic_od_m(volume)
    )


def test_buoyancy_diameter_rejects_underflowed_volume_q0033():
    h = methods_q0033()
    inputs = h.BuoyancyRequirement(1e-200, 0.0, 1e200, 0.0)
    with pytest.raises(ValueError):
        h.required_buoyancy_diameter_m(inputs)


def test_buoyancy_diameter_rejects_unrepresentable_existing_result_q0033():
    h = methods_q0033()
    inputs = h.BuoyancyRequirement(1e308, 0.0, 1.0, 0.0)
    with pytest.raises(ValueError):
        h.required_buoyancy_diameter_m(inputs)


def test_zero_dry_or_content_mass_is_supported_q0033():
    h = methods_q0033()
    assert (
        h.required_displaced_mass_kg_m(h.BuoyancyRequirement(0.0, 70.0, 1100.0, 0.0))
        == 70.0
    )
    assert (
        h.required_displaced_mass_kg_m(h.BuoyancyRequirement(90.0, 0.0, 1100.0, 0.0))
        == 90.0
    )


def test_component_inverse_buoyancy_round_trip_q0033():
    h = methods_q0033()
    outer, bore, length, density = (0.8, 0.3, 2.0, 1100.0)
    displaced = density * math.pi * ((outer / 2) ** 2 - (bore / 2) ** 2) * length
    dry_mass = 1700.0
    component = h.ImmersedComponent(
        outer, length, dry_mass, dry_mass - displaced, density
    )
    assert h.equivalent_annular_bore_m(component) == pytest.approx(bore, rel=1e-13)
    doubled = h.ImmersedComponent(
        outer, 2 * length, 2 * dry_mass, 2 * (dry_mass - displaced), density
    )
    assert h.equivalent_annular_bore_m(doubled) == pytest.approx(bore, rel=1e-13)


@pytest.mark.parametrize(
    "value", [-1.0, 0.0, math.nan, math.inf, -math.inf, True, "bad"]
)
def test_segment_rejects_invalid_geometry_q0033(value):
    h = methods_q0033()
    with pytest.raises(ValueError):
        h.HoseSegment(value, 0.8)
    with pytest.raises(ValueError):
        h.HoseSegment(7.0, value)


@pytest.mark.parametrize(
    "outer,inner",
    [
        (0.3, 0.8),
        (0.8, 0.8),
        pytest.param(
            0.8,
            0.0,
            marks=pytest.mark.xfail(
                strict=True,
                reason="Solid sections are supported by the other conversions",
            ),
        ),
        (math.inf, 0.3),
        (0.8, math.nan),
        (True, 0.3),
    ],
)
def test_annulus_rejects_invalid_geometry_q0033(outer, inner):
    with pytest.raises(ValueError):
        methods_q0033().AnnularSection(outer, inner)


@pytest.mark.parametrize("value", [-1.0, 0.0, math.nan, math.inf, True, "bad"])
def test_property_reference_rejects_invalid_value_q0033(value):
    h = methods_q0033()
    section = h.AnnularSection(0.8, 0.3)
    for record in (h.ForceReference, h.RigidityReference):
        with pytest.raises(ValueError):
            record(value, section)


@pytest.mark.parametrize(
    "index,value",
    [
        (0, -1.0),
        (1, -1.0),
        (2, 0.0),
        (2, math.inf),
        (3, -0.1),
        (3, math.nan),
        (3, True),
    ],
)
def test_buoyancy_rejects_invalid_input_q0033(index, value):
    values = [90.0, 70.0, 1100.0, 0.25]
    values[index] = value
    with pytest.raises(ValueError):
        methods_q0033().BuoyancyRequirement(*values)


def test_invalid_aggregate_and_basis_q0033():
    h = methods_q0033()
    with pytest.raises(ValueError):
        h.equivalent_buoyancy_diameter_m(())
    with pytest.raises(ValueError):
        h.BuoyancyRequirement(0.0, 0.0, 1100.0, 0.0)
    section = h.AnnularSection(0.8, 0.3)
    ref = h.RigidityReference(30000.0, section)
    with pytest.raises(ValueError):
        h.scale_rotational_rigidity_n_m2(ref, section, basis="other")
    with pytest.raises(TypeError):
        h.scale_rotational_rigidity_n_m2(ref, section)


@pytest.mark.parametrize(
    "values",
    [
        (0.8, 0.0, 1700.0, 900.0, 1100.0),
        (0.8, 2.0, 1700.0, 1700.0, 1100.0),
        (0.8, 2.0, 1700.0, -900.0, 1100.0),
        (0.8, 2.0, 1700.0, 1900.0, 1100.0),
        (0.8, 2.0, math.nan, 900.0, 1100.0),
        (0.8, 2.0, 1700.0, 900.0, 0.0),
    ],
)
def test_component_rejects_invalid_or_impossible_displacement_q0033(values):
    h = methods_q0033()
    with pytest.raises(ValueError):
        h.equivalent_annular_bore_m(h.ImmersedComponent(*values))


def test_input_records_are_frozen_q0033():
    segment = methods_q0033().HoseSegment(7.0, 0.8)
    with pytest.raises(FrozenInstanceError):
        segment.length_m = 2.0


def test_unrepresentable_calculations_raise_q0033():
    h = methods_q0033()
    with pytest.raises(ValueError):
        h.required_displaced_mass_kg_m(
            h.BuoyancyRequirement(1e308, 1e308, 1100.0, 0.25)
        )
    with pytest.raises(ValueError):
        h.AnnularSection(1e100, 1e99)


def test_component_unrepresentable_intermediate_raises_value_error_q0033():
    h = methods_q0033()
    inputs = h.ImmersedComponent(0.8, 1e-200, 1700.0, 900.0, 1e-200)
    with pytest.raises(ValueError):
        h.equivalent_annular_bore_m(inputs)


def test_component_rejects_bore_rounded_to_outer_diameter_q0033():
    h = methods_q0033()
    inputs = h.ImmersedComponent(0.8, 2.0, 1700.0, 900.0, 1e200)
    with pytest.raises(ValueError, match="displacement cannot be resolved"):
        h.equivalent_annular_bore_m(inputs)


def test_scaling_rejects_malformed_records_q0033():
    h = methods_q0033()
    section = h.AnnularSection(0.8, 0.3)
    for record in (h.ForceReference, h.RigidityReference):
        with pytest.raises(ValueError):
            record(70000.0, None)
    with pytest.raises(ValueError):
        h.scale_force_property_n(h.ForceReference(70000.0, section), None)
    with pytest.raises(ValueError):
        h.scale_rotational_rigidity_n_m2(
            h.RigidityReference(30000.0, section), None, basis="area"
        )


def test_equivalent_diameter_snapshots_iterable_q0033():
    h = methods_q0033()
    pieces = (h.HoseSegment(7.0, 0.8), h.HoseSegment(2.0, 0.3))
    assert h.equivalent_buoyancy_diameter_m(iter(pieces)) == pytest.approx(
        h.equivalent_buoyancy_diameter_m(pieces)
    )


@pytest.mark.xfail(
    strict=True,
    reason="The scaled equivalent-diameter helper represents this finite result",
)
def test_equivalent_diameter_large_finite_result_q0033():
    h = methods_q0033()
    with pytest.raises(ValueError):
        h.equivalent_buoyancy_diameter_m((h.HoseSegment(7.0, 1e200),))


def test_remaining_unrepresentable_results_raise_q0033():
    h = methods_q0033()
    section = h.AnnularSection(0.8, 0.3)
    larger = h.AnnularSection(1.6, 0.6)
    with pytest.raises(ValueError):
        h.scale_force_property_n(h.ForceReference(1e308, section), larger)
    with pytest.raises(ValueError):
        h.scale_rotational_rigidity_n_m2(
            h.RigidityReference(1e308, section), larger, basis="second_moment"
        )
    with pytest.raises(ValueError):
        h.required_buoyancy_diameter_m(h.BuoyancyRequirement(1e308, 0.0, 0.25, 0.0))


def test_reviewed_keyword_aliases_share_explicit_inputs():
    outer = DiameterSegment(length_m=2.0, outer_diameter_m=0.4)
    buoyancy = DiameterSegment(length_m=2.0, buoyancy_diameter_m=0.4)
    assert outer == buoyancy
    assert outer.outer_diameter_m == outer.buoyancy_diameter_m
    radius = BendRadiusInput(diameter_m=0.2, radius_to_diameter_dimensionless=7.0)
    assert radius == BendRadiusInput(diameter_m=0.2, radius_to_diameter_ratio=7.0)
    assert minimum_bend_radius(radius) == minimum_bend_radius_m(radius)
    with pytest.raises(TypeError):
        DiameterSegment(2.0)
    with pytest.raises(TypeError):
        DiameterSegment(2.0, 0.4, buoyancy_diameter_m=0.5)
    with pytest.raises(TypeError):
        BendRadiusInput(0.2, 7.0, radius_to_diameter_dimensionless=8.0)


def test_consolidated_helpers_retain_public_mass_and_diameter_names():
    assert volume_equivalent_diameter is equivalent_buoyancy_diameter_m
    assert hose_mass_properties is hose_mass
    segments = (DiameterSegment(2.0, 0.4), DiameterSegment(6.0, 0.8))
    assert equivalent_buoyancy_diameter(
        segments
    ).diameter_m == volume_equivalent_diameter(segments)
    result = hose_mass(HoseMassInput(4.0, 800.0, 0.3, 0.5, 900.0, 1000.0))
    assert result.submerged_mass_kg == result.filled_submerged_mass_kg
    assert result.displaced_water_mass_kg == result.displaced_mass_kg
    assert result.empty_submerged_mass_kg_equivalent == result.empty_submerged_mass_kg
    assert result.filled_submerged_mass_kg_equivalent == result.filled_submerged_mass_kg
