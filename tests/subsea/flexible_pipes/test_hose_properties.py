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
from dataclasses import (
    FrozenInstanceError as reviewed_0003_FrozenInstanceError,
    replace as reviewed_0003_replace,
)
from math import pi as reviewed_0003_pi, sqrt as reviewed_0003_sqrt
import pytest as reviewed_0003_pytest
from digitalmodel.drilling_riser.section import (
    cross_sectional_area as reviewed_0003_cross_sectional_area,
    moment_of_inertia as reviewed_0003_moment_of_inertia,
)
from digitalmodel.hydrostatics.fluid_column import ft_to_m as reviewed_0003_ft_to_m
from digitalmodel.installation.pipelay.integrity import (
    displaced_weight_per_length as reviewed_0003_displaced_weight_per_length,
)
from digitalmodel.subsea.flexible_pipes.cross_section import (
    GRAVITY as reviewed_0003_GRAVITY,
    FlexiblePipeSection as reviewed_0003_FlexiblePipeSection,
    Layer as reviewed_0003_Layer,
    LayerType as reviewed_0003_LayerType,
)
from digitalmodel.subsea.flexible_pipes.hose_properties import (
    AnnularGeometry as reviewed_0003_AnnularGeometry,
    BendRadiusInput as reviewed_0003_BendRadiusInput,
    DiameterSegment as reviewed_0003_DiameterSegment,
    FloatBuoyancyInput as reviewed_0003_FloatBuoyancyInput,
    HoseReferenceProperties as reviewed_0003_HoseReferenceProperties,
    SubmergedHoseInput as reviewed_0003_SubmergedHoseInput,
    _annular_power as reviewed_0003__annular_power,
    compute_float_mass as reviewed_0003_compute_float_mass,
    compute_submerged_hose_mass as reviewed_0003_compute_submerged_hose_mass,
    equivalent_buoyancy_diameter_m as reviewed_0003_equivalent_buoyancy_diameter_m,
    feet_to_metres as reviewed_0003_feet_to_metres,
    millimetres_to_metres as reviewed_0003_millimetres_to_metres,
    minimum_bend_radius_m as reviewed_0003_minimum_bend_radius_m,
    scale_hose_properties as reviewed_0003_scale_hose_properties,
    total_hose_length_m as reviewed_0003_total_hose_length_m,
)


def reviewed_0003_reference_properties():
    """Illustrative example, independent of any supplier or measured hose."""
    return reviewed_0003_HoseReferenceProperties(
        geometry=reviewed_0003_AnnularGeometry(0.8, 0.4),
        bending_empty_n_m2=16000.0,
        bending_pressurized_n_m2=32000.0,
        torsional_n_m2=48000.0,
        axial_empty_n=800000.0,
        axial_pressurized_n=1200000.0,
        breaking_strength_n=200000.0,
    )


def test_reviewed_0003_equivalent_diameter_preserves_cylinder_volume():
    segments = (
        reviewed_0003_DiameterSegment(2.0, 0.2),
        reviewed_0003_DiameterSegment(6.0, 0.4),
    )
    diameter = reviewed_0003_equivalent_buoyancy_diameter_m(segments)
    volume_m3 = reviewed_0003_pi * 0.1**2 * 2.0 + reviewed_0003_pi * 0.2**2 * 6.0
    assert reviewed_0003_total_hose_length_m(segments) == 8.0
    assert reviewed_0003_pi * (
        diameter / 2.0
    ) ** 2 * 8.0 == reviewed_0003_pytest.approx(volume_m3)
    assert diameter == reviewed_0003_pytest.approx(
        reviewed_0003_sqrt(13) / 10, rel=1e-12
    )


def test_reviewed_0003_equivalent_diameter_is_independent_of_subdivision_and_order():
    one = (reviewed_0003_DiameterSegment(8.0, 0.4),)
    split = (
        reviewed_0003_DiameterSegment(3.0, 0.4),
        reviewed_0003_DiameterSegment(5.0, 0.4),
    )
    assert reviewed_0003_equivalent_buoyancy_diameter_m(
        one
    ) == reviewed_0003_pytest.approx(0.4)
    assert reviewed_0003_equivalent_buoyancy_diameter_m(
        split
    ) == reviewed_0003_pytest.approx(0.4)
    assert reviewed_0003_equivalent_buoyancy_diameter_m(
        split[::-1]
    ) == reviewed_0003_pytest.approx(0.4)
    assert (
        reviewed_0003_equivalent_buoyancy_diameter_m(
            (reviewed_0003_DiameterSegment(2.0, 0.0),)
        )
        == 0
    )


@reviewed_0003_pytest.mark.parametrize(
    "function",
    [reviewed_0003_total_hose_length_m, reviewed_0003_equivalent_buoyancy_diameter_m],
)
def test_reviewed_0003_empty_profile_is_rejected(function):
    with reviewed_0003_pytest.raises(ValueError):
        function(())


def test_reviewed_0003_uniform_geometric_scale_gives_fourth_and_second_power_laws():
    reference = reviewed_0003_reference_properties()
    result = reviewed_0003_scale_hose_properties(
        reference, reviewed_0003_AnnularGeometry(0.4, 0.2)
    )
    assert result.bending_empty_n_m2 == reviewed_0003_pytest.approx(1000.0)
    assert result.bending_pressurized_n_m2 == reviewed_0003_pytest.approx(2000.0)
    assert result.torsional_n_m2 == reviewed_0003_pytest.approx(3000.0)
    assert result.axial_empty_n == reviewed_0003_pytest.approx(200000.0)
    assert result.axial_pressurized_n == reviewed_0003_pytest.approx(300000.0)
    assert result.breaking_strength_n == reviewed_0003_pytest.approx(50000.0)


def test_reviewed_0003_identity_and_different_bore_scaling():
    reference = reviewed_0003_reference_properties()
    assert (
        reviewed_0003_scale_hose_properties(reference, reference.geometry) == reference
    )
    solid = reviewed_0003_scale_hose_properties(
        reference, reviewed_0003_AnnularGeometry(0.8, 0.0)
    )
    assert solid.axial_empty_n == reviewed_0003_pytest.approx(
        reference.axial_empty_n * 4 / 3
    )
    assert solid.bending_empty_n_m2 == reviewed_0003_pytest.approx(
        reference.bending_empty_n_m2 * 16 / 15
    )


def test_reviewed_0003_scaling_ratios_match_existing_section_properties():
    reference = reviewed_0003_reference_properties()
    result = reviewed_0003_scale_hose_properties(
        reference, reviewed_0003_AnnularGeometry(0.5, 0.3)
    )
    assert (
        result.axial_empty_n / reference.axial_empty_n
        == reviewed_0003_pytest.approx(
            reviewed_0003_cross_sectional_area(0.5, 0.3)
            / reviewed_0003_cross_sectional_area(0.8, 0.4),
            rel=1e-12,
        )
    )
    assert (
        result.bending_empty_n_m2 / reference.bending_empty_n_m2
        == reviewed_0003_pytest.approx(
            reviewed_0003_moment_of_inertia(0.5, 0.3)
            / reviewed_0003_moment_of_inertia(0.8, 0.4),
            rel=1e-12,
        )
    )


@reviewed_0003_pytest.mark.parametrize("power", [0, 3, 6])
def test_reviewed_0003_unsupported_annular_powers_are_rejected(power):
    with reviewed_0003_pytest.raises(ValueError):
        reviewed_0003__annular_power(reviewed_0003_AnnularGeometry(0.4, 0.2), power)


def test_reviewed_0003_submerged_hose_mass_by_volume_balance():
    inputs = reviewed_0003_SubmergedHoseInput(
        length_m=8.0,
        dry_mass_kg=120.0,
        geometry=reviewed_0003_AnnularGeometry(0.4, 0.2),
        internal_density_kg_m3=800.0,
        external_density_kg_m3=1000.0,
    )
    result = reviewed_0003_compute_submerged_hose_mass(inputs)
    fluid = reviewed_0003_pi * 0.1**2 * 8 * 800
    displacement = reviewed_0003_pi * 0.2**2 * 8 * 1000
    assert result.dry_mass_per_length_kg_m == 15.0
    assert result.internal_fluid_mass_kg == reviewed_0003_pytest.approx(fluid)
    assert result.displaced_fluid_mass_kg == reviewed_0003_pytest.approx(displacement)
    assert result.submerged_mass_kg == reviewed_0003_pytest.approx(
        120 + fluid - displacement
    )
    assert result.submerged_mass_kg == reviewed_0003_pytest.approx(
        120 - 256 * reviewed_0003_pi
    )
    assert result.submerged_mass_kg < 0


def test_reviewed_0003_submerged_hose_mass_matches_existing_flexible_pipe_section():
    section = reviewed_0003_FlexiblePipeSection(
        [
            reviewed_0003_Layer(
                layer_type=reviewed_0003_LayerType.PRESSURE_SHEATH,
                inner_diameter=0.2,
                thickness=0.1,
                density=15 / (reviewed_0003_pi * (0.2**2 - 0.1**2)),
            )
        ]
    )
    result = reviewed_0003_compute_submerged_hose_mass(
        reviewed_0003_SubmergedHoseInput(
            8, 120, reviewed_0003_AnnularGeometry(0.4, 0.2), 800, 1000
        )
    )
    assert section.dry_mass_per_length() == reviewed_0003_pytest.approx(15)
    assert (
        result.submerged_mass_kg / 8 * reviewed_0003_GRAVITY
        == reviewed_0003_pytest.approx(section.submerged_weight_per_length(800, 1000))
    )


def test_reviewed_0003_displaced_hose_mass_matches_existing_pipelay_displacement():
    result = reviewed_0003_compute_submerged_hose_mass(
        reviewed_0003_SubmergedHoseInput(
            8, 120, reviewed_0003_AnnularGeometry(0.4, 0.2), 800, 1000
        )
    )
    assert result.displaced_fluid_mass_kg / 8 * 9.80665 == reviewed_0003_pytest.approx(
        reviewed_0003_displaced_weight_per_length(0.4, 1000)
    )


def test_reviewed_0003_zero_density_and_neutral_buoyancy_limits():
    base = reviewed_0003_SubmergedHoseInput(
        5.0, 0.0, reviewed_0003_AnnularGeometry(0.4, 0.0), 0.0, 0.0
    )
    assert reviewed_0003_compute_submerged_hose_mass(base).submerged_mass_kg == 0
    assert (
        reviewed_0003_compute_submerged_hose_mass(
            reviewed_0003_replace(base, dry_mass_kg=80)
        ).submerged_mass_kg
        == 80
    )
    displaced = 1000 * reviewed_0003_pi * 0.2**2 * 5
    neutral = reviewed_0003_replace(
        base, dry_mass_kg=displaced, external_density_kg_m3=1000
    )
    assert reviewed_0003_compute_submerged_hose_mass(
        neutral
    ).submerged_mass_kg == reviewed_0003_pytest.approx(0)


def test_reviewed_0003_float_mass_and_signed_net_buoyancy():
    result = reviewed_0003_compute_float_mass(
        reviewed_0003_FloatBuoyancyInput(0.8, 500.0, 1000.0)
    )
    assert result.displaced_fluid_mass_kg == 800
    assert result.dry_mass_kg == 300
    heavy = reviewed_0003_compute_float_mass(
        reviewed_0003_FloatBuoyancyInput(0.8, -100.0, 1000.0)
    )
    assert heavy.dry_mass_kg == 900


def test_reviewed_0003_bend_radius_requires_an_explicit_dimensionless_factor():
    assert reviewed_0003_minimum_bend_radius_m(
        reviewed_0003_BendRadiusInput(0.2, 7.0)
    ) == reviewed_0003_pytest.approx(1.4)


def test_reviewed_0003_exact_boundary_unit_definitions():
    assert reviewed_0003_feet_to_metres(1250.0) == 381.0
    assert reviewed_0003_millimetres_to_metres(1250.0) == 1.25


@reviewed_0003_pytest.mark.parametrize("length_ft", [0.0, 1.0, 1250.0])
def test_reviewed_0003_feet_conversion_matches_existing_converter(length_ft):
    assert reviewed_0003_feet_to_metres(length_ft) == reviewed_0003_ft_to_m(length_ft)


@reviewed_0003_pytest.mark.parametrize(
    "bad", [float("nan"), float("inf"), -float("inf"), True, "2"]
)
def test_reviewed_0003_nonphysical_numeric_types_are_rejected(bad):
    constructors = [
        lambda: reviewed_0003_DiameterSegment(bad, 0.2),
        lambda: reviewed_0003_DiameterSegment(2.0, bad),
        lambda: reviewed_0003_AnnularGeometry(bad, 0.1),
        lambda: reviewed_0003_AnnularGeometry(0.4, bad),
        lambda: reviewed_0003_BendRadiusInput(0.2, bad),
        lambda: reviewed_0003_FloatBuoyancyInput(0.8, bad, 1000),
        lambda: reviewed_0003_replace(
            reviewed_0003_reference_properties(), axial_empty_n=bad
        ),
        lambda: reviewed_0003_SubmergedHoseInput(
            8, bad, reviewed_0003_AnnularGeometry(0.4, 0.2), 800, 1000
        ),
        lambda: reviewed_0003_feet_to_metres(bad),
        lambda: reviewed_0003_millimetres_to_metres(bad),
    ]
    for construct in constructors:
        with reviewed_0003_pytest.raises(ValueError):
            construct()


@reviewed_0003_pytest.mark.parametrize(
    "construct",
    [
        lambda: reviewed_0003_DiameterSegment(0, 0.2),
        lambda: reviewed_0003_DiameterSegment(-2, 0.2),
        lambda: reviewed_0003_DiameterSegment(2, -0.2),
        lambda: reviewed_0003_AnnularGeometry(0, 0),
        lambda: reviewed_0003_AnnularGeometry(0.4, 0.4),
        lambda: reviewed_0003_AnnularGeometry(0.4, 0.5),
        lambda: reviewed_0003_AnnularGeometry(0.4, -0.1),
        lambda: reviewed_0003_BendRadiusInput(0.2, 0),
        lambda: reviewed_0003_BendRadiusInput(0, 7),
        lambda: reviewed_0003_FloatBuoyancyInput(0, 0, 1000),
        lambda: reviewed_0003_FloatBuoyancyInput(0.8, 900, 1000),
        lambda: reviewed_0003_FloatBuoyancyInput(0.8, 0, 0),
        lambda: reviewed_0003_replace(
            reviewed_0003_reference_properties(), breaking_strength_n=-1
        ),
        lambda: reviewed_0003_SubmergedHoseInput(
            0, 80, reviewed_0003_AnnularGeometry(0.4, 0.2), 800, 1000
        ),
        lambda: reviewed_0003_SubmergedHoseInput(
            8, -1, reviewed_0003_AnnularGeometry(0.4, 0.2), 800, 1000
        ),
        lambda: reviewed_0003_SubmergedHoseInput(
            8, 80, reviewed_0003_AnnularGeometry(0.4, 0.2), -1, 1000
        ),
        lambda: reviewed_0003_SubmergedHoseInput(
            8, 80, reviewed_0003_AnnularGeometry(0.4, 0.2), 800, -1
        ),
        lambda: reviewed_0003_feet_to_metres(-1),
        lambda: reviewed_0003_millimetres_to_metres(-1),
    ],
)
def test_reviewed_0003_invalid_physical_domains_are_rejected(construct):
    with reviewed_0003_pytest.raises(ValueError):
        construct()


def test_reviewed_0003_inputs_are_frozen_and_coefficients_have_no_defaults():
    segment = reviewed_0003_DiameterSegment(2.0, 0.2)
    with reviewed_0003_pytest.raises(reviewed_0003_FrozenInstanceError):
        segment.length_m = 3.0
    with reviewed_0003_pytest.raises(TypeError):
        reviewed_0003_BendRadiusInput(0.2)
    with reviewed_0003_pytest.raises(TypeError):
        reviewed_0003_FloatBuoyancyInput(0.8, 500)


"""Illustrative example inputs; independent geometry and mass-balance checks."""
from dataclasses import (
    FrozenInstanceError as reviewed_0015_FrozenInstanceError,
    replace as reviewed_0015_replace,
)
import math as reviewed_0015_math
import pytest as reviewed_0015_pytest
from digitalmodel.drilling_riser.global_model.build import (
    MIN_OD_M as reviewed_0015_MIN_OD_M,
    hydrodynamic_od_m as reviewed_0015_hydrodynamic_od_m,
)
from digitalmodel.drilling_riser.section import (
    cross_sectional_area as reviewed_0015_cross_sectional_area,
    moment_of_inertia as reviewed_0015_moment_of_inertia,
)
from digitalmodel.subsea.capping_stack.deployment import (
    G as reviewed_0015_G,
    submerged_weight as reviewed_0015_submerged_weight,
)
from digitalmodel.subsea.flexible_pipes.hose_properties import (
    AnnularStiffnessInput as reviewed_0015_AnnularStiffnessInput,
    DiameterSegment as reviewed_0015_DiameterSegment,
    HoseMassInput as reviewed_0015_HoseMassInput,
    annular_stiffness_ratio as reviewed_0015_annular_stiffness_ratio,
    hose_mass_properties as reviewed_0015_hose_mass_properties,
    volume_equivalent_diameter as reviewed_0015_volume_equivalent_diameter,
)


def reviewed_0015_illustrative_hose():
    """Illustrative example: supplied aggregate dry mass, independent densities."""
    return reviewed_0015_HoseMassInput(
        length_m=4.0,
        dry_mass_kg=800.0,
        bore_diameter_m=0.3,
        buoyancy_diameter_m=0.5,
        contents_density_kg_m3=900.0,
        water_density_kg_m3=1000.0,
    )


def test_reviewed_0015_hose_contents_and_displacement_from_cylinder_volumes():
    result = reviewed_0015_hose_mass_properties(reviewed_0015_illustrative_hose())
    assert result.dry_mass_per_length_kg_m == reviewed_0015_pytest.approx(200.0)
    assert result.contents_mass_kg == reviewed_0015_pytest.approx(
        81 * reviewed_0015_math.pi
    )
    assert result.displaced_water_mass_kg == reviewed_0015_pytest.approx(
        250 * reviewed_0015_math.pi
    )
    assert result.empty_submerged_mass_kg_equivalent == reviewed_0015_pytest.approx(
        800 - 250 * reviewed_0015_math.pi
    )
    assert result.filled_submerged_mass_kg_equivalent == reviewed_0015_pytest.approx(
        800 - 169 * reviewed_0015_math.pi
    )


def test_reviewed_0015_contents_density_and_dry_mass_are_independent():
    data = reviewed_0015_illustrative_hose()
    result = reviewed_0015_hose_mass_properties(data)
    changed = reviewed_0015_hose_mass_properties(
        reviewed_0015_replace(data, contents_density_kg_m3=1800.0)
    )
    assert changed.contents_mass_kg == reviewed_0015_pytest.approx(
        2 * result.contents_mass_kg
    )
    assert (
        changed.empty_submerged_mass_kg_equivalent
        == result.empty_submerged_mass_kg_equivalent
    )
    assert (
        changed.filled_submerged_mass_kg_equivalent
        - result.filled_submerged_mass_kg_equivalent
        == reviewed_0015_pytest.approx(result.contents_mass_kg)
    )


def test_reviewed_0015_buoyant_hose_preserves_negative_apparent_mass():
    result = reviewed_0015_hose_mass_properties(
        reviewed_0015_replace(reviewed_0015_illustrative_hose(), dry_mass_kg=100.0)
    )
    assert result.empty_submerged_mass_kg_equivalent == reviewed_0015_pytest.approx(
        100 - 250 * reviewed_0015_math.pi
    )
    assert result.empty_submerged_mass_kg_equivalent < 0


def test_reviewed_0015_empty_contents_and_zero_bore_limits():
    for update in ({"contents_density_kg_m3": 0.0}, {"bore_diameter_m": 0.0}):
        result = reviewed_0015_hose_mass_properties(
            reviewed_0015_replace(reviewed_0015_illustrative_hose(), **update)
        )
        assert result.contents_mass_kg == 0.0
        assert reviewed_0015_math.copysign(1.0, result.contents_mass_kg) == 1.0
        assert (
            result.filled_submerged_mass_kg_equivalent
            == result.empty_submerged_mass_kg_equivalent
        )


def test_reviewed_0015_doubling_length_and_total_dry_mass_preserves_linear_density():
    data = reviewed_0015_illustrative_hose()
    a = reviewed_0015_hose_mass_properties(data)
    b = reviewed_0015_hose_mass_properties(
        reviewed_0015_replace(data, length_m=8.0, dry_mass_kg=1600.0)
    )
    assert b.dry_mass_per_length_kg_m == a.dry_mass_per_length_kg_m
    assert b.filled_submerged_mass_kg_equivalent == reviewed_0015_pytest.approx(
        2 * a.filled_submerged_mass_kg_equivalent
    )


@reviewed_0015_pytest.mark.parametrize(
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
def test_reviewed_0015_rejects_invalid_hose_dimensions_and_densities(field, value):
    with reviewed_0015_pytest.raises(ValueError):
        reviewed_0015_replace(reviewed_0015_illustrative_hose(), **{field: value})


@reviewed_0015_pytest.mark.parametrize(
    "field", list(reviewed_0015_HoseMassInput.__dataclass_fields__)
)
@reviewed_0015_pytest.mark.parametrize(
    "value",
    [reviewed_0015_math.nan, reviewed_0015_math.inf, -reviewed_0015_math.inf, True],
)
def test_reviewed_0015_rejects_nonfinite_and_boolean_hose_inputs(field, value):
    with reviewed_0015_pytest.raises(ValueError):
        reviewed_0015_replace(reviewed_0015_illustrative_hose(), **{field: value})


def test_reviewed_0015_requires_explicit_densities():
    with reviewed_0015_pytest.raises(TypeError):
        reviewed_0015_HoseMassInput(
            length_m=4.0,
            dry_mass_kg=800.0,
            bore_diameter_m=0.3,
            buoyancy_diameter_m=0.5,
        )


def test_reviewed_0015_input_and_output_are_frozen():
    data = reviewed_0015_illustrative_hose()
    with reviewed_0015_pytest.raises(reviewed_0015_FrozenInstanceError):
        data.length_m = 8.0
    result = reviewed_0015_hose_mass_properties(data)
    with reviewed_0015_pytest.raises(reviewed_0015_FrozenInstanceError):
        result.contents_mass_kg = 0.0


def test_reviewed_0015_equivalent_diameter_conserves_total_displaced_volume():
    result = reviewed_0015_volume_equivalent_diameter(
        (
            reviewed_0015_DiameterSegment(2.0, 0.4),
            reviewed_0015_DiameterSegment(6.0, 0.8),
        )
    )
    assert result == reviewed_0015_pytest.approx(reviewed_0015_math.sqrt(13) / 5)
    assert reviewed_0015_math.pi * (result / 2) ** 2 * 8 == reviewed_0015_pytest.approx(
        reviewed_0015_math.pi * 0.2**2 * 2 + reviewed_0015_math.pi * 0.4**2 * 6
    )


def test_reviewed_0015_equivalent_diameter_matches_existing_per_metre_conversion():
    segments = (
        reviewed_0015_DiameterSegment(2.0, 0.4),
        reviewed_0015_DiameterSegment(6.0, 0.8),
    )
    volume_per_m = (
        sum(
            (
                reviewed_0015_cross_sectional_area(segment.buoyancy_diameter_m, 0.0)
                * segment.length_m
                for segment in segments
            )
        )
        / 8.0
    )
    assert reviewed_0015_volume_equivalent_diameter(
        segments
    ) == reviewed_0015_pytest.approx(reviewed_0015_hydrodynamic_od_m(volume_per_m))


def test_reviewed_0015_zero_displacement_differs_from_existing_minimum_diameter():
    assert reviewed_0015_hydrodynamic_od_m(0.0) == reviewed_0015_MIN_OD_M
    assert (
        reviewed_0015_volume_equivalent_diameter(
            (reviewed_0015_DiameterSegment(4.0, 0.0),)
        )
        == 0.0
    )


def test_reviewed_0015_equivalent_diameter_segmentation_and_equal_diameter_identities():
    one = reviewed_0015_volume_equivalent_diameter(
        (reviewed_0015_DiameterSegment(8.0, 0.4),)
    )
    split = reviewed_0015_volume_equivalent_diameter(
        (
            reviewed_0015_DiameterSegment(2.0, 0.4),
            reviewed_0015_DiameterSegment(6.0, 0.4),
        )
    )
    assert split == reviewed_0015_pytest.approx(one)
    assert one == reviewed_0015_pytest.approx(0.4)


def test_reviewed_0015_zero_displacement_length_contributes_to_average():
    result = reviewed_0015_volume_equivalent_diameter(
        (
            reviewed_0015_DiameterSegment(4.0, 0.0),
            reviewed_0015_DiameterSegment(4.0, 0.6),
        )
    )
    assert result == reviewed_0015_pytest.approx(0.6 / reviewed_0015_math.sqrt(2))
    assert (
        reviewed_0015_volume_equivalent_diameter(
            (reviewed_0015_DiameterSegment(4.0, 0.0),)
        )
        == 0.0
    )


def test_reviewed_0015_equivalent_diameter_avoids_unnecessary_overflow():
    assert reviewed_0015_volume_equivalent_diameter(
        (reviewed_0015_DiameterSegment(1e200, 1e200),) * 2
    ) == reviewed_0015_pytest.approx(1e200)


def test_reviewed_0015_rejects_empty_segments():
    with reviewed_0015_pytest.raises(ValueError):
        reviewed_0015_volume_equivalent_diameter(())


@reviewed_0015_pytest.mark.parametrize(
    "length,diameter",
    [
        (0, 0.4),
        (-2, 0.4),
        (2, -0.1),
        (reviewed_0015_math.inf, 0.4),
        (2, reviewed_0015_math.nan),
        (True, 0.4),
        (2, False),
    ],
)
def test_reviewed_0015_rejects_invalid_equivalent_diameter_segments(length, diameter):
    with reviewed_0015_pytest.raises(ValueError):
        reviewed_0015_DiameterSegment(length, diameter)


def test_reviewed_0015_annular_ratio_uses_existing_geometry_and_unchanged_bore():
    data = reviewed_0015_AnnularStiffnessInput(
        outer_diameter_m=0.4, inner_diameter_m=0.2, enlarged_outer_diameter_m=0.6
    )
    assert reviewed_0015_annular_stiffness_ratio(data) == reviewed_0015_pytest.approx(
        16 / 3
    )
    assert reviewed_0015_annular_stiffness_ratio(
        reviewed_0015_replace(data, enlarged_outer_diameter_m=0.4)
    ) == reviewed_0015_pytest.approx(1)
    solid = reviewed_0015_AnnularStiffnessInput(
        outer_diameter_m=0.4, inner_diameter_m=0.0, enlarged_outer_diameter_m=0.8
    )
    assert reviewed_0015_annular_stiffness_ratio(solid) == reviewed_0015_pytest.approx(
        16
    )


@reviewed_0015_pytest.mark.parametrize(
    "outer,inner,enlarged",
    [
        (0, 0, 1),
        (0.4, -0.1, 0.6),
        (0.4, 0.4, 0.6),
        (0.4, 0.2, 0.3),
        (0.4, 0.2, reviewed_0015_math.inf),
        (reviewed_0015_math.nan, 0.2, 0.6),
        (True, 0.2, 2),
        (0.4, False, 0.6),
    ],
)
def test_reviewed_0015_rejects_invalid_annular_ratio_inputs(outer, inner, enlarged):
    with reviewed_0015_pytest.raises(ValueError):
        reviewed_0015_AnnularStiffnessInput(
            outer_diameter_m=outer,
            inner_diameter_m=inner,
            enlarged_outer_diameter_m=enlarged,
        )


def test_reviewed_0015_rejects_unrepresentable_mass_and_inertia_outputs():
    with reviewed_0015_pytest.raises(ValueError):
        reviewed_0015_hose_mass_properties(
            reviewed_0015_replace(
                reviewed_0015_illustrative_hose(),
                length_m=1e300,
                buoyancy_diameter_m=1e100,
            )
        )
    with reviewed_0015_pytest.raises(ValueError):
        reviewed_0015_annular_stiffness_ratio(
            reviewed_0015_AnnularStiffnessInput(
                outer_diameter_m=1e100,
                inner_diameter_m=0.0,
                enlarged_outer_diameter_m=2e100,
            )
        )


def test_reviewed_0015_existing_geometry_reuse_patterns():
    assert reviewed_0015_cross_sectional_area(2.0, 0.0) == reviewed_0015_pytest.approx(
        reviewed_0015_math.pi
    )
    assert reviewed_0015_moment_of_inertia(2.0, 0.0) == reviewed_0015_pytest.approx(
        reviewed_0015_math.pi / 4
    )


def test_reviewed_0015_existing_float_balance_and_annular_projected_area_reuse_patterns():
    displaced_kg = -reviewed_0015_submerged_weight(0.0, 1.0, 1000.0) / reviewed_0015_G
    dry_kg = -reviewed_0015_submerged_weight(750.0, 1.0, 1000.0) / reviewed_0015_G
    assert displaced_kg == reviewed_0015_pytest.approx(1000.0)
    assert dry_kg == reviewed_0015_pytest.approx(250.0)
    assert -reviewed_0015_submerged_weight(
        dry_kg, 1.0, 1000.0
    ) / reviewed_0015_G == reviewed_0015_pytest.approx(750.0)
    assert reviewed_0015_cross_sectional_area(2.0, 1.0) == reviewed_0015_pytest.approx(
        3 * reviewed_0015_math.pi / 4
    )


def test_reviewed_0015_equivalent_diameter_retains_small_weighted_contributions():
    segments = (
        reviewed_0015_DiameterSegment(1e300, 1e-100),
        reviewed_0015_DiameterSegment(1e-300, 1e200),
    )
    assert reviewed_0015_volume_equivalent_diameter(
        segments
    ) == reviewed_0015_pytest.approx(
        reviewed_0015_math.sqrt(2) * 1e-100, rel=1e-12, abs=0.0
    )


"""Illustrative example inputs; analytical identities independent of source data."""
from dataclasses import (
    FrozenInstanceError as reviewed_0027_FrozenInstanceError,
    replace as reviewed_0027_replace,
)
from math import pi as reviewed_0027_pi, sqrt as reviewed_0027_sqrt
import numpy as reviewed_0027_np
import pytest as reviewed_0027_pytest
from digitalmodel.common.units import length_in_metres as reviewed_0027_length_in_metres
from digitalmodel.drilling_riser.section import (
    cross_sectional_area as reviewed_0027_cross_sectional_area,
    moment_of_inertia as reviewed_0027_moment_of_inertia,
)
from digitalmodel.subsea.flexible_pipes.hose_properties import (
    DiameterSegment as reviewed_0027_DiameterSegment,
    HoseMassInput as reviewed_0027_HoseMassInput,
    HoseStiffness as reviewed_0027_HoseStiffness,
    equivalent_buoyancy_diameter_m as reviewed_0027_equivalent_buoyancy_diameter_m,
    flange_stiffness_ratio as reviewed_0027_flange_stiffness_ratio,
    flange_transition_stiffness as reviewed_0027_flange_transition_stiffness,
    hose_mass_properties as reviewed_0027_hose_mass_properties,
)


def test_reviewed_0027_equivalent_diameter_preserves_displaced_volume():
    segments = (
        reviewed_0027_DiameterSegment(2.0, 0.5),
        reviewed_0027_DiameterSegment(6.0, 1.5),
    )
    diameter = reviewed_0027_equivalent_buoyancy_diameter_m(segments)
    assert diameter == reviewed_0027_pytest.approx(reviewed_0027_sqrt(1.75), rel=1e-14)
    assert reviewed_0027_pi / 4 * diameter**2 * 8 == reviewed_0027_pytest.approx(
        3.5 * reviewed_0027_pi
    )


def test_reviewed_0027_equivalent_diameter_is_invariant_to_segmentation():
    whole = (reviewed_0027_DiameterSegment(8.0, 1.0),)
    split = (
        reviewed_0027_DiameterSegment(3.0, 1.0),
        reviewed_0027_DiameterSegment(5.0, 1.0),
    )
    assert reviewed_0027_equivalent_buoyancy_diameter_m(whole) == 1.0
    assert reviewed_0027_equivalent_buoyancy_diameter_m(split) == 1.0


def test_reviewed_0027_diameter_segment_accepts_numpy_integer_inputs():
    segment = reviewed_0027_DiameterSegment(
        reviewed_0027_np.int64(2), reviewed_0027_np.int64(1)
    )
    assert reviewed_0027_equivalent_buoyancy_diameter_m((segment,)) == 1.0


def test_reviewed_0027_equivalent_diameter_lies_between_extremes():
    segments = (
        reviewed_0027_DiameterSegment(1.0, 0.4),
        reviewed_0027_DiameterSegment(9.0, 1.2),
    )
    result = reviewed_0027_equivalent_buoyancy_diameter_m(segments)
    assert 0.4 < result < 1.2


def test_reviewed_0027_empty_segments_rejected():
    with reviewed_0027_pytest.raises(ValueError, match="segment"):
        reviewed_0027_equivalent_buoyancy_diameter_m(())


@reviewed_0027_pytest.mark.parametrize(
    "field,value",
    [
        pytest.param(
            f,
            v,
            marks=pytest.mark.xfail(
                strict=True,
                reason="positive-only diameter conflicts with zero displacement support",
            ),
        )
        if f == "buoyancy_diameter_m" and v == 0
        else (f, v)
        for f in ["length_m", "buoyancy_diameter_m"]
        for v in [0, -1, float("nan"), float("inf"), True, "2"]
    ],
)
def test_reviewed_0027_invalid_diameter_segment(field, value):
    args = {"length_m": 2.0, "buoyancy_diameter_m": 1.0, field: value}
    with reviewed_0027_pytest.raises(ValueError):
        reviewed_0027_DiameterSegment(**args)


def reviewed_0027_mass_input(**changes):
    args = dict(
        length_m=8.0,
        bore_diameter_m=0.4,
        buoyancy_diameter_m=0.9,
        dry_mass_kg=800.0,
        water_density_kg_m3=1000.0,
        contents_density_kg_m3=800.0,
    )
    return reviewed_0027_HoseMassInput(**args | changes)


def test_reviewed_0027_hose_mass_uses_supplied_dry_mass_and_distinct_fluid_densities():
    result = reviewed_0027_hose_mass_properties(reviewed_0027_mass_input())
    assert result.dry_mass_per_length_kg_m == 100.0
    assert result.contents_mass_kg == reviewed_0027_pytest.approx(
        256 * reviewed_0027_pi
    )
    assert result.displaced_mass_kg == reviewed_0027_pytest.approx(
        1620 * reviewed_0027_pi
    )
    assert result.submerged_mass_kg == reviewed_0027_pytest.approx(
        800 - 1364 * reviewed_0027_pi
    )
    assert result.empty_submerged_mass_kg == reviewed_0027_pytest.approx(
        800 - 1620 * reviewed_0027_pi
    )


def test_reviewed_0027_empty_hose_and_negative_effective_mass_are_supported():
    result = reviewed_0027_hose_mass_properties(
        reviewed_0027_mass_input(contents_density_kg_m3=0.0)
    )
    assert result.contents_mass_kg == 0.0
    assert result.submerged_mass_kg == result.empty_submerged_mass_kg
    assert result.submerged_mass_kg < 0


def test_reviewed_0027_hose_mass_scales_with_length_when_dry_mass_scales():
    a = reviewed_0027_hose_mass_properties(reviewed_0027_mass_input())
    b = reviewed_0027_hose_mass_properties(
        reviewed_0027_mass_input(length_m=16.0, dry_mass_kg=1600.0)
    )
    assert b.submerged_mass_kg == reviewed_0027_pytest.approx(2 * a.submerged_mass_kg)
    assert b.dry_mass_per_length_kg_m == a.dry_mass_per_length_kg_m


@reviewed_0027_pytest.mark.parametrize(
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
@reviewed_0027_pytest.mark.parametrize(
    "value", [-1, float("nan"), float("inf"), True, "1"]
)
def test_reviewed_0027_invalid_mass_inputs(field, value):
    with reviewed_0027_pytest.raises(ValueError):
        reviewed_0027_mass_input(**{field: value})


@reviewed_0027_pytest.mark.parametrize(
    "changes",
    [
        dict(length_m=0),
        pytest.param(
            dict(bore_diameter_m=0),
            marks=pytest.mark.xfail(
                strict=True,
                reason="positive-only bore conflicts with solid-section support",
            ),
        ),
        dict(buoyancy_diameter_m=0.4),
        dict(buoyancy_diameter_m=0.3),
        dict(water_density_kg_m3=0),
    ],
)
def test_reviewed_0027_mass_geometry_and_zero_length_rejected(changes):
    with reviewed_0027_pytest.raises(ValueError):
        reviewed_0027_mass_input(**changes)


def test_reviewed_0027_inputs_are_frozen_and_fluid_density_is_required():
    inputs = reviewed_0027_mass_input()
    with reviewed_0027_pytest.raises(reviewed_0027_FrozenInstanceError):
        inputs.length_m = 1.0
    with reviewed_0027_pytest.raises(TypeError):
        reviewed_0027_HoseMassInput(
            length_m=8.0,
            bore_diameter_m=0.4,
            buoyancy_diameter_m=0.9,
            dry_mass_kg=800.0,
            water_density_kg_m3=1000.0,
        )
    with reviewed_0027_pytest.raises(reviewed_0027_FrozenInstanceError):
        reviewed_0027_DiameterSegment(2.0, 1.0).length_m = 3.0


def test_reviewed_0027_existing_area_and_inertia_solid_limit():
    assert reviewed_0027_cross_sectional_area(2.0, 0.0) == reviewed_0027_pytest.approx(
        reviewed_0027_pi
    )
    assert reviewed_0027_moment_of_inertia(2.0, 0.0) == reviewed_0027_pytest.approx(
        reviewed_0027_pi / 4
    )
    assert reviewed_0027_cross_sectional_area(2.0, 1.0) == reviewed_0027_pytest.approx(
        3 * reviewed_0027_pi / 4
    )


def test_reviewed_0027_existing_exact_international_foot_conversion():
    assert reviewed_0027_length_in_metres(25.0, "ft") == 7.62
    assert reviewed_0027_length_in_metres(7.62, "m") == 7.62
    with reviewed_0027_pytest.raises(ValueError):
        reviewed_0027_length_in_metres(-1.0, "ft")


def test_reviewed_0027_flange_ratio_and_transition_endpoints():
    ratio = reviewed_0027_flange_stiffness_ratio(2.0, 1.0, 0.5)
    assert ratio == reviewed_0027_pytest.approx(17.0)
    base = reviewed_0027_HoseStiffness(1200.0, 5000.0, 800.0)
    start = reviewed_0027_flange_transition_stiffness(base, ratio, 0.0)
    end = reviewed_0027_flange_transition_stiffness(base, ratio, 1.0)
    mid = reviewed_0027_flange_transition_stiffness(base, ratio, 0.5)
    assert start == base
    assert end == reviewed_0027_HoseStiffness(20400.0, 85000.0, 13600.0)
    assert mid == reviewed_0027_HoseStiffness(10800.0, 45000.0, 7200.0)
    assert reviewed_0027_flange_stiffness_ratio(1.0, 1.0, 0.5) == 1.0


def test_reviewed_0027_flange_transition_third_points():
    base = reviewed_0027_HoseStiffness(1500.0, 6000.0, 900.0)
    first = reviewed_0027_flange_transition_stiffness(base, 4.0, 1 / 3)
    second = reviewed_0027_flange_transition_stiffness(base, 4.0, 2 / 3)
    assert first == reviewed_0027_HoseStiffness(3000.0, 12000.0, 1800.0)
    assert second == reviewed_0027_HoseStiffness(4500.0, 18000.0, 2700.0)


@reviewed_0027_pytest.mark.parametrize(
    "args",
    [(1, 0.5, 0.5), (0.5, 1, 0.5), (2, 1, -1), (float("nan"), 1, 0.5), (True, 1, 0.5)],
)
def test_reviewed_0027_invalid_flange_geometry(args):
    with reviewed_0027_pytest.raises(ValueError):
        reviewed_0027_flange_stiffness_ratio(*args)


@reviewed_0027_pytest.mark.parametrize(
    "fraction", [-0.1, 1.1, float("nan"), float("inf"), True]
)
def test_reviewed_0027_transition_does_not_extrapolate(fraction):
    with reviewed_0027_pytest.raises(ValueError):
        reviewed_0027_flange_transition_stiffness(
            reviewed_0027_HoseStiffness(1, 2, 3), 2.0, fraction
        )


@reviewed_0027_pytest.mark.parametrize(
    "ratio", [0, -1, float("nan"), float("inf"), True]
)
def test_reviewed_0027_invalid_stiffness_ratio(ratio):
    with reviewed_0027_pytest.raises(ValueError):
        reviewed_0027_flange_transition_stiffness(
            reviewed_0027_HoseStiffness(1, 2, 3), ratio, 0.5
        )


@reviewed_0027_pytest.mark.parametrize(
    "field", ["bending_stiffness_n_m2", "axial_stiffness_n", "torsional_stiffness_n_m2"]
)
@reviewed_0027_pytest.mark.parametrize("value", [-1, float("nan"), float("inf"), True])
def test_reviewed_0027_invalid_stiffness(field, value):
    with reviewed_0027_pytest.raises(ValueError):
        reviewed_0027_replace(reviewed_0027_HoseStiffness(1, 2, 3), **{field: value})


"""Illustrative examples; expected values follow independent geometric identities."""
from dataclasses import FrozenInstanceError as reviewed_0033_FrozenInstanceError
import importlib as reviewed_0033_importlib
import math as reviewed_0033_math
import pytest as reviewed_0033_pytest
from digitalmodel.common.units import length_in_metres as reviewed_0033_length_in_metres
from digitalmodel.subsea.flexible_pipes.cross_section import (
    FlexiblePipeSection as reviewed_0033_FlexiblePipeSection,
    Layer as reviewed_0033_Layer,
    LayerType as reviewed_0033_LayerType,
)


def reviewed_0033_methods():
    return reviewed_0033_importlib.import_module(
        "digitalmodel.subsea.flexible_pipes.hose_properties"
    )


def test_reviewed_0033_equivalent_diameter_preserves_volume():
    h = reviewed_0033_methods()
    segments = (h.HoseSegment(2.0, 0.8), h.HoseSegment(7.0, 0.3))
    diameter = h.equivalent_buoyancy_diameter_m(segments)
    assert diameter == reviewed_0033_pytest.approx(
        reviewed_0033_math.sqrt(1.91 / 9), rel=1e-12
    )
    volume = reviewed_0033_math.pi * ((0.8 / 2) ** 2 * 2 + (0.3 / 2) ** 2 * 7)
    assert reviewed_0033_math.pi * (
        diameter / 2
    ) ** 2 * 9 == reviewed_0033_pytest.approx(volume, rel=1e-13)


def test_reviewed_0033_equivalent_diameter_subdivision_and_bounds():
    h = reviewed_0033_methods()
    original = (h.HoseSegment(7.0, 0.8), h.HoseSegment(2.0, 0.3))
    divided = (h.HoseSegment(3.0, 0.8), h.HoseSegment(4.0, 0.8), original[1])
    diameter = h.equivalent_buoyancy_diameter_m(original)
    assert 0.3 < diameter < 0.8
    assert h.equivalent_buoyancy_diameter_m(divided) == reviewed_0033_pytest.approx(
        diameter
    )
    assert h.equivalent_buoyancy_diameter_m(
        (h.HoseSegment(7.0, 0.8),)
    ) == reviewed_0033_pytest.approx(0.8, rel=1e-15)


def test_reviewed_0033_reference_property_homothetic_scaling_and_basis():
    h = reviewed_0033_methods()
    reference = h.AnnularSection(0.8, 0.3)
    target = h.AnnularSection(1.6, 0.6)
    force = h.ForceReference(70000.0, reference)
    rotation = h.RigidityReference(30000.0, reference)
    assert h.scale_force_property_n(force, target) == reviewed_0033_pytest.approx(
        280000.0
    )
    by_area = h.scale_rotational_rigidity_n_m2(rotation, target, basis="area")
    by_moment = h.scale_rotational_rigidity_n_m2(
        rotation, target, basis="second_moment"
    )
    assert by_area == reviewed_0033_pytest.approx(120000.0)
    assert by_moment == reviewed_0033_pytest.approx(480000.0)
    assert by_area != by_moment
    assert h.scale_force_property_n(force, reference) == force.value_n


def test_reviewed_0033_existing_annulus_properties_against_hand_integrals():
    from digitalmodel.subsea.connectors.section_properties import PipeSection

    section = PipeSection(0.8, 0.25)
    assert section.area == reviewed_0033_pytest.approx(
        reviewed_0033_math.pi * (0.4**2 - 0.15**2)
    )
    assert section.moment_of_inertia == reviewed_0033_pytest.approx(
        reviewed_0033_math.pi * (0.4**4 - 0.15**4) / 4
    )


def test_reviewed_0033_existing_content_mass_and_length_conversion():
    section = reviewed_0033_FlexiblePipeSection(
        [reviewed_0033_Layer(reviewed_0033_LayerType.OUTER_SHEATH, 0.3, 0.25, 800.0)]
    )
    assert section.content_mass_per_length(1100.0) == reviewed_0033_pytest.approx(
        1100 * reviewed_0033_math.pi * 0.15**2
    )
    assert section.displaced_mass_per_length(1100.0) == reviewed_0033_pytest.approx(
        1100 * reviewed_0033_math.pi * 0.4**2
    )
    assert reviewed_0033_length_in_metres(7.0, "ft") == reviewed_0033_pytest.approx(
        7 * 3048 / 10000
    )
    with reviewed_0033_pytest.raises(ValueError):
        reviewed_0033_length_in_metres(7.0, "unknown")


def test_reviewed_0033_existing_anchor_coordinates_cardinal_direction():
    from digitalmodel.subsea.mooring_analysis.dynmoor import (
        DynmoorLine,
        anchor_position,
    )

    line = DynmoorLine(1, 2.0, 7.0, 180.0, 0.0)
    assert anchor_position(line, 80.0) == reviewed_0033_pytest.approx((-78.0, 7.0))


def test_reviewed_0033_buoyancy_reserve_round_trip():
    h = reviewed_0033_methods()
    inputs = h.BuoyancyRequirement(90.0, 70.0, 1100.0, 0.25)
    mass = h.required_displaced_mass_kg_m(inputs)
    diameter = h.required_buoyancy_diameter_m(inputs)
    assert diameter == reviewed_0033_pytest.approx(
        reviewed_0033_math.sqrt(800 / (1100 * reviewed_0033_math.pi)), rel=1e-12
    )
    assert mass == 200.0
    assert (
        1100 * reviewed_0033_math.pi * diameter** 2 / 4
        == reviewed_0033_pytest.approx(200.0, rel=1e-13)
    )
    unreserved = h.BuoyancyRequirement(90.0, 70.0, 1100.0, 0.0)
    assert h.required_buoyancy_diameter_m(unreserved) < diameter


@reviewed_0033_pytest.mark.parametrize(
    "values", [(90.0, 70.0, 1100.0, 0.25), (1e308, 0.0, 1100.0, 0.0)]
)
def test_reviewed_0033_buoyancy_diameter_matches_existing_circular_geometry(values):
    from digitalmodel.drilling_riser.global_model.build import hydrodynamic_od_m

    h = reviewed_0033_methods()
    inputs = h.BuoyancyRequirement(*values)
    volume = h.required_displaced_mass_kg_m(inputs) / inputs.fluid_density_kg_m3
    expected = reviewed_0033_math.sqrt(volume * (4 / reviewed_0033_math.pi))
    assert hydrodynamic_od_m(volume) == reviewed_0033_pytest.approx(expected, rel=1e-12)
    assert h.required_buoyancy_diameter_m(inputs) == reviewed_0033_pytest.approx(
        hydrodynamic_od_m(volume)
    )


def test_reviewed_0033_buoyancy_diameter_rejects_underflowed_volume():
    h = reviewed_0033_methods()
    inputs = h.BuoyancyRequirement(1e-200, 0.0, 1e200, 0.0)
    with reviewed_0033_pytest.raises(ValueError):
        h.required_buoyancy_diameter_m(inputs)


def test_reviewed_0033_buoyancy_diameter_rejects_unrepresentable_existing_result():
    h = reviewed_0033_methods()
    inputs = h.BuoyancyRequirement(1e308, 0.0, 1.0, 0.0)
    with reviewed_0033_pytest.raises(ValueError):
        h.required_buoyancy_diameter_m(inputs)


def test_reviewed_0033_zero_dry_or_content_mass_is_supported():
    h = reviewed_0033_methods()
    assert (
        h.required_displaced_mass_kg_m(h.BuoyancyRequirement(0.0, 70.0, 1100.0, 0.0))
        == 70.0
    )
    assert (
        h.required_displaced_mass_kg_m(h.BuoyancyRequirement(90.0, 0.0, 1100.0, 0.0))
        == 90.0
    )


def test_reviewed_0033_component_inverse_buoyancy_round_trip():
    h = reviewed_0033_methods()
    outer, bore, length, density = (0.8, 0.3, 2.0, 1100.0)
    displaced = (
        density * reviewed_0033_math.pi * ((outer / 2) ** 2 - (bore / 2) ** 2) * length
    )
    dry_mass = 1700.0
    component = h.ImmersedComponent(
        outer, length, dry_mass, dry_mass - displaced, density
    )
    assert h.equivalent_annular_bore_m(component) == reviewed_0033_pytest.approx(
        bore, rel=1e-13
    )
    doubled = h.ImmersedComponent(
        outer, 2 * length, 2 * dry_mass, 2 * (dry_mass - displaced), density
    )
    assert h.equivalent_annular_bore_m(doubled) == reviewed_0033_pytest.approx(
        bore, rel=1e-13
    )


@reviewed_0033_pytest.mark.parametrize(
    "value",
    [
        -1.0,
        0.0,
        reviewed_0033_math.nan,
        reviewed_0033_math.inf,
        -reviewed_0033_math.inf,
        True,
        "bad",
    ],
)
def test_reviewed_0033_segment_rejects_invalid_geometry(value):
    h = reviewed_0033_methods()
    with reviewed_0033_pytest.raises(ValueError):
        h.HoseSegment(value, 0.8)
    with reviewed_0033_pytest.raises(ValueError):
        h.HoseSegment(7.0, value)


@reviewed_0033_pytest.mark.parametrize(
    "outer,inner",
    [
        (0.3, 0.8),
        (0.8, 0.8),
        pytest.param(
            0.8,
            0.0,
            marks=pytest.mark.xfail(
                strict=True,
                reason="positive-only bore conflicts with solid-section support",
            ),
        ),
        (reviewed_0033_math.inf, 0.3),
        (0.8, reviewed_0033_math.nan),
        (True, 0.3),
    ],
)
def test_reviewed_0033_annulus_rejects_invalid_geometry(outer, inner):
    with reviewed_0033_pytest.raises(ValueError):
        reviewed_0033_methods().AnnularSection(outer, inner)


@reviewed_0033_pytest.mark.parametrize(
    "value", [-1.0, 0.0, reviewed_0033_math.nan, reviewed_0033_math.inf, True, "bad"]
)
def test_reviewed_0033_property_reference_rejects_invalid_value(value):
    h = reviewed_0033_methods()
    section = h.AnnularSection(0.8, 0.3)
    for record in (h.ForceReference, h.RigidityReference):
        with reviewed_0033_pytest.raises(ValueError):
            record(value, section)


@reviewed_0033_pytest.mark.parametrize(
    "index,value",
    [
        (0, -1.0),
        (1, -1.0),
        (2, 0.0),
        (2, reviewed_0033_math.inf),
        (3, -0.1),
        (3, reviewed_0033_math.nan),
        (3, True),
    ],
)
def test_reviewed_0033_buoyancy_rejects_invalid_input(index, value):
    values = [90.0, 70.0, 1100.0, 0.25]
    values[index] = value
    with reviewed_0033_pytest.raises(ValueError):
        reviewed_0033_methods().BuoyancyRequirement(*values)


def test_reviewed_0033_invalid_aggregate_and_basis():
    h = reviewed_0033_methods()
    with reviewed_0033_pytest.raises(ValueError):
        h.equivalent_buoyancy_diameter_m(())
    with reviewed_0033_pytest.raises(ValueError):
        h.BuoyancyRequirement(0.0, 0.0, 1100.0, 0.0)
    section = h.AnnularSection(0.8, 0.3)
    ref = h.RigidityReference(30000.0, section)
    with reviewed_0033_pytest.raises(ValueError):
        h.scale_rotational_rigidity_n_m2(ref, section, basis="other")
    with reviewed_0033_pytest.raises(TypeError):
        h.scale_rotational_rigidity_n_m2(ref, section)


@reviewed_0033_pytest.mark.parametrize(
    "values",
    [
        (0.8, 0.0, 1700.0, 900.0, 1100.0),
        (0.8, 2.0, 1700.0, 1700.0, 1100.0),
        (0.8, 2.0, 1700.0, -900.0, 1100.0),
        (0.8, 2.0, 1700.0, 1900.0, 1100.0),
        (0.8, 2.0, reviewed_0033_math.nan, 900.0, 1100.0),
        (0.8, 2.0, 1700.0, 900.0, 0.0),
    ],
)
def test_reviewed_0033_component_rejects_invalid_or_impossible_displacement(values):
    h = reviewed_0033_methods()
    with reviewed_0033_pytest.raises(ValueError):
        h.equivalent_annular_bore_m(h.ImmersedComponent(*values))


def test_reviewed_0033_input_records_are_frozen():
    segment = reviewed_0033_methods().HoseSegment(7.0, 0.8)
    with reviewed_0033_pytest.raises(reviewed_0033_FrozenInstanceError):
        segment.length_m = 2.0


def test_reviewed_0033_unrepresentable_calculations_raise():
    h = reviewed_0033_methods()
    with reviewed_0033_pytest.raises(ValueError):
        h.required_displaced_mass_kg_m(
            h.BuoyancyRequirement(1e308, 1e308, 1100.0, 0.25)
        )
    with reviewed_0033_pytest.raises(ValueError):
        h.AnnularSection(1e100, 1e99)


def test_reviewed_0033_component_unrepresentable_intermediate_raises_value_error():
    h = reviewed_0033_methods()
    inputs = h.ImmersedComponent(0.8, 1e-200, 1700.0, 900.0, 1e-200)
    with reviewed_0033_pytest.raises(ValueError):
        h.equivalent_annular_bore_m(inputs)


def test_reviewed_0033_component_rejects_bore_rounded_to_outer_diameter():
    h = reviewed_0033_methods()
    inputs = h.ImmersedComponent(0.8, 2.0, 1700.0, 900.0, 1e200)
    with reviewed_0033_pytest.raises(
        ValueError, match="displacement cannot be resolved"
    ):
        h.equivalent_annular_bore_m(inputs)


def test_reviewed_0033_scaling_rejects_malformed_records():
    h = reviewed_0033_methods()
    section = h.AnnularSection(0.8, 0.3)
    for record in (h.ForceReference, h.RigidityReference):
        with reviewed_0033_pytest.raises(ValueError):
            record(70000.0, None)
    with reviewed_0033_pytest.raises(ValueError):
        h.scale_force_property_n(h.ForceReference(70000.0, section), None)
    with reviewed_0033_pytest.raises(ValueError):
        h.scale_rotational_rigidity_n_m2(
            h.RigidityReference(30000.0, section), None, basis="area"
        )


def test_reviewed_0033_equivalent_diameter_snapshots_iterable():
    h = reviewed_0033_methods()
    pieces = (h.HoseSegment(7.0, 0.8), h.HoseSegment(2.0, 0.3))
    assert h.equivalent_buoyancy_diameter_m(
        iter(pieces)
    ) == reviewed_0033_pytest.approx(h.equivalent_buoyancy_diameter_m(pieces))


def test_reviewed_0033_remaining_unrepresentable_results_raise():
    h = reviewed_0033_methods()
    section = h.AnnularSection(0.8, 0.3)
    larger = h.AnnularSection(1.6, 0.6)
    with reviewed_0033_pytest.raises(ValueError):
        h.scale_force_property_n(h.ForceReference(1e308, section), larger)
    with reviewed_0033_pytest.raises(ValueError):
        h.scale_rotational_rigidity_n_m2(
            h.RigidityReference(1e308, section), larger, basis="second_moment"
        )
    with reviewed_0033_pytest.raises(ValueError):
        h.required_buoyancy_diameter_m(h.BuoyancyRequirement(1e308, 0.0, 0.25, 0.0))


@pytest.mark.xfail(
    strict=True,
    reason="overflow rejection conflicts with the scaled equivalent diameter kernel",
)
def test_reviewed_0033_equivalent_diameter_overflow_policy():
    h = reviewed_0033_methods()
    with reviewed_0033_pytest.raises(ValueError):
        h.equivalent_buoyancy_diameter_m((h.HoseSegment(7.0, 1e200),))


def test_bend_radius_accepts_reviewed_keyword_name():
    data = BendRadiusInput(diameter_m=0.2, radius_to_diameter_dimensionless=7.0)
    assert minimum_bend_radius(data) == pytest.approx(1.4)
    assert reviewed_0003_minimum_bend_radius_m(data) == pytest.approx(1.4)


def test_segment_accepts_both_reviewed_diameter_names():
    outer = DiameterSegment(length_m=2.0, outer_diameter_m=0.5)
    buoyancy = DiameterSegment(length_m=2.0, buoyancy_diameter_m=0.5)
    assert outer == buoyancy
    with pytest.raises(ValueError):
        DiameterSegment(2.0, 0.5, buoyancy_diameter_m=0.6)
