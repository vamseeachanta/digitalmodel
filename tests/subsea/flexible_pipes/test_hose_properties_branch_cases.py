"""Test cases of the four reviewed hose conversion branches, run on the merged module (#4770).

PR #4766 landed one hose-properties module. This file carries the cases of the
reviewed branches ``xlsconv/q0003-20261116`` (f3ab0c23e), ``q0015`` (c131f417d),
``q0027`` (0930635a3) and ``q0033`` (389849055) over to that module's API. Each
test names its branch and original test. Inputs and expected values are copied
from the branch tests unchanged; only the call is adapted to the merged API.

Comparator class: ``closed-form``. Every expected value is a hand formula or
identity written in the branch test (cylinder volumes, annular A and I ratios,
linear interpolation), not a capture of the merged module's output.

Cases left out, because the merged module has no counterpart:
* q0003 ``feet_to_metres`` / ``millimetres_to_metres``: the merged module takes
  SI and points to ``digitalmodel.common.units`` for boundary conversion.
* q0015 ``AnnularStiffnessInput`` rule "enlarged OD >= base OD": the merged
  ``scale_annular_property`` moves a property to any target section.
* q0033 ``required_buoyancy_diameter_m`` failure cases and the whole of
  ``equivalent_annular_bore_m``: not landed by #4766. The circle sizing value
  case is checked here through ``hydrodynamic_od_m``, as the merged docstring
  directs; the inverse-bore method is not established on main.
* q0033 ``BuoyancyRequirement.fluid_density_kg_m3`` checks: the merged input has
  no fluid density, since it stops at displaced mass per length.
* Tests of other modules (section, units, capping-stack and mooring helpers)
  and frozen-dataclass checks of branch-only records.

Disputed cases are kept as ``xfail(strict=True)`` with the reason, so a later
change to the merged module's input domain shows up as an unexpected pass.
"""

from math import inf, isclose, nan, pi, sqrt

import numpy as np
import pytest

from digitalmodel.drilling_riser.global_model.build import MIN_OD_M, hydrodynamic_od_m
from digitalmodel.drilling_riser.section import cross_sectional_area, moment_of_inertia
from digitalmodel.installation.pipelay.integrity import displaced_weight_per_length
from digitalmodel.subsea.flexible_pipes.cross_section import (
    GRAVITY,
    FlexiblePipeSection,
    Layer,
    LayerType,
)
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


def eq_d(*pairs):
    """Equivalent buoyancy diameter of (length_m, outer_diameter_m) pairs."""
    return equivalent_buoyancy_diameter([DiameterSegment(length, d) for length, d in pairs]).diameter_m


def scaled(value, reference, target, basis):
    """Scale ``value`` from reference (OD, ID) to target (OD, ID)."""
    return scale_annular_property(
        PropertyScaleInput(value, AnnularSection(*reference), AnnularSection(*target), basis)
    ).value


def mass(length, dry, bore, outer, rho_c, rho_w):
    return hose_mass(HoseMassInput(length, dry, bore, outer, rho_c, rho_w))


ZERO_OD_DISPUTE = (
    "Branches disagree: q0003 and q0015 accept a zero-diameter segment (no "
    "displacement); q0027 and q0033 reject it. The merged module accepts it."
)
ZERO_BORE_DISPUTE = (
    "Branches disagree: q0003 and q0015 accept a zero bore (solid section); "
    "q0027 and q0033 reject it. The merged module accepts it."
)
NUMERIC_RANGE = (
    "q0015 rescales before squaring and returns a value; the merged module "
    "squares L*D**2 directly and raises ValueError on overflow. Numeric-range "
    "difference only: no value disagrees."
)


# --------------------------------------------------------------------------
# q0003 (tests/subsea/test_hose_properties.py)
# --------------------------------------------------------------------------

Q0003_REFERENCE = (0.8, 0.4)
Q0003_PROPERTIES = {
    # name: (value, basis) as in q0003 reference_properties()
    "bending_empty_n_m2": (16000.0, "second_moment"),
    "bending_pressurized_n_m2": (32000.0, "second_moment"),
    "torsional_n_m2": (48000.0, "second_moment"),
    "axial_empty_n": (800000.0, "area"),
    "axial_pressurized_n": (1200000.0, "area"),
    "breaking_strength_n": (200000.0, "area"),
}


def test_q0003_equivalent_diameter_preserves_cylinder_volume():
    result = equivalent_buoyancy_diameter([DiameterSegment(2.0, 0.2), DiameterSegment(6.0, 0.4)])
    volume_m3 = pi * 0.1**2 * 2.0 + pi * 0.2**2 * 6.0
    assert result.total_length_m == 8.0
    assert pi * (result.diameter_m / 2.0) ** 2 * 8.0 == pytest.approx(volume_m3)
    assert result.diameter_m == pytest.approx(sqrt(13) / 10, rel=REL)


def test_q0003_equivalent_diameter_is_independent_of_subdivision_and_order():
    assert eq_d((8.0, 0.4)) == pytest.approx(0.4)
    assert eq_d((3.0, 0.4), (5.0, 0.4)) == pytest.approx(0.4)
    assert eq_d((5.0, 0.4), (3.0, 0.4)) == pytest.approx(0.4)
    assert eq_d((2.0, 0.0)) == 0


def test_q0003_empty_profile_is_rejected():
    with pytest.raises(ValueError):
        equivalent_buoyancy_diameter(())


def test_q0003_uniform_geometric_scale_gives_fourth_and_second_power_laws():
    expected = {
        "bending_empty_n_m2": 1000.0,
        "bending_pressurized_n_m2": 2000.0,
        "torsional_n_m2": 3000.0,
        "axial_empty_n": 200000.0,
        "axial_pressurized_n": 300000.0,
        "breaking_strength_n": 50000.0,
    }
    for name, (value, basis) in Q0003_PROPERTIES.items():
        assert scaled(value, Q0003_REFERENCE, (0.4, 0.2), basis) == pytest.approx(expected[name]), name


def test_q0003_identity_and_different_bore_scaling():
    for name, (value, basis) in Q0003_PROPERTIES.items():
        assert scaled(value, Q0003_REFERENCE, Q0003_REFERENCE, basis) == pytest.approx(value, rel=REL), name
    # Same outside diameter, solid section: area ratio 4/3, second-moment ratio 16/15.
    assert scaled(800000.0, Q0003_REFERENCE, (0.8, 0.0), "area") == pytest.approx(800000.0 * 4 / 3)
    assert scaled(16000.0, Q0003_REFERENCE, (0.8, 0.0), "second_moment") == pytest.approx(16000.0 * 16 / 15)


def test_q0003_scaling_ratios_match_existing_section_properties():
    assert scaled(800000.0, Q0003_REFERENCE, (0.5, 0.3), "area") / 800000.0 == pytest.approx(
        cross_sectional_area(0.5, 0.3) / cross_sectional_area(0.8, 0.4), rel=REL
    )
    assert scaled(16000.0, Q0003_REFERENCE, (0.5, 0.3), "second_moment") / 16000.0 == pytest.approx(
        moment_of_inertia(0.5, 0.3) / moment_of_inertia(0.8, 0.4), rel=REL
    )


def test_q0003_submerged_hose_mass_by_volume_balance():
    result = mass(8.0, 120.0, 0.2, 0.4, 800.0, 1000.0)
    fluid = pi * 0.1**2 * 8 * 800
    displacement = pi * 0.2**2 * 8 * 1000
    assert result.dry_mass_per_length_kg_m == 15.0
    assert result.contents_mass_kg == pytest.approx(fluid)
    assert result.displaced_mass_kg == pytest.approx(displacement)
    assert result.filled_submerged_mass_kg == pytest.approx(120 + fluid - displacement)
    assert result.filled_submerged_mass_kg == pytest.approx(120 - 256 * pi)
    assert result.filled_submerged_mass_kg < 0


def test_q0003_submerged_hose_mass_matches_existing_flexible_pipe_section():
    section = FlexiblePipeSection([
        Layer(
            layer_type=LayerType.PRESSURE_SHEATH,
            inner_diameter=0.2,
            thickness=0.1,
            density=15 / (pi * (0.2**2 - 0.1**2)),
        )
    ])
    result = mass(8, 120, 0.2, 0.4, 800, 1000)
    assert section.dry_mass_per_length() == pytest.approx(15)
    assert result.filled_submerged_mass_kg / 8 * GRAVITY == pytest.approx(
        section.submerged_weight_per_length(800, 1000)
    )


def test_q0003_displaced_hose_mass_matches_existing_pipelay_displacement():
    result = mass(8, 120, 0.2, 0.4, 800, 1000)
    assert result.displaced_mass_kg / 8 * 9.80665 == pytest.approx(displaced_weight_per_length(0.4, 1000))


def test_q0003_neutral_buoyancy_limit():
    displaced = 1000 * pi * 0.2**2 * 5
    assert mass(5.0, displaced, 0.0, 0.4, 0.0, 1000).filled_submerged_mass_kg == pytest.approx(0)


@pytest.mark.xfail(
    strict=True, raises=ValueError,
    reason="q0003 accepts a zero external density (in-air limit); the merged module "
    "requires water_density_kg_m3 > 0, as q0015, q0027 and q0033 do.",
)
def test_q0003_zero_density_limit():
    assert mass(5.0, 0.0, 0.0, 0.4, 0.0, 0.0).filled_submerged_mass_kg == 0
    assert mass(5.0, 80.0, 0.0, 0.4, 0.0, 0.0).filled_submerged_mass_kg == 80


def test_q0003_float_mass_and_signed_net_buoyancy():
    result = float_mass(FloatMassInput(0.8, 500.0, 1000.0))
    assert result.displaced_mass_kg == 800
    assert result.dry_mass_kg == 300
    assert float_mass(FloatMassInput(0.8, -100.0, 1000.0)).dry_mass_kg == 900


def test_q0003_bend_radius_requires_an_explicit_dimensionless_factor():
    assert minimum_bend_radius(BendRadiusInput(0.2, 7.0)) == pytest.approx(1.4)


@pytest.mark.parametrize("bad", [nan, inf, -inf, True, "2"])
def test_q0003_nonphysical_numeric_types_are_rejected(bad):
    calls = [
        lambda: DiameterSegment(bad, 0.2),
        lambda: DiameterSegment(2.0, bad),
        lambda: AnnularSection(bad, 0.1),
        lambda: AnnularSection(0.4, bad),
        lambda: minimum_bend_radius(BendRadiusInput(0.2, bad)),
        lambda: float_mass(FloatMassInput(0.8, bad, 1000)),
        lambda: scaled(bad, Q0003_REFERENCE, (0.4, 0.2), "area"),
        lambda: mass(8, bad, 0.2, 0.4, 800, 1000),
    ]
    for call in calls:
        with pytest.raises(ValueError):
            call()


@pytest.mark.parametrize("call", [
    lambda: DiameterSegment(0, 0.2),
    lambda: DiameterSegment(-2, 0.2),
    lambda: DiameterSegment(2, -0.2),
    lambda: AnnularSection(0, 0),
    lambda: AnnularSection(0.4, 0.4),
    lambda: AnnularSection(0.4, 0.5),
    lambda: AnnularSection(0.4, -0.1),
    lambda: minimum_bend_radius(BendRadiusInput(0.2, 0)),
    lambda: minimum_bend_radius(BendRadiusInput(0, 7)),
    lambda: float_mass(FloatMassInput(0, 0, 1000)),
    lambda: float_mass(FloatMassInput(0.8, 900, 1000)),
    lambda: float_mass(FloatMassInput(0.8, 0, 0)),
    lambda: scaled(-1, Q0003_REFERENCE, (0.4, 0.2), "area"),
    lambda: mass(0, 80, 0.2, 0.4, 800, 1000),
    lambda: mass(8, -1, 0.2, 0.4, 800, 1000),
    lambda: mass(8, 80, 0.2, 0.4, -1, 1000),
    lambda: mass(8, 80, 0.2, 0.4, 800, -1),
])
def test_q0003_invalid_physical_domains_are_rejected(call):
    with pytest.raises(ValueError):
        call()


# --------------------------------------------------------------------------
# q0015 (tests/subsea/flexible_pipes/test_hose_properties.py)
# --------------------------------------------------------------------------

Q0015_HOSE = dict(length=4.0, dry=800.0, bore=0.3, outer=0.5, rho_c=900.0, rho_w=1000.0)


def q0015_mass(**changes):
    return mass(**(Q0015_HOSE | changes))


def test_q0015_hose_contents_and_displacement_from_cylinder_volumes():
    result = q0015_mass()
    assert result.dry_mass_per_length_kg_m == pytest.approx(200.0)
    assert result.contents_mass_kg == pytest.approx(81 * pi)
    assert result.displaced_mass_kg == pytest.approx(250 * pi)
    assert result.empty_submerged_mass_kg == pytest.approx(800 - 250 * pi)
    assert result.filled_submerged_mass_kg == pytest.approx(800 - 169 * pi)


def test_q0015_contents_density_and_dry_mass_are_independent():
    result = q0015_mass()
    changed = q0015_mass(rho_c=1800.0)
    assert changed.contents_mass_kg == pytest.approx(2 * result.contents_mass_kg)
    assert changed.empty_submerged_mass_kg == result.empty_submerged_mass_kg
    assert changed.filled_submerged_mass_kg - result.filled_submerged_mass_kg == pytest.approx(
        result.contents_mass_kg
    )


def test_q0015_buoyant_hose_preserves_negative_apparent_mass():
    result = q0015_mass(dry=100.0)
    assert result.empty_submerged_mass_kg == pytest.approx(100 - 250 * pi)
    assert result.empty_submerged_mass_kg < 0


@pytest.mark.parametrize("update", [{"rho_c": 0.0}, {"bore": 0.0}])
def test_q0015_empty_contents_and_zero_bore_limits(update):
    result = q0015_mass(**update)
    assert result.contents_mass_kg == 0.0
    assert np.copysign(1.0, result.contents_mass_kg) == 1.0
    assert result.filled_submerged_mass_kg == result.empty_submerged_mass_kg


def test_q0015_doubling_length_and_total_dry_mass_preserves_linear_density():
    a = q0015_mass()
    b = q0015_mass(length=8.0, dry=1600.0)
    assert b.dry_mass_per_length_kg_m == a.dry_mass_per_length_kg_m
    assert b.filled_submerged_mass_kg == pytest.approx(2 * a.filled_submerged_mass_kg)


@pytest.mark.parametrize("field,value", [
    ("length", 0), ("length", -2),
    ("dry", -2), ("bore", -0.1),
    ("bore", 0.5), ("outer", 0.1),
    ("outer", 0), ("rho_c", -2),
    ("rho_w", 0), ("rho_w", -2),
])
def test_q0015_rejects_invalid_hose_dimensions_and_densities(field, value):
    with pytest.raises(ValueError):
        q0015_mass(**{field: value})


@pytest.mark.parametrize("field", list(Q0015_HOSE))
@pytest.mark.parametrize("value", [nan, inf, -inf, True])
def test_q0015_rejects_nonfinite_and_boolean_hose_inputs(field, value):
    with pytest.raises(ValueError):
        q0015_mass(**{field: value})


def test_q0015_equivalent_diameter_conserves_total_displaced_volume():
    result = eq_d((2.0, 0.4), (6.0, 0.8))
    assert result == pytest.approx(sqrt(13) / 5)
    assert pi * (result / 2) ** 2 * 8 == pytest.approx(pi * 0.2**2 * 2 + pi * 0.4**2 * 6)


def test_q0015_equivalent_diameter_matches_existing_per_metre_conversion():
    volume_per_m = (cross_sectional_area(0.4, 0.0) * 2.0 + cross_sectional_area(0.8, 0.0) * 6.0) / 8.0
    assert eq_d((2.0, 0.4), (6.0, 0.8)) == pytest.approx(hydrodynamic_od_m(volume_per_m))


def test_q0015_zero_displacement_differs_from_existing_minimum_diameter():
    assert hydrodynamic_od_m(0.0) == MIN_OD_M
    assert eq_d((4.0, 0.0)) == 0.0


def test_q0015_equivalent_diameter_segmentation_and_equal_diameter_identities():
    one = eq_d((8.0, 0.4))
    assert eq_d((2.0, 0.4), (6.0, 0.4)) == pytest.approx(one)
    assert one == pytest.approx(0.4)


def test_q0015_zero_displacement_length_contributes_to_average():
    assert eq_d((4.0, 0.0), (4.0, 0.6)) == pytest.approx(0.6 / sqrt(2))


@pytest.mark.xfail(strict=True, raises=ValueError, reason=NUMERIC_RANGE)
def test_q0015_equivalent_diameter_avoids_unnecessary_overflow():
    assert eq_d((1e200, 1e200), (1e200, 1e200)) == pytest.approx(1e200)


@pytest.mark.xfail(strict=True, raises=ValueError, reason=NUMERIC_RANGE)
def test_q0015_equivalent_diameter_retains_small_weighted_contributions():
    assert eq_d((1e300, 1e-100), (1e-300, 1e200)) == pytest.approx(sqrt(2) * 1e-100, rel=REL, abs=0.0)


def test_q0015_rejects_empty_segments():
    with pytest.raises(ValueError):
        equivalent_buoyancy_diameter(())


@pytest.mark.parametrize("length,diameter", [
    (0, 0.4), (-2, 0.4), (2, -0.1), (inf, 0.4),
    (2, nan), (True, 0.4), (2, False),
])
def test_q0015_rejects_invalid_equivalent_diameter_segments(length, diameter):
    with pytest.raises(ValueError):
        DiameterSegment(length, diameter)


def test_q0015_annular_ratio_uses_existing_geometry_and_unchanged_bore():
    assert scaled(1.0, (0.4, 0.2), (0.6, 0.2), "second_moment") == pytest.approx(16 / 3)
    assert scaled(1.0, (0.4, 0.2), (0.4, 0.2), "second_moment") == pytest.approx(1)
    assert scaled(1.0, (0.4, 0.0), (0.8, 0.0), "second_moment") == pytest.approx(16)


@pytest.mark.parametrize("outer,inner,enlarged", [
    (0, 0, 1), (0.4, -0.1, 0.6), (0.4, 0.4, 0.6),
    (0.4, 0.2, inf), (nan, 0.2, 0.6), (True, 0.2, 2), (0.4, False, 0.6),
])
def test_q0015_rejects_invalid_annular_ratio_inputs(outer, inner, enlarged):
    with pytest.raises(ValueError):
        scaled(1.0, (outer, inner), (enlarged, inner), "second_moment")


def test_q0015_rejects_unrepresentable_mass_and_inertia_outputs():
    with pytest.raises(ValueError):
        q0015_mass(length=1e300, outer=1e100)
    with pytest.raises(ValueError):
        scaled(1.0, (1e100, 0.0), (2e100, 0.0), "second_moment")


def test_q0015_float_balance():
    # q0015 reuse pattern: a float displaces 1 m^3 and has 750 kg net uplift.
    result = float_mass(FloatMassInput(1.0, 750.0, 1000.0))
    assert result.displaced_mass_kg == pytest.approx(1000.0)
    assert result.dry_mass_kg == pytest.approx(250.0)


# --------------------------------------------------------------------------
# q0027 (tests/subsea/flexible_pipes/test_hose_properties.py)
# --------------------------------------------------------------------------

Q0027_HOSE = dict(length=8.0, dry=800.0, bore=0.4, outer=0.9, rho_c=800.0, rho_w=1000.0)


def q0027_mass(**changes):
    return mass(**(Q0027_HOSE | changes))


def test_q0027_equivalent_diameter_preserves_displaced_volume():
    diameter = eq_d((2.0, 0.5), (6.0, 1.5))
    assert diameter == pytest.approx(sqrt(1.75), rel=1e-14)
    assert pi / 4 * diameter**2 * 8 == pytest.approx(3.5 * pi)


def test_q0027_equivalent_diameter_is_invariant_to_segmentation():
    assert eq_d((8.0, 1.0)) == 1.0
    assert eq_d((3.0, 1.0), (5.0, 1.0)) == 1.0


@pytest.mark.xfail(
    strict=True, raises=ValueError,
    reason="q0027 accepts numpy integers; the merged module accepts built-in int "
    "and float only, as q0015 states. Input-type difference, no value disagrees.",
)
def test_q0027_diameter_segment_accepts_numpy_integer_inputs():
    assert equivalent_buoyancy_diameter([DiameterSegment(np.int64(2), np.int64(1))]).diameter_m == 1.0


def test_q0027_equivalent_diameter_lies_between_extremes():
    assert 0.4 < eq_d((1.0, 0.4), (9.0, 1.2)) < 1.2


def test_q0027_empty_segments_rejected():
    with pytest.raises(ValueError, match="DiameterSegment"):
        equivalent_buoyancy_diameter(())


@pytest.mark.parametrize("field", ["length_m", "outer_diameter_m"])
@pytest.mark.parametrize("value", [
    0, -1, nan, inf, True, "2",
])
def test_q0027_invalid_diameter_segment(field, value):
    if field == "outer_diameter_m" and value is not True and value == 0:
        return  # disputed: see test_q0027_zero_diameter_segment_rejected
    args = {"length_m": 2.0, "outer_diameter_m": 1.0, field: value}
    with pytest.raises(ValueError):
        DiameterSegment(**args)


@pytest.mark.xfail(strict=True, reason=ZERO_OD_DISPUTE)
def test_q0027_zero_diameter_segment_rejected():
    with pytest.raises(ValueError):
        DiameterSegment(2.0, 0)


def test_q0027_hose_mass_uses_supplied_dry_mass_and_distinct_fluid_densities():
    result = q0027_mass()
    assert result.dry_mass_per_length_kg_m == 100.0
    assert result.contents_mass_kg == pytest.approx(256 * pi)
    assert result.displaced_mass_kg == pytest.approx(1620 * pi)
    assert result.filled_submerged_mass_kg == pytest.approx(800 - 1364 * pi)
    assert result.empty_submerged_mass_kg == pytest.approx(800 - 1620 * pi)


def test_q0027_empty_hose_and_negative_effective_mass_are_supported():
    result = q0027_mass(rho_c=0.0)
    assert result.contents_mass_kg == 0.0
    assert result.filled_submerged_mass_kg == result.empty_submerged_mass_kg
    assert result.filled_submerged_mass_kg < 0


def test_q0027_hose_mass_scales_with_length_when_dry_mass_scales():
    a = q0027_mass()
    b = q0027_mass(length=16.0, dry=1600.0)
    assert b.filled_submerged_mass_kg == pytest.approx(2 * a.filled_submerged_mass_kg)
    assert b.dry_mass_per_length_kg_m == a.dry_mass_per_length_kg_m


@pytest.mark.parametrize("field", list(Q0027_HOSE))
@pytest.mark.parametrize("value", [-1, nan, inf, True, "1"])
def test_q0027_invalid_mass_inputs(field, value):
    with pytest.raises(ValueError):
        q0027_mass(**{field: value})


@pytest.mark.parametrize("changes", [
    dict(length=0), dict(outer=0.4), dict(outer=0.3), dict(rho_w=0),
])
def test_q0027_mass_geometry_and_zero_length_rejected(changes):
    with pytest.raises(ValueError):
        q0027_mass(**changes)


@pytest.mark.xfail(strict=True, reason=ZERO_BORE_DISPUTE)
def test_q0027_zero_bore_rejected():
    with pytest.raises(ValueError):
        q0027_mass(bore=0)


Q0027_STIFFNESS = (1200.0, 5000.0, 800.0)  # EI N*m2, EA N, GJ N*m2


def test_q0027_flange_ratio_and_transition_endpoints():
    ratio = scaled(1.0, (1.0, 0.5), (2.0, 0.5), "second_moment")
    assert ratio == pytest.approx(17.0)  # (16 - 1/16)/(1 - 1/16)
    for fraction, expected in ((0.0, Q0027_STIFFNESS), (1.0, (20400.0, 85000.0, 13600.0)),
                               (0.5, (10800.0, 45000.0, 7200.0))):
        got = [transition_property(TransitionInput(body, ratio, fraction)) for body in Q0027_STIFFNESS]
        assert got == pytest.approx(expected, rel=REL), fraction
    assert scaled(1.0, (1.0, 0.5), (1.0, 0.5), "second_moment") == 1.0


def test_q0027_flange_transition_third_points():
    base = (1500.0, 6000.0, 900.0)
    first = [transition_property(TransitionInput(b, 4.0, 1 / 3)) for b in base]
    second = [transition_property(TransitionInput(b, 4.0, 2 / 3)) for b in base]
    assert first == pytest.approx((3000.0, 12000.0, 1800.0), rel=REL)
    assert second == pytest.approx((4500.0, 18000.0, 2700.0), rel=REL)


@pytest.mark.parametrize("flange,body,bore", [
    (1, 0.5, 0.5), (0.5, 1, 0.5), (2, 1, -1), (nan, 1, 0.5), (True, 1, 0.5),
])
def test_q0027_invalid_flange_geometry(flange, body, bore):
    with pytest.raises(ValueError):
        scaled(1.0, (body, bore), (flange, bore), "second_moment")


@pytest.mark.parametrize("fraction", [-0.1, 1.1, nan, inf, True])
def test_q0027_transition_does_not_extrapolate(fraction):
    with pytest.raises(ValueError):
        transition_property(TransitionInput(1.0, 2.0, fraction))


@pytest.mark.parametrize("ratio", [0, -1, nan, inf, True])
def test_q0027_invalid_stiffness_ratio(ratio):
    with pytest.raises(ValueError):
        transition_property(TransitionInput(1.0, ratio, 0.5))


@pytest.mark.parametrize("value", [-1, nan, inf, True])
def test_q0027_invalid_stiffness(value):
    with pytest.raises(ValueError):
        transition_property(TransitionInput(value, 2.0, 0.5))


# --------------------------------------------------------------------------
# q0033 (tests/subsea/flexible_pipes/test_hose_properties.py)
# --------------------------------------------------------------------------


def test_q0033_equivalent_diameter_preserves_volume():
    diameter = eq_d((2.0, 0.8), (7.0, 0.3))
    assert diameter == pytest.approx(sqrt(1.91 / 9), rel=REL)
    volume = pi * ((0.8 / 2) ** 2 * 2 + (0.3 / 2) ** 2 * 7)
    assert pi * (diameter / 2) ** 2 * 9 == pytest.approx(volume, rel=1e-13)


def test_q0033_equivalent_diameter_subdivision_and_bounds():
    diameter = eq_d((7.0, 0.8), (2.0, 0.3))
    assert 0.3 < diameter < 0.8
    assert eq_d((3.0, 0.8), (4.0, 0.8), (2.0, 0.3)) == pytest.approx(diameter)
    assert eq_d((7.0, 0.8)) == pytest.approx(0.8, rel=1e-15)


def test_q0033_equivalent_diameter_snapshots_iterable():
    pieces = (DiameterSegment(7.0, 0.8), DiameterSegment(2.0, 0.3))
    assert equivalent_buoyancy_diameter(iter(pieces)).diameter_m == pytest.approx(
        equivalent_buoyancy_diameter(pieces).diameter_m
    )


def test_q0033_reference_property_homothetic_scaling_and_basis():
    reference, target = (0.8, 0.3), (1.6, 0.6)
    assert scaled(70000.0, reference, target, "area") == pytest.approx(280000.0)
    by_area = scaled(30000.0, reference, target, "area")
    by_moment = scaled(30000.0, reference, target, "second_moment")
    assert by_area == pytest.approx(120000.0)
    assert by_moment == pytest.approx(480000.0)
    assert by_area != by_moment
    assert scaled(70000.0, reference, reference, "area") == 70000.0


def test_q0033_buoyancy_reserve_round_trip():
    # Circle sizing through hydrodynamic_od_m, as the merged docstring directs.
    displaced = required_displaced_mass(BuoyancyRequirementInput(90.0, 70.0, 0.25))
    diameter = hydrodynamic_od_m(displaced / 1100.0)
    assert displaced == 200.0
    assert diameter == pytest.approx(sqrt(800 / (1100 * pi)), rel=REL)
    assert 1100 * pi * diameter**2 / 4 == pytest.approx(200.0, rel=1e-13)
    unreserved = required_displaced_mass(BuoyancyRequirementInput(90.0, 70.0, 0.0))
    assert hydrodynamic_od_m(unreserved / 1100.0) < diameter


@pytest.mark.parametrize("values", [(90.0, 70.0, 1100.0, 0.25), (1e308, 0.0, 1100.0, 0.0)])
def test_q0033_buoyancy_diameter_matches_existing_circular_geometry(values):
    dry, contents, density, reserve = values
    volume = required_displaced_mass(BuoyancyRequirementInput(dry, contents, reserve)) / density
    assert hydrodynamic_od_m(volume) == pytest.approx(sqrt(volume * (4 / pi)), rel=REL)


def test_q0033_zero_dry_or_content_mass_is_supported():
    assert required_displaced_mass(BuoyancyRequirementInput(0.0, 70.0, 0.0)) == 70.0
    assert required_displaced_mass(BuoyancyRequirementInput(90.0, 0.0, 0.0)) == 90.0


@pytest.mark.parametrize("value", [-1.0, 0.0, nan, inf, -inf, True, "bad"])
def test_q0033_segment_rejects_invalid_geometry(value):
    with pytest.raises(ValueError):
        DiameterSegment(value, 0.8)
    if value is not True and value == 0.0:
        return  # disputed: see test_q0033_zero_diameter_segment_rejected
    with pytest.raises(ValueError):
        DiameterSegment(7.0, value)


@pytest.mark.xfail(strict=True, reason=ZERO_OD_DISPUTE)
def test_q0033_zero_diameter_segment_rejected():
    with pytest.raises(ValueError):
        DiameterSegment(7.0, 0.0)


@pytest.mark.parametrize("outer,inner", [(0.3, 0.8), (0.8, 0.8), (inf, 0.3), (0.8, nan), (True, 0.3)])
def test_q0033_annulus_rejects_invalid_geometry(outer, inner):
    with pytest.raises(ValueError):
        AnnularSection(outer, inner)


@pytest.mark.xfail(strict=True, reason=ZERO_BORE_DISPUTE)
def test_q0033_annulus_rejects_zero_bore():
    with pytest.raises(ValueError):
        AnnularSection(0.8, 0.0)


@pytest.mark.parametrize("value", [-1.0, nan, inf, True, "bad"])
def test_q0033_property_reference_rejects_invalid_value(value):
    with pytest.raises(ValueError):
        scaled(value, (0.8, 0.3), (0.8, 0.3), "area")


@pytest.mark.xfail(
    strict=True,
    reason="q0003 and q0033 require a positive reference property; the merged "
    "module accepts zero (it checks reference_value >= 0).",
)
def test_q0033_property_reference_rejects_zero():
    with pytest.raises(ValueError):
        scaled(0.0, (0.8, 0.3), (0.8, 0.3), "area")


@pytest.mark.parametrize("index,value", [(0, -1.0), (1, -1.0), (2, -0.1), (2, nan), (2, True)])
def test_q0033_buoyancy_rejects_invalid_input(index, value):
    values = [90.0, 70.0, 0.25]
    values[index] = value
    with pytest.raises(ValueError):
        required_displaced_mass(BuoyancyRequirementInput(*values))


def test_q0033_invalid_aggregate_and_basis():
    with pytest.raises(ValueError):
        equivalent_buoyancy_diameter(())
    with pytest.raises(ValueError):
        required_displaced_mass(BuoyancyRequirementInput(0.0, 0.0, 0.0))
    section = AnnularSection(0.8, 0.3)
    with pytest.raises(ValueError):
        scale_annular_property(PropertyScaleInput(30000.0, section, section, "other"))
    with pytest.raises(TypeError):
        PropertyScaleInput(30000.0, section, section)


def test_q0033_unrepresentable_calculations_raise():
    with pytest.raises(ValueError):
        required_displaced_mass(BuoyancyRequirementInput(1e308, 1e308, 0.25))
    with pytest.raises(ValueError):
        scaled(1.0, (1e100, 1e99), (1e100, 1e99), "second_moment")


def test_q0033_scaling_rejects_malformed_records():
    section = AnnularSection(0.8, 0.3)
    with pytest.raises(ValueError):
        scale_annular_property(PropertyScaleInput(70000.0, None, section, "area"))
    with pytest.raises(ValueError):
        scale_annular_property(PropertyScaleInput(70000.0, section, None, "area"))


def test_q0033_remaining_unrepresentable_results_raise():
    with pytest.raises(ValueError):
        eq_d((7.0, 1e200))
    with pytest.raises(ValueError):
        scaled(1e308, (0.8, 0.3), (1.6, 0.6), "area")
    with pytest.raises(ValueError):
        scaled(1e308, (0.8, 0.3), (1.6, 0.6), "second_moment")


def test_branch_hose_values_agree_with_each_other():
    """Where two branches compute the same quantity, the merged module gives one answer.

    Cross-branch identity: q0003's submerged mass and q0015/q0027's filled
    submerged mass are the same balance; q0015's annular ratio and q0027's
    flange ratio are the same I ratio.
    """
    assert isclose(
        mass(4.0, 800.0, 0.3, 0.5, 900.0, 1000.0).filled_submerged_mass_kg,
        800.0 + 900.0 * pi * 0.3**2 / 4 * 4.0 - 1000.0 * pi * 0.5**2 / 4 * 4.0,
        rel_tol=REL,
    )
    assert isclose(
        scaled(1.0, (1.0, 0.5), (2.0, 0.5), "second_moment"),
        moment_of_inertia(2.0, 0.5) / moment_of_inertia(1.0, 0.5),
        rel_tol=REL,
    )
