"""Independent regressions for audit items 18, 19 and 20, using synthetic inputs."""

from copy import deepcopy
from dataclasses import replace
import math

import pandas as pd
import pytest
from scipy.optimize import brentq

from digitalmodel.subsea.viv_analysis import (
    BoundaryCondition, CurrentProfile, CurrentProfileType, FluidProperties,
    FrequencyCalculator, MaterialProperties, TubularMember,
)
from digitalmodel.subsea.viv_analysis.viv_tubular_members import VIVTubularMembers


def _frame():
    return pd.DataFrame(columns=[
        "span_length", "boundary_condition", "internal_fluid",
        "mode 1", "mode 2", "mode 3",
    ])


def _free_modes(**changes):
    args = dict(E=30e6, I=300.0, mass_without_internal_fluid=6.0,
                mass_with_internal_fluid=9.0, natural_frequencies_df=_frame(),
                span_length=720.0)
    args.update(changes)
    VIVTubularMembers().get_free_free_modes(**args)
    return args["natural_frequencies_df"]


def test_free_free_elastic_modes_match_boundary_determinant():
    # EI*y''''=mu*omega**2*y, y''=y'''=0 at both ends gives
    # cosh(beta)*cos(beta)=1. Solve independently of production bisection.
    roots = [brentq(lambda b: math.cosh(b) * math.cos(b) - 1,
                    n * math.pi, (n + 1) * math.pi) for n in (1, 2, 3)]
    result = _free_modes()
    assert list(result["internal_fluid"]) == ["empty", "flooded"]
    for row, weight in zip(result.itertuples(index=False, name=None), (6.0, 9.0)):
        expected = [b**2 / (2 * math.pi * 720**2)
                    * math.sqrt(30e6 * 300.0 * 386.4 / weight) for b in roots]
        assert row[3:] == pytest.approx(expected, rel=1e-12)
        assert [f / row[3] for f in row[3:]] == pytest.approx(
            [(b / roots[0])**2 for b in roots], rel=1e-12)
    assert result.loc[1, "mode 3"] / result.loc[0, "mode 3"] == pytest.approx(
        math.sqrt(6 / 9))


@pytest.mark.parametrize("name", ["E", "I", "mass_without_internal_fluid",
                                  "mass_with_internal_fluid", "span_length"])
@pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf, -math.inf, "", []])
def test_free_free_rejects_invalid_scalars_without_partial_rows(name, value):
    frame = _frame()
    with pytest.raises(ValueError, match=name):
        _free_modes(natural_frequencies_df=frame, **{name: value})
    assert frame.empty


def test_free_free_appends_to_existing_frame_and_length_scaling():
    frame = _free_modes()
    first = frame.copy(deep=True)
    _free_modes(natural_frequencies_df=frame, span_length=1440.0)
    pd.testing.assert_frame_equal(frame.iloc[:2], first)
    assert frame.loc[2, "mode 3"] == pytest.approx(frame.loc[0, "mode 3"] / 4)


@pytest.mark.parametrize("changes", [dict(E=1e308, I=1e308),
                                    dict(span_length=1e-300),
                                    dict(mass_with_internal_fluid=1e-320)])
def test_free_free_rejects_unrepresentable_frequency_without_partial_rows(changes):
    frame = _frame()
    with pytest.raises(ValueError, match="frequency"):
        _free_modes(natural_frequencies_df=frame, **changes)
    assert frame.empty


def _member(**changes):
    args = dict(name="original", length=20.0, outer_diameter=0.30,
                wall_thickness=0.015,
                material=MaterialProperties(youngs_modulus=200_000, density=7850),
                boundary_condition=BoundaryCondition.CANTILEVER)
    args.update(changes)
    return TubularMember(**args)


@pytest.mark.parametrize("factor", [None, 1.0, 2.0])
@pytest.mark.parametrize("wet", [False, True])
def test_member_replace_preserves_frequency_and_physical_span(factor, wet):
    member = _member(effective_length_factor=factor)
    copied = replace(member, name="renamed")
    calculator = FrequencyCalculator(FluidProperties(density=1000, added_mass_coefficient=1))
    before = calculator.calculate_natural_frequency(member, include_added_mass=wet)
    after = calculator.calculate_natural_frequency(copied, include_added_mass=wet)
    assert copied.length == member.length == 20.0
    assert after.frequency == pytest.approx(before.frequency, rel=1e-14)
    assert after.wavelength == before.wavelength
    # Annulus integrals give I/A=(D**2+d**2)/16; f=beta**2/(2*pi*L**2)*sqrt(EI/mu).
    # The repository's cantilever table has three decimal places. Propagate
    # half a last-place root error through f proportional to beta**2.
    beta = brentq(lambda b: math.cosh(b) * math.cos(b) + 1, math.pi / 2, math.pi)
    area = math.pi * (0.30**2 - 0.27**2) / 4
    inertia = math.pi * (0.30**4 - 0.27**4) / 64
    mass = area * 7850 + (1000 * math.pi * 0.30**2 / 4 if wet else 0)
    length = 20 * (factor if factor is not None else 1)
    expected = beta**2 / (2 * math.pi * length**2) * math.sqrt(200e9 * inertia / mass)
    relative_root_error = 0.0005 / beta
    assert after.frequency == pytest.approx(
        expected, rel=2 * relative_root_error + relative_root_error**2)


def test_member_replace_explicit_override_and_boundary_change():
    member = _member()
    calculator = FrequencyCalculator()
    base = calculator.calculate_natural_frequency(member, include_added_mass=False)
    explicit = replace(member, effective_length_factor=2.0)
    adjusted = calculator.calculate_natural_frequency(explicit, include_added_mass=False)
    assert adjusted.frequency == pytest.approx(base.frequency / 4)
    assert calculator.calculate_natural_frequency(
        replace(explicit, name="explicit-copy"), include_added_mass=False,
    ).frequency == adjusted.frequency
    restored = replace(explicit, effective_length_factor=None)
    assert calculator.calculate_natural_frequency(restored, include_added_mass=False).frequency == base.frequency
    pinned = replace(member, boundary_condition=BoundaryCondition.PINNED_PINNED)
    assert pinned.effective_length_factor == 1.0
    assert member.effective_length_factor == 2.0  # retain the public reporting convention
    assert calculator.calculate_natural_frequency(deepcopy(member), include_added_mass=False).frequency == base.frequency


@pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf, -math.inf, "", []])
def test_member_rejects_invalid_explicit_factor(value):
    with pytest.raises(ValueError, match="effective_length_factor"):
        _member(effective_length_factor=value)


@pytest.mark.parametrize("boundary", [BoundaryCondition.CANTILEVER, BoundaryCondition.PINNED_PINNED,
                                       BoundaryCondition.TENSION_CONTROLLED])
@pytest.mark.parametrize("mode", [1, 6])
def test_frequency_mode_boundaries_survive_replace(boundary, mode):
    member = _member(boundary_condition=boundary, top_tension=1e6)
    calculator = FrequencyCalculator()
    before = calculator.calculate_natural_frequency(member, mode=mode)
    after = calculator.calculate_natural_frequency(replace(member, name="copy"), mode=mode)
    assert after.frequency == before.frequency


def _power(**changes):
    args = dict(profile_type=CurrentProfileType.POWER_LAW, surface_velocity=1.0,
                reference_depth=0.25, power_exponent=0.143)
    args.update(changes)
    return CurrentProfile(**args)


@pytest.mark.parametrize("reference", [0.001, 0.25, 1.0, 4.0])
def test_power_law_honors_positive_reference_depth(reference):
    profile = _power(reference_depth=reference)
    # U(z_ref)=U_ref*(z_ref/z_ref)**p=U_ref, independent of p.
    assert profile.velocity_at_depth(reference) == pytest.approx(1.0, rel=1e-14)
    assert profile.velocity_at_depth(2 * reference) == pytest.approx(2**0.143)


@pytest.mark.parametrize("exponent", [0.143, 0.0, -1.0])
def test_power_law_zero_depth_preserves_surface_velocity(exponent):
    profile = _power(surface_velocity=2.5, power_exponent=exponent)
    assert profile.velocity_at_depth(0.0) == profile.surface_velocity == 2.5


def test_power_law_zero_reference_retains_one_metre_default():
    profile = _power(reference_depth=0.0)
    assert profile.velocity_at_depth(1.0) == 1.0
    assert profile.velocity_at_depth(0.25) == pytest.approx(0.25**0.143)
    assert _power(surface_velocity=0).velocity_at_depth(0.25) == 0.0


@pytest.mark.parametrize("name,value", [
    (name, value)
    for name in ("depth", "reference_depth", "surface_velocity", "power_exponent")
    for value in (-1.0, math.nan, math.inf, -math.inf, "", [])
    if not (name == "power_exponent" and value == -1.0)
])
def test_power_law_rejects_invalid_arguments(name, value):
    changes = {} if name == "depth" else {name: value}
    depth = value if name == "depth" else 0.25
    with pytest.raises(ValueError, match=name):
        _power(**changes).velocity_at_depth(depth)


def test_power_law_negative_exponent_at_positive_depth():
    profile = _power(power_exponent=-1.0)
    assert profile.velocity_at_depth(0.25) == 1.0
    assert profile.velocity_at_depth(0.5) == 0.5


def test_power_law_rejects_nonfinite_result():
    with pytest.raises(ValueError, match="velocity"):
        _power(surface_velocity=1e308, power_exponent=2).velocity_at_depth(1.0)


def test_other_current_profiles_keep_existing_values():
    assert CurrentProfile(CurrentProfileType.UNIFORM, 2).velocity_at_depth(0) == 2
    assert CurrentProfile(CurrentProfileType.LINEAR, 2, velocity_gradient=-0.1).velocity_at_depth(5) == 1.5
    assert CurrentProfile(CurrentProfileType.CUSTOM, 0, depths=[0, 2], velocities=[1, 3]).velocity_at_depth(1) == 2
