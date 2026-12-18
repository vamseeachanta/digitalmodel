"""Pinned beam bending ranges (MPa) and matched Miner exposures for audit 4274."""
from dataclasses import replace
import math

import pytest

from digitalmodel.subsea.viv_analysis import (
    BoundaryCondition, FrequencyCalculator, MaterialProperties, TubularMember, VIVFatigueCalculator,
)


@pytest.fixture
def member():
    return TubularMember(
        name="audit span", length=10.0, outer_diameter=0.5, wall_thickness=0.025,
        material=MaterialProperties(youngs_modulus=200_000.0, density=7850.0),
    )


@pytest.fixture
def calc():
    return VIVFatigueCalculator()


def test_dimensional_displacement(calc, member):
    assert calc.calculate_stress_range(viv_amplitude=0.1, member=member) == pytest.approx(986.96, abs=0.005)


@pytest.mark.parametrize("factor,mode,wavelength_m,stress_mpa", [
    (0.5, 2, 5.0, 78.95683521),
    (1.0, 1, 20.0, 4.93480220),
])
def test_pinned_modal_length(calc, member, factor, mode, wavelength_m, stress_mpa):
    # Wavelength = 2L/n. With A = 0.0005 m, the crown range is 50(n*pi/L)^2 MPa.
    span = replace(member, effective_length_factor=factor)
    frequency = FrequencyCalculator().calculate_natural_frequency(span, mode=mode)
    assert frequency.wavelength == pytest.approx(wavelength_m)
    stress = calc.calculate_stress_range(member=span, mode=mode, viv_amplitude=0.0005)
    assert stress == pytest.approx(stress_mpa, abs=1e-8)


def test_pinned_boundary_from_legacy_models(calc, member):
    from digitalmodel.viv_analysis.models import BoundaryCondition as LegacyBoundary

    span = replace(member, boundary_condition=LegacyBoundary.PINNED_PINNED)
    stress = calc.calculate_stress_range(member=span, viv_amplitude=0.0005)
    assert stress == pytest.approx(4.93480220, abs=1e-8)


def test_wrapper_converts_five_diameters(calc, member):
    result = calc.analyze_viv_fatigue(member, 5.0, 0.5, 1.0)
    assert result.stress_range == pytest.approx(24674.01, abs=0.005)


@pytest.mark.parametrize("units,value,expected", [
    ("viv_amplitude", 0.0, 0.0), ("viv_amplitude_ratio", 0.0, 0.0),
    ("viv_amplitude_ratio", 0.1, 493.48), ("viv_amplitude", 5.0, 49348.02),
])
def test_amplitude_units(calc, member, units, value, expected):
    stress = calc.calculate_stress_range(member=member, **{units: value})
    assert stress == pytest.approx(expected, abs=0.005)


@pytest.mark.parametrize("inputs", [{}, {"viv_amplitude": 0.0, "viv_amplitude_ratio": 0.0}],
                         ids=["neither", "both"])
def test_requires_one_amplitude(calc, member, inputs):
    with pytest.raises(ValueError, match="amplitude"):
        calc.calculate_stress_range(member=member, **inputs)


@pytest.mark.parametrize("units", ["viv_amplitude", "viv_amplitude_ratio"])
@pytest.mark.parametrize("value", [-0.1, math.nan, math.inf])
def test_invalid_amplitude(calc, member, units, value):
    with pytest.raises(ValueError, match="amplitude"):
        calc.calculate_stress_range(member=member, **{units: value})


@pytest.mark.parametrize("mode,expected", [(1, 493.48), (2, 1973.92)])
def test_wrapper_uses_responding_mode(calc, member, mode, expected):
    # A/D = 0.1 gives A = 0.05 m. Hold frequency fixed to isolate curvature.
    result = calc.analyze_viv_fatigue(member, 0.1, 0.5, 1.0, mode=mode)
    assert result.stress_range == pytest.approx(expected, abs=0.005)


@pytest.mark.parametrize("mode", [0, 1.5, True])
def test_invalid_mode(calc, member, mode):
    with pytest.raises(ValueError, match="mode"):
        calc.calculate_stress_range(viv_amplitude=0.05, member=member, mode=mode)


def test_non_pinned_span(calc, member):
    cantilever = replace(member, boundary_condition=BoundaryCondition.CANTILEVER)
    with pytest.raises(ValueError, match="pinned"):
        calc.calculate_stress_range(viv_amplitude=0.05, member=cantilever)


def test_fixed_span_rejected(calc, member):
    fixed = replace(member, boundary_condition=BoundaryCondition.FIXED_FIXED)
    with pytest.raises(ValueError, match="pinned"):
        calc.calculate_stress_range(viv_amplitude=0.05, member=fixed)


@pytest.mark.parametrize("factor", [None, 0.5])
def test_tension_controlled_string_mode(calc, member, factor):
    # Taut-string modes are sin(n*pi*x/L) on the physical 10 m length; the string
    # frequency model ignores the length factor. A = 0.05 m, E = 200 GPa, c = 0.25 m:
    # 2 * 200e9 * 0.25 * 0.05 * (pi/10)^2 / 1e6 = 493.48 MPa (same as the pinned beam).
    riser = replace(member, boundary_condition=BoundaryCondition.TENSION_CONTROLLED,
                    top_tension=1e6, effective_length_factor=factor)
    assert FrequencyCalculator().calculate_natural_frequency(riser).wavelength == pytest.approx(20.0)
    assert calc.calculate_stress_range(viv_amplitude=0.05, member=riser) == pytest.approx(493.48, abs=0.005)
    result = calc.analyze_viv_fatigue(riser, 0.1, 0.5, 1.0)
    assert result.stress_range == pytest.approx(493.48, abs=0.005)


@pytest.mark.parametrize("location,expected", [("crown", 493.48), ("springline", 0.0)])
def test_planar_section_stress(calc, member, location, expected):
    stress = calc.calculate_stress_range(viv_amplitude=0.05, member=member, location=location)
    assert stress == pytest.approx(expected, abs=0.005)


def test_unknown_location(calc, member):
    with pytest.raises(ValueError, match="location"):
        calc.calculate_stress_range(viv_amplitude=0.05, member=member, location="unknown")


@pytest.mark.parametrize("frequencies,durations", [
    ([0.5], []), ([0.5], [1.0, 2.0]), ([], [1.0]),
], ids=["missing-duration", "extra-duration", "missing-frequency"])
def test_miner_requires_matched_exposures(calc, frequencies, durations):
    with pytest.raises(ValueError, match="equal length"):
        calc.cumulative_damage([100.0], frequencies, durations)


def test_matched_miner_exposures(calc):
    # Split the verified 86400 s, 100 MPa, 0.5 Hz case into two exposures.
    damage = calc.cumulative_damage([100.0, 100.0], [0.5, 0.5], [3600.0, 82800.0])
    assert damage == pytest.approx(0.029613091382755, rel=1e-9)
    assert calc.cumulative_damage([], [], []) == 0.0


# Review follow-up (#4384): a legacy positional A/D must not be read as metres.
@pytest.fixture
def wide(member):
    return replace(member, outer_diameter=1.2)


def test_ratio_on_wide_member(calc, wide):
    # A/D = 0.5 on D = 1.2 m is 0.6 m: E * D * A * (pi / L)^2 = 14,212.2 MPa.
    stress = calc.calculate_stress_range(member=wide, viv_amplitude_ratio=0.5)
    assert stress == pytest.approx(14_212.2, abs=0.05)
    assert calc.calculate_stress_range(member=wide, viv_amplitude=0.6) == pytest.approx(stress)


@pytest.mark.parametrize("shape", ["amplitude_only", "amplitude_member", "amplitude_member_location"])
def test_positional_amplitude_rejected(calc, wide, shape):
    # A legacy call passing A/D positionally would give 11,843.5 MPa (0.5 m), 16.7 % low.
    with pytest.raises(TypeError, match="keyword"):
        if shape == "amplitude_only":
            calc.calculate_stress_range(0.5, member=wide)
        elif shape == "amplitude_member":
            calc.calculate_stress_range(0.5, wide)
        else:
            calc.calculate_stress_range(0.5, wide, "crown")
