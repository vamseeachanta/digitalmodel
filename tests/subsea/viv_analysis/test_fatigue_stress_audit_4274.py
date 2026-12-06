"""Pinned beam bending ranges (MPa) and matched Miner exposures for audit 4274."""
from dataclasses import replace
import math

import pytest

from digitalmodel.subsea.viv_analysis import (
    BoundaryCondition, FrequencyCalculator, MaterialProperties, TubularMember,
    VIVFatigueCalculator,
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


def test_crown_range_matches_modal_wavelength(calc, member):
    span = replace(member, effective_length_factor=0.5)
    wave = FrequencyCalculator().calculate_natural_frequency(span, mode=2)
    assert wave.wavelength == pytest.approx(5.0)
    # Full range in MPa = E * D * A * (2*pi / wavelength)**2.
    expected = 200_000 * 0.5 * 0.0005 * (2 * math.pi / wave.wavelength)**2
    result = calc.analyze_viv_fatigue(span, 0.001, wave.frequency, 1.0, mode=2)
    assert result.stress_range == pytest.approx(expected)


@pytest.mark.parametrize("factor", [0.0, -0.5, math.inf, math.nan])
def test_invalid_effective_length_factor(calc, member, factor):
    span = replace(member, effective_length_factor=factor)
    with pytest.raises(ValueError, match="length factor"):
        calc.calculate_stress_range(viv_amplitude=0.0005, member=span)


def test_default_support_from_public_models():
    from digitalmodel.viv_analysis import VIVFatigueCalculator
    from digitalmodel.viv_analysis.models import BoundaryCondition, TubularMember

    span = TubularMember("span", 10.0, 0.5, 0.025, MaterialProperties(200_000, 7850))
    calc = VIVFatigueCalculator()
    stress = calc.calculate_stress_range(member=span, viv_amplitude=0.0005)
    assert stress == pytest.approx(0.5 * math.pi**2)
    cantilever = replace(span, boundary_condition=BoundaryCondition.CANTILEVER)
    with pytest.raises(ValueError, match="pinned"):
        calc.calculate_stress_range(member=cantilever, viv_amplitude=0.0005)


@pytest.mark.parametrize("mode", [0, 1.5, True])
def test_invalid_mode(calc, member, mode):
    with pytest.raises(ValueError, match="mode"):
        calc.calculate_stress_range(viv_amplitude=0.05, member=member, mode=mode)


def test_non_pinned_span(calc, member):
    cantilever = replace(member, boundary_condition=BoundaryCondition.CANTILEVER)
    with pytest.raises(ValueError, match="pinned"):
        calc.calculate_stress_range(viv_amplitude=0.05, member=cantilever)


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
