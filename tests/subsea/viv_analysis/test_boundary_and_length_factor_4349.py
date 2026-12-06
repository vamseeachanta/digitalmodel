"""Legacy boundary enums and copied default length factors (#4349 leftovers 6, 7)."""
from dataclasses import replace
import warnings

import pytest

from digitalmodel.subsea.viv_analysis import (
    BoundaryCondition, FrequencyCalculator, MaterialProperties, TubularMember,
)

# Pinned-pinned, dry, L = 10 m, OD 0.3 m, WT 0.02 m, E = 207 GPa, rho = 7850 kg/m3:
# f1 = (pi / L)**2 / (2 pi) * sqrt(EI / m) = 8.005498 Hz (hand-computed).
PINNED_DRY_HZ = 8.005498


@pytest.fixture
def steel():
    return MaterialProperties(youngs_modulus=207000.0, density=7850.0)


def _legacy_boundary():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        from digitalmodel.viv_analysis.models import BoundaryCondition as Legacy
    return Legacy


def test_frequency_accepts_legacy_enum(steel):
    legacy = _legacy_boundary()
    assert legacy is not BoundaryCondition
    member = TubularMember("p", 10.0, 0.3, 0.02, steel,
                           boundary_condition=legacy.PINNED_PINNED)
    result = FrequencyCalculator().calculate_natural_frequency(
        member, include_added_mass=False)
    assert result.frequency == pytest.approx(PINNED_DRY_HZ, abs=5e-5)


def test_legacy_tension_enum_uses_tension_path(steel):
    legacy = _legacy_boundary()
    member = TubularMember("r", 10.0, 0.3, 0.02, steel,
                           boundary_condition=legacy.TENSION_CONTROLLED)
    with pytest.raises(ValueError, match="top_tension"):
        FrequencyCalculator().calculate_natural_frequency(member)
    assert FrequencyCalculator().check_stability(member) is False


def test_replaced_default_cantilever_keeps_default_length(steel):
    member = TubularMember("c", 10.0, 0.3, 0.02, steel,
                           boundary_condition=BoundaryCondition.CANTILEVER)
    copy = replace(member)
    calc = FrequencyCalculator()
    assert copy.effective_length_factor == 2.0
    assert calc.calculate_natural_frequency(copy).frequency == pytest.approx(
        calc.calculate_natural_frequency(member).frequency, rel=1e-12)


def test_replaced_boundary_rederives_default_factor(steel):
    member = TubularMember("c", 10.0, 0.3, 0.02, steel,
                           boundary_condition=BoundaryCondition.CANTILEVER)
    pinned = replace(member, boundary_condition=BoundaryCondition.PINNED_PINNED)
    assert pinned.effective_length_factor == 1.0
    result = FrequencyCalculator().calculate_natural_frequency(
        pinned, include_added_mass=False)
    assert result.frequency == pytest.approx(PINNED_DRY_HZ, abs=5e-5)


def test_explicit_factor_survives_replace(steel):
    member = TubularMember("c", 10.0, 0.3, 0.02, steel,
                           boundary_condition=BoundaryCondition.CANTILEVER,
                           effective_length_factor=2.0)
    calc = FrequencyCalculator()
    default = TubularMember("d", 10.0, 0.3, 0.02, steel,
                            boundary_condition=BoundaryCondition.CANTILEVER)
    f_explicit = calc.calculate_natural_frequency(replace(member)).frequency
    f_default = calc.calculate_natural_frequency(default).frequency
    assert f_explicit == pytest.approx(f_default / 4.0, rel=1e-12)


def test_replace_with_factor_from_another_member(steel):
    pinned = TubularMember("p", 10.0, 0.3, 0.02, steel)
    cantilever = replace(pinned, boundary_condition=BoundaryCondition.CANTILEVER)
    scaled = replace(pinned, effective_length_factor=cantilever.effective_length_factor)

    assert scaled.effective_length_factor == 2.0
    result = FrequencyCalculator().calculate_natural_frequency(
        replace(scaled), include_added_mass=False,
    )
    assert result.frequency == pytest.approx(PINNED_DRY_HZ / 4, abs=5e-5)


def test_equal_cantilever_defaults_are_explicit_when_copied(steel):
    first = TubularMember("c", 10.0, 0.3, 0.02, steel, BoundaryCondition.CANTILEVER)
    second = replace(first)
    scaled = replace(second, effective_length_factor=first.effective_length_factor)

    calc = FrequencyCalculator()
    default_hz = calc.calculate_natural_frequency(second, include_added_mass=False).frequency
    scaled_hz = calc.calculate_natural_frequency(scaled, include_added_mass=False).frequency
    assert scaled_hz == pytest.approx(default_hz / 4, rel=1e-12)


def test_replace_keeps_factor_assigned_after_construction(steel):
    member = TubularMember("p", 10.0, 0.3, 0.02, steel)
    member.effective_length_factor = 2.0
    result = FrequencyCalculator().calculate_natural_frequency(
        replace(member), include_added_mass=False,
    )
    assert result.frequency == pytest.approx(PINNED_DRY_HZ / 4, abs=5e-5)


@pytest.mark.parametrize("boundary", ["pinned-pinned", "tension-controlled"])
def test_frequency_rejects_raw_boundary_strings(steel, boundary):
    member = TubularMember("p", 10.0, 0.3, 0.02, steel,
                           boundary_condition=boundary, top_tension=1e6)
    with pytest.raises(ValueError, match="Unsupported boundary condition"):
        FrequencyCalculator().calculate_natural_frequency(member, include_added_mass=False)
