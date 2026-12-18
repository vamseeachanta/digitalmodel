# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""B401 named-family final geometry, audit 4276 item 12."""

import math

import pytest
from pydantic import ValidationError

from digitalmodel.cathodic_protection.b401_anode_families import (
    AnodeFamily,
    FamilyDemand,
    design_anode_family,
)


def _family(**overrides):
    inputs = {
        "name": "standoff",
        "individual_mass_kg": 55.0,
        "density_kg_m3": 2750.0,
        "length_m": 1.0,
        "final_length_m": 0.8,
        "utilization_factor": 0.80,
        "electrolyte_resistivity_ohm_m": 0.30,
    }
    return AnodeFamily.model_validate(inputs | overrides)


def _design(**overrides):
    return design_anode_family(
        _family(**overrides), FamilyDemand(initial=1, mean=1, final=1), 20, "2021"
    )


def test_shortened_cylinder_retains_eleven_kg():
    radius = _design()["equivalent_radius_final_m"]
    assert radius == pytest.approx(0.0398942, abs=5e-8)
    assert math.pi * radius**2 * 0.8 * 2750.0 == pytest.approx(11.0)


def test_shortened_standoff_final_resistance():
    radius = math.sqrt(11.0 / (math.pi * 2750.0 * 0.8))
    expected = 0.30 / (2 * math.pi * 0.8) * (math.log(4 * 0.8 / radius) - 1)
    assert _design()["resistance_final_ohm"] == pytest.approx(expected)


def test_shortened_cylinder_with_explicit_fresh_radius():
    result = _design(radius_m=0.2)
    assert result["equivalent_radius_initial_m"] == pytest.approx(0.2)
    # The explicit fresh cross-section sets the reference volume.
    final_radius = result["equivalent_radius_final_m"]
    assert math.pi * final_radius**2 * 0.8 == pytest.approx(
        math.pi * 0.2**2 * 1.0 * (1 - 0.80)
    )


def test_consistent_explicit_radius_retains_eleven_kg():
    fresh_length_m = 2.0
    density_kg_m3 = 2750.0
    fresh_radius = math.sqrt(55.0 / (math.pi * fresh_length_m * density_kg_m3))
    result = _design(radius_m=fresh_radius, length_m=fresh_length_m)
    final_radius = result["equivalent_radius_final_m"]
    remaining_kg = math.pi * final_radius**2 * 0.8 * density_kg_m3
    assert remaining_kg == pytest.approx(11.0)


@pytest.mark.parametrize("final_length", [None, 1.0], ids=["omitted", "equal"])
def test_constant_length_retains_eleven_kg(final_length):
    expected = math.sqrt(11.0 / (math.pi * 2750.0 * 1.0))
    assert _design(final_length_m=final_length)["equivalent_radius_final_m"] == (
        pytest.approx(expected)
    )


@pytest.mark.parametrize("final_length", [0.0, -1.0, 2.0], ids=["zero", "negative", "longer"])
def test_invalid_final_length_is_rejected(final_length):
    with pytest.raises(ValidationError, match="final.*length"):
        _family(final_length_m=final_length)


def test_zero_utilization_is_rejected():
    with pytest.raises(ValidationError, match="utilization_factor"):
        _family(utilization_factor=0.0)


def test_near_full_utilization_conserves_remaining_mass():
    utilization = math.nextafter(1.0, 0.0)
    radius = _design(utilization_factor=utilization)["equivalent_radius_final_m"]
    assert math.pi * radius**2 * 0.8 * 2750.0 == pytest.approx(
        55.0 * (1 - utilization), rel=1e-12, abs=0.0
    )


def test_full_utilization_preserves_mass_based_fresh_radius_fallback():
    result = _design(utilization_factor=1.0)
    assert result["equivalent_radius_final_m"] == result["equivalent_radius_initial_m"]
