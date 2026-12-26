# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Installed-mass comparison of the ICCP and SACP alternatives (#1726).

All masses are synthetic test assumptions, not equipment or anode data.
Expected differences are hand arithmetic written beside each assertion.
"""

from copy import deepcopy

import pytest
from pydantic import ValidationError

from digitalmodel.cathodic_protection.cp_comparison import (
    ComparisonInput,
    ComparisonResult,
    compare_systems,
)

BASE = {
    "design_life_years": 1,
    "discount_rate": 0.1,
    "provenance": "Synthetic common financial basis; no escalation or salvage.",
    "iccp": {
        "currency": "USD",
        "initial_cost": 1000,
        "annual_costs": [{"year": 1, "operating_cost": 110, "replacement_cost": 0}],
        "provenance": "Synthetic sized ICCP and assumed cost schedule.",
    },
    "sacp": {
        "currency": "USD",
        "initial_cost": 1200,
        "annual_costs": [{"year": 1, "operating_cost": 22, "replacement_cost": 0}],
        "provenance": "Synthetic sized SACP and assumed cost schedule.",
    },
}


@pytest.fixture
def inputs():
    data = deepcopy(BASE)
    data["iccp"].update(installed_mass_kg=4200.0, mass_provenance="Synthetic ICCP mass.")
    data["sacp"].update(installed_mass_kg=31500.0, mass_provenance="Synthetic anode mass.")
    return data


def test_mass_difference_sign_and_value(inputs):
    result = compare_systems(ComparisonInput.model_validate(inputs))
    assert result.mass.status == "EVALUATED"
    assert result.mass.iccp_installed_mass_kg == 4200.0
    assert result.mass.sacp_installed_mass_kg == 31500.0
    # 4200 - 31500 = -27300 kg: the ICCP alternative is 27.3 t lighter.
    assert result.mass.difference_iccp_minus_sacp_kg == pytest.approx(-27300.0)
    assert result.mass.reason is None


def test_heavier_iccp_gives_positive_difference(inputs):
    inputs["iccp"]["installed_mass_kg"] = 5000.0
    inputs["sacp"]["installed_mass_kg"] = 1250.5
    result = compare_systems(ComparisonInput.model_validate(inputs))
    # 5000 - 1250.5 = 3749.5 kg
    assert result.mass.difference_iccp_minus_sacp_kg == pytest.approx(3749.5)


def test_mass_does_not_change_costs(inputs):
    with_mass = compare_systems(ComparisonInput.model_validate(inputs))
    without_mass = compare_systems(ComparisonInput.model_validate(deepcopy(BASE)))
    assert with_mass.iccp == without_mass.iccp
    assert with_mass.sacp == without_mass.sacp
    assert (
        with_mass.npv_difference_iccp_minus_sacp
        == without_mass.npv_difference_iccp_minus_sacp
    )


@pytest.mark.parametrize("missing, named", [
    (("iccp",), "ICCP"),
    (("sacp",), "SACP"),
    (("iccp", "sacp"), "ICCP and SACP"),
])
def test_missing_mass_is_not_established(inputs, missing, named):
    for system in missing:
        del inputs[system]["installed_mass_kg"]
        del inputs[system]["mass_provenance"]
    result = compare_systems(ComparisonInput.model_validate(inputs))
    assert result.mass.status == "NOT_ESTABLISHED"
    assert result.mass.difference_iccp_minus_sacp_kg is None
    assert result.mass.reason == f"installed mass not supplied for {named}"


@pytest.mark.parametrize("field", ["installed_mass_kg", "mass_provenance"])
def test_mass_and_basis_must_be_paired(inputs, field):
    del inputs["sacp"][field]
    with pytest.raises(ValidationError, match="supplied together"):
        ComparisonInput.model_validate(inputs)


@pytest.mark.parametrize("value", [0, -1.0, float("nan"), float("inf"), "100", True])
def test_invalid_mass_rejected(inputs, value):
    inputs["iccp"]["installed_mass_kg"] = value
    with pytest.raises(ValidationError):
        ComparisonInput.model_validate(inputs)


def test_blank_mass_provenance_rejected(inputs):
    inputs["sacp"]["mass_provenance"] = "  "
    with pytest.raises(ValidationError):
        ComparisonInput.model_validate(inputs)


def test_mass_result_json_round_trip(inputs):
    result = compare_systems(ComparisonInput.model_validate(inputs))
    assert ComparisonResult.model_validate_json(result.model_dump_json()) == result
