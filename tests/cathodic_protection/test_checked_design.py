# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Ledger and output checks for the single-zone CP screening (#689).

Synthetic inputs from examples/cathodic_protection/synthetic_design.yml.
Hand calculation: 120 m2 * 0.05 A/m2 * 0.2 = 1.2 A;
1.2 A * 10 years * 8,760 h/year = 105,120 Ah;
105,120 Ah / (1,500 Ah/kg * 0.8) = 87.6 kg.
"""

from __future__ import annotations

import copy
import datetime
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.cathodic_protection.checked_design import (
    checked_design_from_yaml,
    design_assumptions,
    sanity_check_design,
)
from digitalmodel.cathodic_protection.design_spec import design_from_yaml

EXAMPLE = (
    Path(__file__).resolve().parents[2] / "examples/cathodic_protection/synthetic_design.yml"
)


@pytest.fixture
def result():
    return design_from_yaml(str(EXAMPLE))


def test_checked_run_reports_hand_values_ledger_and_checks():
    out = checked_design_from_yaml(EXAMPLE)
    assert out["current_demand_A"] == pytest.approx(1.2)
    assert out["required_charge_Ah"] == pytest.approx(105120.0)
    assert out["required_anode_mass_kg"] == pytest.approx(87.6)
    records = out["assumption_ledger"]["records"]
    assert [(r["field"], r["value"], r["source"]) for r in records] == [
        ("hours_per_year", 8760.0, "assumed_default")
    ]
    assert [c["passed"] for c in out["sanity_checks"]] == [True, True, True]
    expected = [c["expected"] for c in out["sanity_checks"]]
    assert expected == pytest.approx([1.2, 105120.0, 87.6])


def test_ledger_holds_only_the_design_year_convention():
    ledger = design_assumptions()
    assert len(ledger) == 1
    assert ledger.records[0].field == "hours_per_year"
    assert ledger.records[0].value == 365 * 24


@pytest.mark.parametrize(
    ("key", "index"),
    [("current_demand_A", 0), ("required_charge_Ah", 1), ("required_anode_mass_kg", 2)],
)
def test_tampered_output_fails_its_check(result, key, index):
    result[key] *= 1.01
    checks = sanity_check_design(result)
    assert checks[index]["passed"] is False


def test_checked_run_refuses_a_failing_check(monkeypatch):
    import digitalmodel.cathodic_protection.checked_design as module

    real = module.calculate_design

    def wrong(spec):
        out = real(spec)
        out["required_anode_mass_kg"] = 80.0
        return out

    monkeypatch.setattr(module, "calculate_design", wrong)
    with pytest.raises(ValueError, match="mass = charge"):
        checked_design_from_yaml(EXAMPLE)


@pytest.mark.parametrize(
    "bad",
    [
        True,
        np.bool_(True),
        None,
        "1.2",
        1 + 2j,
        datetime.timedelta(1),
        datetime.datetime(2026, 1, 1),
        np.ma.masked,
    ],
)
@pytest.mark.parametrize("key", ["area_m2", "utilisation", "current_demand_A"])
def test_non_real_values_refused_everywhere(result, key, bad):
    target = result if key in result else result["input_basis"]
    target[key] = bad
    with pytest.raises(TypeError):
        sanity_check_design(result)


@pytest.mark.parametrize(
    ("key", "bad"),
    [
        ("area_m2", float("nan")),
        ("area_m2", 0.0),
        ("current_density_A_m2", -0.05),
        ("coating_fraction", 1.5),
        ("design_life_years", float("inf")),
        ("electrochemical_capacity_Ah_kg", 0.0),
        ("utilisation", 0.0),
        ("current_demand_A", -1.0),
        ("required_charge_Ah", float("nan")),
    ],
)
def test_out_of_domain_values_refused(result, key, bad):
    target = result if key in result else result["input_basis"]
    target[key] = bad
    with pytest.raises(ValueError):
        sanity_check_design(result)


@pytest.mark.parametrize("key", ["area_m2", "required_anode_mass_kg"])
def test_missing_field_refused(result, key):
    target = result if key in result else result["input_basis"]
    del target[key]
    with pytest.raises(ValueError, match=key):
        sanity_check_design(result)


def test_numpy_scalars_accepted(result):
    numpy_result = copy.deepcopy(result)
    numpy_result["input_basis"]["area_m2"] = np.int32(120)
    numpy_result["current_demand_A"] = np.float32(1.2)
    checks = sanity_check_design(numpy_result)
    assert checks[0]["expected"] == pytest.approx(1.2)
    assert all(isinstance(c["reported"], float) for c in checks)
