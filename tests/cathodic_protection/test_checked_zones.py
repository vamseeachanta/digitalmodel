# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Ledger and output checks for the multi-zone CP screening (#689).

Synthetic inputs from examples/cathodic_protection/synthetic_multi_zone.yml.
Hand calculation: zone_a 120 m2 gives 1.2 A, 105,120 Ah, 87.6 kg; zone_b 240 m2
gives twice that, 2.4 A, 210,240 Ah, 175.2 kg; totals 3.6 A, 315,360 Ah, 262.8 kg.
"""

from __future__ import annotations

import copy
import datetime
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.cathodic_protection.checked_design import (
    checked_design_zones_from_yaml,
    design_assumptions,
    sanity_check_zones,
)
from digitalmodel.cathodic_protection.multi_zone_design_spec import design_zones_from_yaml

EXAMPLE = (
    Path(__file__).resolve().parents[2] / "examples/cathodic_protection/synthetic_multi_zone.yml"
)


@pytest.fixture
def result():
    return design_zones_from_yaml(EXAMPLE)


def test_checked_zones_report_hand_values_ledger_and_checks():
    out = checked_design_zones_from_yaml(EXAMPLE)
    assert out["totals"]["current_demand_A"] == pytest.approx(3.6)
    assert out["totals"]["required_charge_Ah"] == pytest.approx(315360.0)
    assert out["totals"]["required_anode_mass_kg"] == pytest.approx(262.8)
    assert out["assumption_ledger"] == design_assumptions().to_dict()
    checks = out["sanity_checks"]
    assert len(checks) == 9 and all(c["passed"] for c in checks)
    assert [c["check"].split(":")[0] for c in checks] == ["zone_a"] * 3 + ["zone_b"] * 3 + [
        "totals"
    ] * 3
    assert [c["expected"] for c in checks[-3:]] == pytest.approx([3.6, 315360.0, 262.8])
    assert [c["expected"] for c in checks[3:6]] == pytest.approx([2.4, 210240.0, 175.2])


@pytest.mark.parametrize(
    ("key", "index"),
    [("current_demand_A", 0), ("required_charge_Ah", 1), ("required_anode_mass_kg", 2)],
)
def test_tampered_zone_fails_its_check(result, key, index):
    result["zones"][1][key] *= 1.01
    checks = sanity_check_zones(result)
    assert checks[3 + index]["passed"] is False
    assert checks[3 + index]["check"].startswith("zone_b:")


@pytest.mark.parametrize(
    ("key", "index"),
    [("current_demand_A", 6), ("required_charge_Ah", 7), ("required_anode_mass_kg", 8)],
)
def test_tampered_total_fails_its_check(result, key, index):
    result["totals"][key] *= 1.01
    checks = sanity_check_zones(result)
    assert checks[index]["passed"] is False
    assert all(c["passed"] for c in checks[:6])


def test_checked_zones_refuse_a_failing_check(monkeypatch):
    import digitalmodel.cathodic_protection.checked_design as module

    real = module.design_zones_from_yaml

    def wrong(path):
        out = real(path)
        out["totals"]["required_anode_mass_kg"] = 250.0
        return out

    monkeypatch.setattr(module, "design_zones_from_yaml", wrong)
    with pytest.raises(ValueError, match="totals: mass"):
        checked_design_zones_from_yaml(EXAMPLE)


@pytest.mark.parametrize(
    "bad",
    [
        True,
        np.bool_(True),
        None,
        "3.6",
        1 + 2j,
        datetime.timedelta(1),
        datetime.datetime(2026, 1, 1),
        np.ma.masked,
    ],
)
def test_non_real_total_refused(result, bad):
    result["totals"]["current_demand_A"] = bad
    with pytest.raises(TypeError):
        sanity_check_zones(result)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -1.0])
def test_out_of_domain_total_refused(result, bad):
    result["totals"]["required_charge_Ah"] = bad
    with pytest.raises(ValueError):
        sanity_check_zones(result)


def test_bad_zone_value_refused(result):
    result["zones"][0]["input_basis"]["area_m2"] = float("nan")
    with pytest.raises(ValueError):
        sanity_check_zones(result)


@pytest.mark.parametrize("bad", [True, None, 3, "", "  ", np.str_("")])
def test_bad_zone_name_refused(result, bad):
    result["zones"][0]["name"] = bad
    with pytest.raises((TypeError, ValueError)):
        sanity_check_zones(result)


@pytest.mark.parametrize("key", ["zones", "totals"])
def test_missing_container_refused(result, key):
    del result[key]
    with pytest.raises(ValueError, match=key):
        sanity_check_zones(result)


def test_missing_total_refused(result):
    del result["totals"]["required_anode_mass_kg"]
    with pytest.raises(ValueError, match="required_anode_mass_kg"):
        sanity_check_zones(result)


@pytest.mark.parametrize("bad", [[], {}, "zones", None])
def test_empty_or_non_list_zones_refused(result, bad):
    result["zones"] = bad
    with pytest.raises((TypeError, ValueError)):
        sanity_check_zones(result)


def test_numpy_scalars_accepted(result):
    numpy_result = copy.deepcopy(result)
    numpy_result["zones"][0]["input_basis"]["area_m2"] = np.int32(120)
    numpy_result["totals"]["current_demand_A"] = np.float64(3.6)
    checks = sanity_check_zones(numpy_result)
    assert all(c["passed"] for c in checks)
    assert all(isinstance(c["reported"], float) for c in checks)
