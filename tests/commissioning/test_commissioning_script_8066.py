"""Commissioning script and energization readiness screens (issue #8066).

The checklist content is traced, item by item, to the process sources named in
``REFERENCES``: the ASHRAE Guideline 0 construction-phase activities, the
ASHRAE Guideline 1.1 HVAC&R technical requirements, the NETA acceptance-testing
categories (by name) and the NFPA 70E electrically-safe-work-condition gates.
These tests assert that every emitted item carries one of those source keys,
that the phase and system selection changes the items, and that a missing
ground-resistance record or acceptance limit produces a not-ready verdict that
names the gap.
"""

from __future__ import annotations

import pytest

from digitalmodel.commissioning.commissioning_script import (
    PHASES,
    REFERENCES,
    SYSTEM_TYPES,
    commissioning_script_generator,
    energization_readiness_check,
)


def _plant():
    return [
        {"tag": "CH-01", "kind": "chiller", "capacity": "2500 kW"},
        {"tag": "P-01", "kind": "pump"},
        {"tag": "CT-01", "kind": "cooling_tower"},
    ]


def _switchgear():
    return [
        {"tag": "SWGR-01", "kind": "switchgear"},
        {"tag": "CB-01", "kind": "circuit_breaker"},
        {"tag": "RLY-01", "kind": "protective_relay"},
    ]


def test_system_types_and_phases_published():
    assert "chilled_water_plant" in SYSTEM_TYPES
    assert "switchgear" in SYSTEM_TYPES
    assert PHASES == ("pre-functional", "functional", "integrated")


def test_chilled_water_plant_items_map_to_cited_sources():
    out = commissioning_script_generator(_plant(), "chilled_water_plant", "functional")
    assert out["checklist"], "the functional phase shall emit test steps"
    keys = {ref["key"] for ref in REFERENCES}
    for item in out["checklist"]:
        assert item["source"] in keys
        assert item["pass_criteria"]
        assert item["equipment"] in {"CH-01", "P-01", "CT-01", "system"}
    assert any(item["source"].startswith("ashrae") for item in out["checklist"])


def test_switchgear_items_map_to_neta_categories():
    out = commissioning_script_generator(_switchgear(), "switchgear", "pre-functional")
    sources = {item["source"] for item in out["checklist"]}
    assert "neta_visual_mechanical" in sources
    assert "neta_electrical_tests" in sources
    assert any(item["hold_point"] for item in out["checklist"])


def test_phase_selects_different_items():
    pre = commissioning_script_generator(_plant(), "chilled_water_plant", "pre-functional")
    fun = commissioning_script_generator(_plant(), "chilled_water_plant", "functional")
    assert {i["id"] for i in pre["checklist"]} != {i["id"] for i in fun["checklist"]}
    assert all(i["phase"] == "pre-functional" for i in pre["checklist"])
    assert all(i["phase"] == "functional" for i in fun["checklist"])


def test_trend_logs_and_witness_points_reported():
    out = commissioning_script_generator(_plant(), "chilled_water_plant", "functional")
    assert out["trend_logs"], "functional tests shall name the trend logs required"
    assert out["witness_points"]
    assert out["generated_not_signed_off"] is True


def test_unknown_system_or_phase_rejected():
    with pytest.raises(ValueError):
        commissioning_script_generator(_plant(), "space_elevator", "functional")
    with pytest.raises(ValueError):
        commissioning_script_generator(_plant(), "chilled_water_plant", "handover")
    with pytest.raises(ValueError):
        commissioning_script_generator([], "chilled_water_plant", "functional")


def test_energization_ready_when_every_gate_met():
    out = energization_readiness_check(
        equipment_type="switchgear",
        test_records_present=[
            "insulation_resistance",
            "contact_resistance",
            "protective_device_settings",
            "grounding_system_resistance",
        ],
        grounding_resistance_ohm=1.8,
        grounding_limit_ohm=5.0,
        protection_settings_set=True,
        as_builts=True,
        safe_work_condition_procedure=True,
    )
    assert out["ready"] is True
    assert out["gaps"] == []


def test_missing_ground_resistance_record_names_the_gap():
    out = energization_readiness_check(
        equipment_type="switchgear",
        test_records_present=[
            "insulation_resistance",
            "contact_resistance",
            "protective_device_settings",
        ],
        grounding_resistance_ohm=None,
        grounding_limit_ohm=5.0,
        protection_settings_set=True,
        as_builts=True,
    )
    assert out["ready"] is False
    gaps = " ".join(out["gaps"]).lower()
    assert "grounding_system_resistance" in gaps
    assert "ground" in gaps


def test_ground_resistance_above_the_user_limit_fails():
    out = energization_readiness_check(
        equipment_type="switchgear",
        test_records_present=[
            "insulation_resistance",
            "contact_resistance",
            "protective_device_settings",
            "grounding_system_resistance",
        ],
        grounding_resistance_ohm=12.0,
        grounding_limit_ohm=5.0,
        protection_settings_set=True,
        as_builts=True,
    )
    assert out["ready"] is False
    assert any("12" in gap and "5" in gap for gap in out["gaps"])


def test_safe_work_condition_procedure_is_not_assumed():
    """An absent confirmation is a gap: the default shall not clear the gate."""
    kwargs = dict(
        equipment_type="switchgear",
        test_records_present=[
            "insulation_resistance",
            "contact_resistance",
            "protective_device_settings",
            "grounding_system_resistance",
        ],
        grounding_resistance_ohm=1.8,
        grounding_limit_ohm=5.0,
        protection_settings_set=True,
        as_builts=True,
    )
    out = energization_readiness_check(**kwargs)
    assert out["ready"] is False
    assert out["gates"]["safe_work_condition_procedure"] is False
    assert any("electrically safe work condition" in gap for gap in out["gaps"])
    with pytest.raises(ValueError):
        energization_readiness_check(**kwargs, safe_work_condition_procedure=1)


def test_missing_acceptance_limit_is_not_established():
    out = energization_readiness_check(
        equipment_type="switchgear",
        test_records_present=[
            "insulation_resistance",
            "contact_resistance",
            "protective_device_settings",
            "grounding_system_resistance",
        ],
        grounding_resistance_ohm=1.8,
        grounding_limit_ohm=None,
        protection_settings_set=True,
        as_builts=True,
    )
    assert out["ready"] is False
    assert any("not established" in gap for gap in out["gaps"])


def test_settings_and_as_builts_gates():
    out = energization_readiness_check(
        equipment_type="switchgear",
        test_records_present=[
            "insulation_resistance",
            "contact_resistance",
            "grounding_system_resistance",
        ],
        grounding_resistance_ohm=1.8,
        grounding_limit_ohm=5.0,
        protection_settings_set=False,
        as_builts=False,
    )
    assert out["ready"] is False
    joined = " ".join(out["gaps"]).lower()
    assert "protection" in joined or "setting" in joined
    assert "as-built" in joined or "as_built" in joined


def test_non_finite_resistance_rejected():
    for bad in (float("nan"), float("inf"), -1.0):
        with pytest.raises(ValueError):
            energization_readiness_check(
                equipment_type="switchgear",
                test_records_present=["grounding_system_resistance"],
                grounding_resistance_ohm=bad,
                grounding_limit_ohm=5.0,
                protection_settings_set=True,
                as_builts=True,
            )


def test_readiness_is_never_a_sign_off():
    out = energization_readiness_check(
        equipment_type="generator",
        test_records_present=["insulation_resistance", "grounding_system_resistance"],
        grounding_resistance_ohm=2.0,
        grounding_limit_ohm=5.0,
        protection_settings_set=True,
        as_builts=True,
    )
    assert out["generated_not_signed_off"] is True
    assert out["references"]
