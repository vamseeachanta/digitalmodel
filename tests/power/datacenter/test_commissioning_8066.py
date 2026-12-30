"""Commissioning script and energization readiness (issue #8066).

The checklist content is generated from the process structure named in the
issue: the ASHRAE Guideline 0 commissioning process (pre-design through
occupancy and operations), ASHRAE Guideline 1.1 for HVAC&R technical
requirements, the NETA acceptance-testing categories (visual and mechanical
inspection, then electrical tests) and the NFPA 70E electrically safe work
condition. Every generated item carries the source it came from; no standard
text is reproduced.

These tests assert the structure and the gate logic, which is what the
functions decide. They do not assert a numerical result: nothing here is a
calculation.
"""

import json

import numpy as np
import pytest

from digitalmodel.power.datacenter.commissioning import (
    PHASES,
    SYSTEM_TYPES,
    commissioning_script_generator,
    energization_readiness_check,
)


def _chw():
    return commissioning_script_generator(
        equipment_list=[
            {"tag": "CH-1", "type": "chiller", "quantity": 2},
            {"tag": "CHWP-1", "type": "pump"},
            {"tag": "CT-1", "type": "cooling_tower"},
        ],
        system_type="chilled_water_plant",
        phase="construction",
    )


def _swgr():
    return commissioning_script_generator(
        equipment_list=[
            {"tag": "SWGR-A", "type": "switchgear"},
            {"tag": "XFMR-A", "type": "transformer"},
        ],
        system_type="electrical_distribution",
        phase="construction",
    )


def test_chilled_water_plant_script_items_are_all_traced_to_a_source():
    r = _chw()
    items = r["prefunctional_checklist"] + r["functional_tests"]
    assert items
    for item in items:
        assert item["source"] in r["method_references"]
        assert item["equipment_tag"]
        assert item["pass_criteria"]
    # ASHRAE Guideline 1.1 governs the HVAC&R functional testing
    assert any("Guideline 1.1" in i["source"] for i in r["functional_tests"])


def test_switchgear_lineup_uses_the_electrical_sources():
    r = _swgr()
    sources = {i["source"] for i in r["prefunctional_checklist"] + r["functional_tests"]}
    assert any("NETA" in s for s in sources)
    assert any("NFPA 70E" in s for s in sources)
    assert not any("Guideline 1.1" in s for s in sources)


def test_every_equipment_tag_appears_and_quantity_is_expanded():
    r = _chw()
    tags = {i["equipment_tag"] for i in r["prefunctional_checklist"]}
    assert {"CH-1-1", "CH-1-2", "CHWP-1", "CT-1"} <= tags


def test_witness_and_hold_points_and_trend_logs_are_returned():
    r = _chw()
    assert r["hold_points"], "a hold point is required before energization or fill"
    assert all(h["before"] for h in r["hold_points"])
    assert any(w["witness"] == "owner" for w in r["witness_points"])
    assert any("chilled water supply temperature" in t["point"] for t in r["trend_logs"])
    assert all(t["minimum_duration_hours"] >= 24 for t in r["trend_logs"])


def test_phase_before_construction_gives_planning_items_and_no_functional_tests():
    r = commissioning_script_generator(
        equipment_list=[{"tag": "CH-1", "type": "chiller"}],
        system_type="chilled_water_plant",
        phase="design",
    )
    assert r["functional_tests"] == []
    assert r["prefunctional_checklist"] == []
    assert r["design_phase_deliverables"]
    assert any("Guideline 0" in d["source"] for d in r["design_phase_deliverables"])


def test_script_is_json_safe_with_an_empty_review_block():
    r = _chw()
    json.dumps(r, allow_nan=False)
    assert r["review"] == {}
    assert "sign-off" not in json.dumps(r).lower() or r["is_signoff"] is False
    assert r["is_signoff"] is False


@pytest.mark.parametrize(
    "bad",
    [
        dict(equipment_list=[], system_type="chilled_water_plant", phase="construction"),
        dict(equipment_list=[{"type": "chiller"}], system_type="chilled_water_plant", phase="construction"),
        dict(equipment_list=[{"tag": "X", "type": "unknown_thing"}], system_type="chilled_water_plant", phase="construction"),
        dict(equipment_list=[{"tag": "X", "type": "chiller"}], system_type="not_a_system", phase="construction"),
        dict(equipment_list=[{"tag": "X", "type": "chiller"}], system_type="chilled_water_plant", phase="not_a_phase"),
        dict(equipment_list=[{"tag": "X", "type": "chiller", "quantity": 0}], system_type="chilled_water_plant", phase="construction"),
    ],
)
def test_bad_script_inputs_refused(bad):
    with pytest.raises(ValueError):
        commissioning_script_generator(**bad)


def test_phases_and_system_types_are_published():
    assert "construction" in PHASES and "occupancy_operations" in PHASES
    assert "chilled_water_plant" in SYSTEM_TYPES and "electrical_distribution" in SYSTEM_TYPES


def _ready(**kw):
    args = dict(
        equipment_type="switchgear",
        test_records_present=["visual_and_mechanical_inspection", "insulation_resistance",
                              "contact_resistance", "protective_device_test", "ground_resistance"],
        grounding_resistance_ohm=3.0,
        protection_settings_set=True,
        as_builts=True,
        safe_work_condition_confirmed=True,
    )
    args.update(kw)
    return energization_readiness_check(**args)


def test_complete_records_give_a_ready_verdict():
    r = _ready()
    assert r["ready"] is True
    assert r["gaps"] == []
    json.dumps(r, allow_nan=False)
    assert r["review"] == {}


def test_missing_ground_resistance_record_names_that_gap():
    r = _ready(test_records_present=["visual_and_mechanical_inspection",
                                     "insulation_resistance", "contact_resistance", "protective_device_test"],
               grounding_resistance_ohm=None)
    assert r["ready"] is False
    gaps = " ".join(g["gap"] for g in r["gaps"])
    assert "ground_resistance" in gaps
    assert any("ground resistance measurement" in g["gap"] for g in r["gaps"])
    assert all(g["source"] in r["method_references"] for g in r["gaps"])


def test_high_ground_resistance_is_a_gap_against_the_stated_threshold():
    r = _ready(grounding_resistance_ohm=30.0)
    assert r["ready"] is False
    assert any("5 ohm" in g["gap"] for g in r["gaps"])
    assert r["ground_resistance_threshold_ohm"] == 5.0
    assert any("not established" in n for n in r["not_established"])


def test_unset_protection_and_missing_as_builts_are_separate_gaps():
    r = _ready(protection_settings_set=False, as_builts=False)
    assert r["ready"] is False
    assert len(r["gaps"]) == 2


def test_a_mechanical_equipment_type_uses_its_own_record_set():
    r = energization_readiness_check(
        equipment_type="chiller",
        test_records_present=["visual_and_mechanical_inspection", "motor_insulation_resistance",
                              "rotation_check", "safety_interlock_test"],
        grounding_resistance_ohm=2.0,
        protection_settings_set=True,
        as_builts=True,
    )
    assert r["ready"] is True
    assert "protective_device_test" not in r["required_records"]


@pytest.mark.parametrize(
    "bad",
    [
        dict(equipment_type="unknown_thing"),
        dict(test_records_present="insulation_resistance"),
        dict(test_records_present=["not_a_record"]),
        dict(grounding_resistance_ohm=-1.0),
        dict(protection_settings_set="yes"),
    ],
)
def test_bad_readiness_inputs_refused(bad):
    with pytest.raises(ValueError):
        _ready(**bad)


def test_record_name_without_a_measured_value_is_not_ready():
    """A ground_resistance record name with no measured value leaves the
    criterion unevaluated, so the verdict stays not ready (Codex P1 on #8082)."""
    r = _ready(grounding_resistance_ohm=None)
    assert r["ready"] is False
    assert any("no measured ground resistance value" in g["gap"] for g in r["gaps"])
    assert any("measured ground resistance value" in n for n in r["not_established"])


def test_a_mechanical_type_without_the_ground_record_ignores_a_missing_value():
    r = energization_readiness_check(
        equipment_type="pump",
        test_records_present=["visual_and_mechanical_inspection",
                              "motor_insulation_resistance", "rotation_check"],
        grounding_resistance_ohm=None,
        protection_settings_set=True,
        as_builts=True,
    )
    assert r["ready"] is True


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), float("-inf"), "NaN"])
def test_non_finite_resistance_refused(bad):
    """NaN and infinity must not pass the range check and reach a JSON result
    (Codex P2 on #8082)."""
    with pytest.raises(ValueError, match="grounding_resistance_ohm"):
        _ready(grounding_resistance_ohm=bad)


# --- caller-supplied ground-resistance limit (follow-up to #8082) ----------


def test_a_project_limit_replaces_the_screening_default():
    """A 3 ohm reading passes the 5 ohm default but fails a 1 ohm project limit."""
    r = _ready(grounding_resistance_ohm=3.0, ground_resistance_limit_ohm=1.0)
    assert r["ready"] is False
    assert any("3 ohm exceeds" in g["gap"] and "1 ohm" in g["gap"] for g in r["gaps"])
    assert r["ground_resistance_threshold_ohm"] == 1.0
    assert r["ground_resistance_limit_basis"] == "caller: project specification"
    assert not any("project ground-resistance limit" in n for n in r["not_established"])


def test_without_a_project_limit_the_default_is_named_as_the_basis():
    r = _ready()
    assert r["ready"] is True
    assert r["ground_resistance_threshold_ohm"] == 5.0
    assert r["ground_resistance_limit_basis"].startswith("screening default")
    assert any("project ground-resistance limit" in n for n in r["not_established"])


def test_a_reading_on_the_limit_counts_as_on_it():
    # 0.1 + 0.2 is 0.30000000000000004: on a 0.3 ohm limit, not above it.
    r = _ready(grounding_resistance_ohm=0.1 + 0.2, ground_resistance_limit_ohm=0.3)
    assert r["ready"] is True
    r = _ready(grounding_resistance_ohm=5.0)
    assert r["ready"] is True
    r = _ready(grounding_resistance_ohm=5.000001)
    assert r["ready"] is False


def test_numpy_scalars_are_accepted_for_reading_and_limit():
    r = _ready(grounding_resistance_ohm=np.int32(2), ground_resistance_limit_ohm=np.float32(2.5))
    assert r["ready"] is True
    assert type(r["ground_resistance_threshold_ohm"]) is float
    assert type(r["inputs"]["grounding_resistance_ohm"]) is float
    json.dumps(r, allow_nan=False)


@pytest.mark.parametrize(
    "bad",
    [0.0, -1.0, float("nan"), float("inf"), True, np.bool_(True), "5", "abc",
     complex(5, 0), np.ma.masked],
)
def test_bad_ground_resistance_limits_refused(bad):
    with pytest.raises(ValueError, match="ground_resistance_limit_ohm"):
        _ready(ground_resistance_limit_ohm=bad)


@pytest.mark.parametrize("bad", [True, np.bool_(False), "3.0", complex(3, 0), np.ma.masked])
def test_bad_ground_resistance_readings_refused(bad):
    with pytest.raises(ValueError, match="grounding_resistance_ohm"):
        _ready(grounding_resistance_ohm=bad)


@pytest.mark.parametrize("bad", [np.bool_(True), None, 1])
def test_non_bool_flags_refused(bad):
    with pytest.raises(ValueError, match="as_builts"):
        _ready(as_builts=bad)


# --- NFPA 70E safe-work-condition gate (remaining item 1 of #8066) ----------


def _switchgear_without_gate_flag(**kw):
    args = dict(
        equipment_type="switchgear",
        test_records_present=["visual_and_mechanical_inspection", "insulation_resistance",
                              "contact_resistance", "protective_device_test", "ground_resistance"],
        grounding_resistance_ohm=3.0,
        protection_settings_set=True,
        as_builts=True,
    )
    args.update(kw)
    return energization_readiness_check(**args)


def test_safe_work_gate_defaults_to_not_confirmed_for_electrical_equipment():
    """Complete records alone do not make switchgear ready: the project gate
    is an explicit input and its default is not confirmed."""
    r = _switchgear_without_gate_flag()
    assert r["ready"] is False
    assert len(r["gaps"]) == 1
    gap = r["gaps"][0]
    assert gap["gap"].startswith("safe_work_condition: not confirmed")
    assert r["energized_work_gate"] in gap["gap"]
    assert "assumed project screening rule" in r["energized_work_gate"]
    assert "assumed project screening rule" in gap["source"]
    assert "NFPA 70E" in gap["source"]
    assert gap["source"] in r["method_references"]
    assert r["inputs"]["safe_work_condition_confirmed"] is False
    assert r["safe_work_gate_applies"] is True


def test_confirming_the_safe_work_gate_clears_that_gap_only():
    r = _switchgear_without_gate_flag(safe_work_condition_confirmed=True)
    assert r["ready"] is True
    assert r["inputs"]["safe_work_condition_confirmed"] is True
    r = _switchgear_without_gate_flag(safe_work_condition_confirmed=True,
                                      as_builts=False)
    assert r["ready"] is False
    assert not any(g["gap"].startswith("safe_work_condition") for g in r["gaps"])


def test_safe_work_gate_is_not_applied_to_mechanical_equipment():
    """The project gate is electrical; a mechanical type is screened on its
    own records and the result says the gate does not apply."""
    r = energization_readiness_check(
        equipment_type="pump",
        test_records_present=["visual_and_mechanical_inspection",
                              "motor_insulation_resistance", "rotation_check"],
        grounding_resistance_ohm=None,
        protection_settings_set=True,
        as_builts=True,
    )
    assert r["ready"] is True
    assert r["safe_work_gate_applies"] is False
    assert not any("NFPA 70E" in g["source"] for g in r["gaps"])


@pytest.mark.parametrize("bad", [None, 1, "yes", np.bool_(True)])
def test_non_bool_safe_work_flag_refused(bad):
    with pytest.raises(ValueError, match="safe_work_condition_confirmed"):
        _ready(safe_work_condition_confirmed=bad)


def test_isolation_precedes_bus_testing():
    # OSHA 1910.333(b)(2), de-energized work.
    report = commissioning_script_generator(
        [{"tag": "SW-1", "type": "switchgear"}], "electrical_distribution", "construction"
    )
    steps = [item["step"] for item in report["prefunctional_checklist"]]
    assert "electrically safe" in steps[0]
    assert any("contact-resistance" in step for step in steps[1:])


@pytest.mark.parametrize("reading", [3.0, None])
def test_only_project_limit_is_cited_for_limit_gaps(reading):
    r = _ready(grounding_resistance_ohm=reading, ground_resistance_limit_ohm=1.0)
    (gap,) = r["gaps"]
    assert (
        gap["source"]
        == r["ground_resistance_limit_basis"]
        == "caller: project specification"
    )
    assert gap["source"] in r["method_references"]
    assert not any("IEEE 142" in ref for ref in r["method_references"])


@pytest.mark.parametrize("equipment", ["pump", "switchgear"])
def test_no_reading_means_no_resistance_screen(equipment):
    records = _ready(equipment_type=equipment, test_records_present=[])[
        "required_records"
    ]
    r = _ready(
        equipment_type=equipment,
        test_records_present=records,
        grounding_resistance_ohm=None,
    )
    assert r["ready"] is (equipment == "pump")
    notes = " ".join(r["not_established"])
    assert "5 ohm" in notes and "default" in notes
    assert "screen was not performed" in notes
    assert "screened against" not in notes


def test_null_record_names_are_refused_before_formatting():
    with pytest.raises(ValueError, match="test_records_present"):
        _ready(test_records_present=[None])


def test_switchgear_without_contact_resistance_is_not_ready():
    r = _ready(test_records_present=["visual_and_mechanical_inspection", "insulation_resistance",
                                     "protective_device_test", "ground_resistance"])
    assert r["ready"] is False
    assert r["missing_records"] == ["contact_resistance"]
    assert len(r["gaps"]) == 1 and "contact_resistance" in r["gaps"][0]["gap"]


@pytest.mark.parametrize("equipment", ["switchgear", "transformer", "ups", "automatic_transfer_switch"])
def test_electrical_measurements_must_meet_limits(equipment):
    result = commissioning_script_generator(
        equipment_list=[{"tag": "E-1", "type": equipment}],
        system_type="electrical_distribution", phase="construction")
    criterion, = [item["pass_criteria"] for item in result["prefunctional_checklist"]
                  if "resistance" in item["step"]]
    assert "each measurement" in criterion and "meets" in criterion and "limit" in criterion
    if equipment == "automatic_transfer_switch":
        assert "each applied delay matches its approved setting" in criterion


@pytest.mark.parametrize("script", [_chw, _swgr])
def test_trend_duration_is_a_planning_assumption(script):
    result = script()
    for log in result["trend_logs"]:
        assert log["minimum_duration_hours"] == 24
        assert "assumed" in log["source"] and "project confirmation" in log["source"]
        assert log["source"] in result["method_references"]


def test_ground_limit_source_distinguishes_assumption_from_project_limit():
    default = _ready(grounding_resistance_ohm=6)
    assert "assumed" in default["ground_resistance_limit_basis"]
    assert "IEEE 142" not in json.dumps(default)
    for result in (default, _ready(ground_resistance_limit_ohm=1)):
        assert result["gaps"][0]["source"] == result["ground_resistance_limit_basis"]
        assert result["gaps"][0]["source"] in result["method_references"]
