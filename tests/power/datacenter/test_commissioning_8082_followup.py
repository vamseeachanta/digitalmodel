"""Follow-up to #8082 after the after-merge read.

1. The factory witness test is not credited to NETA ATS: ATS covers field
   acceptance tests, so the factory witness test gets its own assumed source.
2. A ground-resistance value given for a type whose record set has no
   ground_resistance record is recorded, not screened, and cannot make the
   verdict worse.
3. Section names and phase structures of ATS and the ASHRAE guidelines are
   marked assumed: no publisher's table of contents confirmed them.
Plus input-domain checks on both functions.
"""

from __future__ import annotations

import datetime
import json

import numpy as np
import pytest

from digitalmodel.power.datacenter import commissioning as cx
from digitalmodel.power.datacenter.commissioning import (
    commissioning_script_generator,
    energization_readiness_check,
)

PUMP_RECORDS = ["visual_and_mechanical_inspection", "motor_insulation_resistance",
                "rotation_check"]


def _elec(phase="construction"):
    return commissioning_script_generator(
        [{"tag": "S", "type": "switchgear"}], "electrical_distribution", phase)


def _pump(r_ground, **kw):
    args = dict(equipment_type="pump", test_records_present=PUMP_RECORDS,
                grounding_resistance_ohm=r_ground, protection_settings_set=True,
                as_builts=True)
    args.update(kw)
    return energization_readiness_check(**args)


# --- point 1: factory witness test source ---------------------------------


def test_factory_witness_test_is_not_credited_to_neta_ats():
    points = _elec()["witness_points"]
    factory = [w for w in points if "factory witness test" in w["activity"]]
    assert len(factory) == 1
    assert "NETA" not in factory[0]["source"]
    assert "purchase specification" in factory[0]["source"]
    assert "assumed" in factory[0]["source"]


def test_settings_verification_stays_under_neta_ats_as_its_own_item():
    points = _elec()["witness_points"]
    settings = [w for w in points if "protective-device settings" in w["activity"]]
    assert len(settings) == 1
    assert "factory" not in settings[0]["activity"]
    assert settings[0]["source"] == cx.NETA_ATS


@pytest.mark.parametrize("phase", cx.PHASES)
def test_every_witness_source_is_listed_in_method_references(phase):
    r = _elec(phase)
    assert len(r["witness_points"]) == 4
    for w in r["witness_points"]:
        assert w["source"] in r["method_references"]


def test_mechanical_system_has_no_factory_witness_item():
    r = commissioning_script_generator(
        [{"tag": "P", "type": "pump"}], "chilled_water_plant", "construction")
    assert not any("factory" in w["activity"] for w in r["witness_points"])
    assert cx.FACTORY_WITNESS_SOURCE not in r["method_references"]


# --- point 2: a value given for a type without the ground record -----------


def test_pump_with_a_30_ohm_reading_is_ready_and_the_value_is_not_screened():
    r = _pump(30.0)
    assert r["ready"] is True, r["gaps"]
    assert r["inputs"]["grounding_resistance_ohm"] == 30.0
    assert any("not screened" in w and "30 ohm" in w for w in r["warnings"])


def test_pump_reading_does_not_change_the_verdict():
    for value in (0.0, 4.0, 30.0, 1e6, np.float32(30.0), np.int64(30)):
        assert _pump(value)["ready"] is _pump(None)["ready"] is True


def test_pump_with_no_reading_has_no_warning():
    assert _pump(None)["warnings"] == []


def test_switchgear_reading_above_the_limit_is_still_screened():
    records = cx._REQUIRED_RECORDS["switchgear"]
    r = energization_readiness_check("switchgear", list(records), 30.0, True, True,
                                     safe_work_condition_confirmed=True)
    assert r["ready"] is False
    assert any("30 ohm exceeds" in g["gap"] for g in r["gaps"])
    assert r["warnings"] == []


@pytest.mark.parametrize("bad", [float("nan"), -1.0, True, np.bool_(False),
                                 np.timedelta64(3, "s"), np.datetime64("2026-12-31"),
                                 datetime.timedelta(seconds=3), 3 + 0j, "3", "abc",
                                 np.ma.masked])
def test_pump_reading_domain_is_still_checked(bad):
    with pytest.raises(ValueError, match="grounding_resistance_ohm"):
        _pump(bad)


def test_pump_result_is_json_safe():
    json.dumps(_pump(30.0), allow_nan=False)


# --- point 3: unconfirmed section names marked assumed ---------------------


@pytest.mark.parametrize("name", ["NETA_ATS", "ASHRAE_0", "ASHRAE_11"])
def test_unconfirmed_section_descriptions_are_marked_assumed(name):
    assert "assumed" in getattr(cx, name)


def test_module_docstring_marks_the_structures_assumed():
    doc = cx.__doc__
    assert "assumed" in doc.split("ANSI/NETA ATS")[1].split("Factory witness")[0]
    assert "assumed" in doc.split("ASHRAE Guideline 0")[1].split("ASHRAE Guideline 1.1")[0]


def test_neta_title_matches_the_publisher_page():
    assert ("Standard for Acceptance Testing Specifications for Electrical Power "
            "Equipment and Systems") in cx.NETA_ATS


# --- input domain ----------------------------------------------------------


@pytest.mark.parametrize("bad", [["switchgear"], {"a": 1}, None, 3, True])
def test_unhashable_or_non_text_equipment_type_is_a_value_error(bad):
    with pytest.raises(ValueError, match="equipment_type"):
        energization_readiness_check(bad, [], None, True, True)


@pytest.mark.parametrize("bad", [["air_system"], None, 1.0])
def test_non_text_system_type_is_a_value_error(bad):
    with pytest.raises(ValueError, match="system_type"):
        commissioning_script_generator([{"tag": "P", "type": "pump"}], bad, "design")


@pytest.mark.parametrize("bad", [["construction"], None])
def test_non_text_phase_is_a_value_error(bad):
    with pytest.raises(ValueError, match="phase"):
        commissioning_script_generator([{"tag": "P", "type": "pump"}], "air_system", bad)


def test_unhashable_entry_type_is_a_value_error():
    with pytest.raises(ValueError, match="type"):
        commissioning_script_generator([{"tag": "P", "type": ["pump"]}],
                                       "air_system", "design")


@pytest.mark.parametrize("q", [np.int64(2), np.int32(2), np.uint8(2), 2])
def test_integer_quantity_types_are_accepted(q):
    r = commissioning_script_generator([{"tag": "P", "type": "pump", "quantity": q}],
                                       "chilled_water_plant", "construction")
    assert [e["tag"] for e in r["inputs"]["equipment"]] == ["P-1", "P-2"]
    json.dumps(r, allow_nan=False)


@pytest.mark.parametrize("q", [0, -1, 2.0, float("nan"), True, np.bool_(True),
                               np.timedelta64(2, "D"), datetime.timedelta(days=2),
                               "2", 2 + 0j, None, np.ma.masked, np.float64(2.0)])
def test_quantity_outside_the_domain_is_refused(q):
    with pytest.raises(ValueError, match="quantity"):
        commissioning_script_generator([{"tag": "P", "type": "pump", "quantity": q}],
                                       "chilled_water_plant", "construction")
