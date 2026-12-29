"""DNVGL-ST-N001 lift-point checks through the plan-appraisal runner (#5825)."""

import copy
import datetime
import math
import re

import numpy as np
import pytest

from digitalmodel.code_checks.plan_appraisal import run_appraisal
from digitalmodel.code_checks.plan_appraisal_report import appraisal_markdown

# Hand-worked: 100 t offshore, Table 16-1 DAF = 1 + 0.25 x sqrt(100/100) = 1.25;
# P = 200 x 1.25 x 1.0 x 1.30 x 1.30 = 422.5 kN. Limit 355 / 1.15 = 308.6957 MPa.
# Tear-out P.2.8: 1.7 x 422500 / ((2 x 120 - 94) x 40) = 122.9880 MPa, u = 0.398412.
# Bearing P.2.7 (90/94 < 0.96): 0.18 sqrt(422500 (1/90 - 1/94) 210000 x 0.5 / 40)
# = 130.3453 MPa, u = (130.3453 / 308.6957)^2 = 0.178291.
PADEYE = {"plate_thickness": 40.0, "pin_diameter": 90.0, "hole_diameter": 94.0,
          "outer_radius": 120.0, "yield_strength": 355.0, "use": "single_lift"}  # fmt: skip
CASE = {"name": "lift", "static_load_kN": 200.0, "static_hook_load_t": 100.0,
        "location": "offshore", "skew_load_factor": 1.0}  # fmt: skip


def packet(padeye=None, **case):
    return {"code": "DNVGL-ST-N001", "padeye": {**PADEYE, **(padeye or {})},
            "load_cases": [{**CASE, **case}]}  # fmt: skip


def rows(result):
    return {r["check"]: r for r in result["checks"]}


def test_hand_worked_padeye():
    result = run_appraisal(packet())
    by = rows(result)
    assert set(by) == {"pin_bearing", "shear_tearout"}
    assert result["load_factors"]["lift"]["dynamic"] == pytest.approx(1.25, rel=1e-12)
    assert result["design_load_kN"]["lift"] == pytest.approx(422.5, rel=1e-12)
    assert by["shear_tearout"]["demand"] == pytest.approx(122.98801, rel=1e-6)
    assert by["shear_tearout"]["capacity"] == pytest.approx(308.69565, rel=1e-6)
    assert by["shear_tearout"]["utilization"] == pytest.approx(0.398412, rel=1e-5)
    assert by["pin_bearing"]["demand"] == pytest.approx(130.34529, rel=1e-6)
    assert by["pin_bearing"]["utilization"] == pytest.approx(0.178291, rel=1e-5)
    assert result["governing"]["check"] == "shear_tearout"
    assert result["passes"] is True
    # Out-of-plane load, welds and plate stress are not run: no code pass.
    assert result["code_pass"] is None
    assert "not assessed" in appraisal_markdown(result)


@pytest.mark.parametrize("hook_t,daf", [
    (3.0, 1.0 + 0.25 * math.sqrt(100 / 3)), (1.0, 1.0 + 0.25 * math.sqrt(100 / 3)),
    (100.0, 1.25), (300.0, 1.25), (300.1, 1.20), (1000.0, 1.20), (2500.0, 1.15),
    (2500.1, 1.10),
])  # fmt: skip
def test_dynamic_factor_on_table_edges(hook_t, daf):
    result = run_appraisal(packet(static_hook_load_t=hook_t))
    assert result["load_factors"]["lift"]["dynamic"] == pytest.approx(daf, rel=1e-12)


def test_tearout_exactly_on_limit_passes_and_just_over_fails():
    # Radius 132: (264 - 94) x 40 = 6800 mm2, tear-out 1.7 x 422500 / 6800 = 105.625
    # MPa; yield 1.15 x 105.625 = 121.46875 puts it on the limit.
    on = rows(run_appraisal(packet({"outer_radius": 132.0, "yield_strength": 121.46875})))
    assert on["shear_tearout"]["passes"] is True
    over = run_appraisal(packet({"outer_radius": 132.0, "yield_strength": 121.4}))
    assert rows(over)["shear_tearout"]["passes"] is False
    assert (over["passes"], over["code_pass"]) == (False, False)


def test_submitted_ratios_compared_at_tolerance_edge():
    u = 0.39841187536175962
    ok = run_appraisal(packet(submitted={"shear_tearout": u * 1.01}))
    assert ok["submission_agrees"] is True
    bad = run_appraisal(packet(submitted={"shear_tearout": u * 1.0101}))
    assert (bad["discrepancies"], bad["submission_agrees"]) == (1, False)
    assert run_appraisal(packet())["submission_agrees"] is None


def test_numpy_integers_match_floats_and_cheeks():
    ints = {k: np.int32(v) for k, v in PADEYE.items() if k != "use"}
    a = run_appraisal(packet(ints, static_load_kN=np.int64(200)))
    assert a["governing"]["utilization"] == run_appraisal(packet())["governing"]["utilization"]
    cheek = run_appraisal(packet({"cheek_thickness": 10.0, "cheek_radius": 100.0}))
    assert cheek["governing"]["utilization"] < a["governing"]["utilization"]


BAD = [True, np.bool_(True), None, float("nan"), float("inf"), "40", complex(40, 0),
       np.ma.masked, datetime.timedelta(1), datetime.datetime(2026, 1, 1),
       np.timedelta64(1), -1.0]  # fmt: skip


@pytest.mark.parametrize("value", BAD, ids=repr)
@pytest.mark.parametrize("where,key", [
    ("padeye", "plate_thickness"), ("padeye", "pin_diameter"),
    ("padeye", "hole_diameter"), ("padeye", "outer_radius"),
    ("padeye", "yield_strength"), ("padeye", "cheek_thickness"),
    ("padeye", "cheek_radius"), ("case", "static_load_kN"),
    ("case", "static_hook_load_t"), ("case", "skew_load_factor"),
    ("packet", "tolerance"),
])  # fmt: skip
def test_bad_numbers_refused(where, key, value):
    pk = packet()
    block = {"padeye": pk["padeye"], "case": pk["load_cases"][0], "packet": pk}[where]
    block[key] = value
    with pytest.raises((TypeError, ValueError), match=rf"(^|\.){re.escape(key)} must"):
        run_appraisal(pk)


@pytest.mark.parametrize("mutate,field", [
    (lambda p: p["padeye"].pop("yield_strength"), "yield_strength"),
    (lambda p: p["padeye"].pop("use"), "use"),
    (lambda p: p["padeye"].update(use="twice"), "use"),
    (lambda p: p["padeye"].update(typo=1.0), "typo"),
    (lambda p: p["padeye"].update(cheek_thickness=10.0), "cheek_radius"),
    (lambda p: p["padeye"].update(pin_diameter=95.0), "pin_diameter"),
    (lambda p: p["load_cases"][0].pop("location"), "location"),
    (lambda p: p["load_cases"][0].update(location="Offshore"), "location"),
    (lambda p: p["load_cases"][0].update(location=None), "location"),
    (lambda p: p["load_cases"][0].update(skew_load_factor=0.99), "skew_load_factor"),
    (lambda p: p["load_cases"][0].update(dynamic_factor=1.1), "dynamic_factor"),
    (lambda p: p["load_cases"][0].update(name=None), "text name"),
    (lambda p: p["load_cases"][0].update(submitted={"net_tension": 0.4}), "net_tension"),
    (lambda p: p["load_cases"][0].update(submitted={"pin_bearing": float("nan")}),
     "pin_bearing"),
    (lambda p: p.update(load_cases=[]), "load_cases"),
    (lambda p: p.update(padeye=None), "padeye"),
])  # fmt: skip
def test_malformed_packets_refused(mutate, field):
    pk = copy.deepcopy(packet())
    mutate(pk)
    with pytest.raises((TypeError, ValueError), match=re.escape(field)):
        run_appraisal(pk)


def test_code_case_insensitive_and_report_renders():
    text = appraisal_markdown(run_appraisal({**packet(), "code": " dnvgl-st-n001 "}))
    assert "DNVGL-ST-N001" in text and "P.2.8" in text


@pytest.mark.parametrize("radius", [25, 26])
def test_hole_must_leave_cheek_material(radius):
    p = packet(dict(plate_thickness=30, pin_diameter=50, hole_diameter=52,
                    outer_radius=150, cheek_thickness=15, cheek_radius=radius),
               static_load_kN=600)
    with pytest.raises(ValueError, match="cheek_radius"):
        run_appraisal(p)


def test_duplicate_lift_names_cannot_replace_governing_load():
    p = packet(name="A", static_load_kN=400)
    p["load_cases"].append(dict(CASE, name="A", static_load_kN=100))
    with pytest.raises(ValueError, match="duplicate"):
        run_appraisal(p)


@pytest.mark.parametrize("generated", [False, True])
def test_duplicate_resolved_lift_names_rejected(generated):
    pk = packet(static_load_kN=600)
    if generated:
        del pk["load_cases"][0]["name"]
    pk["load_cases"].append(dict(CASE, name="case_1" if generated else "lift", location="onshore"))
    with pytest.raises(ValueError, match="duplicate"):
        run_appraisal(pk)


def test_lift_report_distinguishes_stress_and_load_ratios():
    report = appraisal_markdown(run_appraisal(packet()))
    assert "Pin bearing uses (demand / capacity)²" in report
    assert "tear-out uses demand / capacity" in report
    assert "factor x demand / capacity" not in report


def test_cheeks_without_ligament_cannot_turn_bearing_failure_into_pass():
    padeye = {"outer_radius": 160, "use": "pin_rotates"}
    bare = run_appraisal(packet(padeye, static_load_kN=600))
    assert rows(bare)["pin_bearing"]["utilization"] == pytest.approx(1.069747)
    padeye.update(cheek_thickness=10, cheek_radius=47)
    with pytest.raises(ValueError, match="cheek"):
        run_appraisal(packet(padeye, static_load_kN=600))
