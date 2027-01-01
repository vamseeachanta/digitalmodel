"""AISC 360 Chapter H1 checks through the plan-appraisal runner (#5825)."""

import datetime

import numpy as np
import pytest

from digitalmodel.code_checks.plan_appraisal import run_appraisal
from digitalmodel.code_checks.plan_appraisal_report import appraisal_markdown
from digitalmodel.structural.aisc_360_w_shape import combined_interaction

# Pr/Pc = 0.5 >= 0.2, so Eq. H1-1a: 0.5 + 8/9 x (150/500 + 40/200) = 0.5 + 8/9 x 0.5.
CASE = {"name": "lrfd", "Pr": 300.0, "Pc": 600.0, "Mrx": 150.0, "Mcx": 500.0,
        "Mry": 40.0, "Mcy": 200.0}  # fmt: skip


def packet(*cases, **case):
    return {"code": "AISC-360",
            "load_cases": list(cases) or [{**CASE, **case}]}  # fmt: skip


def rows(result, case=None):
    return {r["check"]: r for r in result["checks"] if case in (None, r["case"])}


def test_hand_worked_h1_1a_case():
    result = run_appraisal(packet())
    by_check = rows(result)
    assert set(by_check) == {"axial", "flexure_x", "flexure_y", "combined"}
    assert by_check["axial"]["utilization"] == pytest.approx(0.5, rel=1e-12)
    assert by_check["flexure_x"]["utilization"] == pytest.approx(0.3, rel=1e-12)
    assert by_check["flexure_y"]["utilization"] == pytest.approx(0.2, rel=1e-12)
    assert by_check["combined"]["utilization"] == pytest.approx(0.5 + 4 / 9, rel=1e-12)
    assert by_check["combined"]["reference"] == "AISC 360-22 Sec. H1.1, Eq. H1-1a"
    assert result["governing"]["check"] == "combined"
    # The available strengths are taken as submitted: no code verdict on a pass.
    assert (result["passes"], result["code_pass"]) == (True, None)


def test_hand_worked_h1_1b_case_and_tension_reference():
    # Pr/Pc = 0.1 < 0.2, so Eq. H1-1b: 0.1 / 2 + 300/500 = 0.65.
    case = {"name": "t", "Pr": 60, "Pc": 600, "Mrx": 300, "Mcx": 500, "axial": "tension"}
    by_check = rows(run_appraisal(packet(case)))
    assert "flexure_y" not in by_check
    assert by_check["combined"]["utilization"] == pytest.approx(0.65, rel=1e-12)
    assert by_check["combined"]["reference"] == "AISC 360-22 Sec. H1.2, Eq. H1-1b"


def test_axial_ratio_on_0_2_built_from_decimals_takes_h1_1a():
    # 0.3 / 1.5 = 0.19999999999999998 in floats; on the 0.2 edge it is H1-1a:
    # 0.2 + 8/9 x 0.5 = 0.6444 (H1-1b would give 0.6).
    by_check = rows(run_appraisal(packet(Pr=0.3, Pc=1.5, Mrx=0.5, Mcx=1.0, Mry=0)))
    assert by_check["combined"]["utilization"] == pytest.approx(0.2 + 4 / 9, rel=1e-12)
    assert by_check["combined"]["reference"].endswith("Eq. H1-1a")


def test_utilisation_on_unity_passes_and_above_fails():
    # (0.1 + 0.2) / 0.3 = 1.0000000000000002 is on unity, so it passes.
    on = rows(run_appraisal(packet(Pr=0.1 + 0.2, Pc=0.3, Mrx=0, Mcx=1, Mry=0)))
    assert on["axial"]["passes"] is True and on["combined"]["passes"] is True
    # 600/600 + 8/9 x 100/500 = 1.1778 fails.
    over = run_appraisal(packet(Pr=600, Pc=600, Mrx=100, Mcx=500, Mry=0, Mcy=1))
    assert rows(over)["combined"]["utilization"] == pytest.approx(1 + 8 / 45, rel=1e-12)
    assert (over["passes"], over["code_pass"]) == (False, False)


def test_submitted_ratios_compared_with_tolerance_edge():
    uc = 0.5 + 4 / 9
    result = run_appraisal(packet(submitted={"combined": 0.85, "axial": 0.5 * 1.01}))
    by_check = rows(result)
    assert by_check["combined"]["discrepancy"] is True
    assert by_check["combined"]["delta"] == pytest.approx(0.85 - uc, rel=1e-12)
    assert by_check["axial"]["discrepancy"] is False  # exactly at 1 % agrees
    assert (result["submitted_checks"], result["discrepancies"]) == (2, 1)
    assert result["submission_agrees"] is False
    assert run_appraisal(packet())["submission_agrees"] is None


def test_first_last_cases_and_governing():
    first = {**CASE, "name": "first", "Pr": 30.0}
    last = {**CASE, "name": "last", "Pr": 600.0}
    result = run_appraisal(packet(first, last))
    # first: 0.05 / 2 + 0.5 = 0.525 (H1-1b); last: 1 + 8/9 x 0.5 = 1.4444.
    assert rows(result, "first")["combined"]["utilization"] == pytest.approx(0.525, rel=1e-12)
    assert rows(result, "last")["combined"]["utilization"] == pytest.approx(1 + 4 / 9, rel=1e-12)
    assert result["governing"]["case"] == "last"


def test_numpy_integer_inputs_are_accepted():
    case = {k: np.int32(v) for k, v in CASE.items() if k != "name"}
    by_check = rows(run_appraisal(packet({"name": "np", **case})))
    assert by_check["combined"]["utilization"] == pytest.approx(0.5 + 4 / 9, rel=1e-12)


BAD = [True, np.bool_(False), None, float("nan"), float("inf"), "300", 3 + 0j,
       datetime.date(2026, 1, 1), datetime.timedelta(1), np.ma.masked]  # fmt: skip


@pytest.mark.parametrize("key", ["Pr", "Pc", "Mrx", "Mcx", "Mry", "Mcy"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_every_numeric_input_refuses_non_real_values(key, bad):
    with pytest.raises((TypeError, ValueError), match=rf"^lrfd\.{key} must"):
        run_appraisal(packet(**{key: bad}))


@pytest.mark.parametrize("bad", BAD + [-0.1], ids=repr)
def test_submitted_ratio_and_tolerance_refuse_bad_values(bad):
    with pytest.raises((TypeError, ValueError), match=r"^lrfd\.submitted\.combined must"):
        run_appraisal(packet(submitted={"combined": bad}))
    with pytest.raises((TypeError, ValueError), match="^tolerance must"):
        run_appraisal({**packet(), "tolerance": bad})


@pytest.mark.parametrize(("change", "message"), [
    ({"Pc": 0.0}, "Pc must"), ({"Mcx": -1.0}, "Mcx must"), ({"Pr": -1.0}, "Pr must"),
    ({"axial": "shear"}, "axial must"), ({"name": 3}, "text name"),
    ({"Fy": 50.0}, "unknown keys"), ({"submitted": {"flexure_z": 0.1}}, "unknown keys"),
])  # fmt: skip
def test_malformed_case_is_refused(change, message):
    with pytest.raises((TypeError, ValueError), match=message):
        run_appraisal(packet(**change))


@pytest.mark.parametrize("missing", ["Pr", "Pc", "Mrx", "Mcx", "Mry", "Mcy"])
def test_missing_field_is_refused(missing):
    case = {k: v for k, v in CASE.items() if k != missing}
    with pytest.raises(ValueError, match="Mry and Mcy|required field"):
        run_appraisal(packet(case))


def test_empty_cases_and_unknown_packet_keys_are_refused():
    with pytest.raises(ValueError, match="load_cases"):
        run_appraisal({"code": "AISC-360", "load_cases": []})
    with pytest.raises(ValueError, match=r"packet has unknown keys \['member'\]"):
        run_appraisal({**packet(), "member": {}})


def test_markdown_report_renders_references_and_verdict():
    text = appraisal_markdown(run_appraisal(packet()))
    assert "- Code: AISC-360" in text
    assert "AISC 360-22 Sec. H1.1, Eq. H1-1a" in text
    assert "Code pass: not assessed" in text


@pytest.mark.parametrize("name", ["lrfd", "case_2"])
def test_duplicate_names_including_generated_names_are_refused(name):
    second = CASE if name == "lrfd" else {k: v for k, v in CASE.items() if k != "name"}
    with pytest.raises(ValueError, match="duplicate load case name"):
        run_appraisal(packet({**CASE, "name": name}, second))


@pytest.mark.parametrize("change", [
    {"Pr": 1e308, "Pc": 1e-308},
    {"Mrx": 1e308, "Mcx": 1e-308},
    {"Pr": 1e308, "Pc": 1, "Mrx": 1e308, "Mcx": 1},
])
def test_overflow_cannot_agree_with_a_submission(change):
    with pytest.raises(ValueError, match="finite"):
        run_appraisal(packet(**change, submitted={"combined": 1.0}))


@pytest.mark.parametrize("bad", BAD + [
    np.timedelta64(1, "D"), np.datetime64("2026-01-01"), datetime.datetime(2026, 1, 1),
    np.ma.array(1, mask=True), "invalid",
], ids=repr)
def test_invalid_numbers_are_rejected_even_when_weak_axis_demand_is_zero(bad):
    numbers = {k: np.int32(v) for k, v in CASE.items() if k != "name"}
    numbers["Mry"] = 0

    for key in ("Pr", "Pc", "Mrx", "Mcx", "Mry", "Mcy"):
        with pytest.raises((TypeError, ValueError), match=key):
            combined_interaction(**{**numbers, key: bad})
        with pytest.raises((TypeError, ValueError), match=key):
            run_appraisal(packet(**{key: bad}))
    with pytest.raises((TypeError, ValueError), match="tolerance"):
        run_appraisal({**packet(), "tolerance": bad})
    with pytest.raises((TypeError, ValueError), match="submitted"):
        run_appraisal(packet(submitted={"combined": bad}))


def test_missing_strength_in_all_cases_is_refused():
    cases = [{k: v for k, v in CASE.items() if k != "Pc"} for _ in range(2)]
    cases[1]["name"] = "second"
    with pytest.raises(ValueError, match="missing required field 'Pc'"):
        run_appraisal(packet(*cases))


@pytest.mark.parametrize("change", [{"name": " "}, {"axial": np.array("compression")}])
def test_case_requires_nonblank_name_and_text_axial_mode(change):
    with pytest.raises(ValueError):
        run_appraisal(packet(**change))
