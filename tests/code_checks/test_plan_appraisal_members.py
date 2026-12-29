"""API RP 2A-WSD member checks through the plan-appraisal runner (#5945)."""

import copy
import datetime
import re

import numpy as np
import pytest

from digitalmodel.code_checks.plan_appraisal import run_appraisal
from digitalmodel.code_checks.plan_appraisal_report import appraisal_markdown
from digitalmodel.structural.jacket_topside.member_checks import (
    MemberLoads,
    TubularSection,
    member_checks,
)

# D/t = 24 <= 1500/Fy, so Fb = 0.75 Fy = 27 ksi; kL = 0, so Fa = Fy / (5/3) = 21.6 ksi.
MEMBER = {"diameter": 24.0, "t": 1.0, "Fy": 36.0, "E": 29000.0}
CASE = {"name": "storm", "fa": 8.64, "fb": 10.8, "hydrostatic_pressure": 0.0}


def packet(**case):
    return {"code": "API-RP-2A-WSD", "member": dict(MEMBER),
            "load_cases": [{**CASE, **case}]}  # fmt: skip


def rows(result):
    return {r["check"]: r for r in result["checks"]}


def test_hand_worked_compression_member_passes():
    result = run_appraisal(packet())
    by_check = rows(result)
    assert set(by_check) == {"axial_compression", "bending", "combined",
                             "hydrostatic_collapse", "axial_pressure"}  # fmt: skip
    assert by_check["axial_compression"]["capacity"] == pytest.approx(21.6, rel=1e-12)
    assert by_check["axial_compression"]["utilization"] == pytest.approx(0.4, rel=1e-12)
    assert by_check["bending"]["capacity"] == pytest.approx(27.0, rel=1e-12)
    assert by_check["bending"]["utilization"] == pytest.approx(0.4, rel=1e-12)
    # Eq. 3.3.1-2: 8.64/21.6 + 10.8/27 = 0.8 governs Eq. 3.3.1-1: 0.4 + 0.85 x 0.4 = 0.74.
    assert by_check["combined"]["utilization"] == pytest.approx(0.8, rel=1e-12)
    assert by_check["combined"]["demand"] is None
    assert result["governing"]["check"] == "combined"
    assert (result["passes"], result["code_pass"]) == (True, True)
    assert result["code"] == "API-RP-2A-WSD"


def test_bending_overstress_fails_and_governs():
    result = run_appraisal(packet(fb=29.7))  # 29.7 / 27 = 1.1
    by_check = rows(result)
    assert by_check["bending"]["utilization"] == pytest.approx(1.1, rel=1e-12)
    assert by_check["bending"]["passes"] is False
    # 0.4 + 1.1 = 1.5 beats 0.4 + 0.85 x 1.1 = 1.335.
    assert result["governing"]["utilization"] == pytest.approx(1.5, rel=1e-12)
    assert (result["passes"], result["code_pass"]) == (False, False)


def test_tension_member_uses_tension_checks():
    by_check = rows(run_appraisal(packet(axial="tension")))
    assert "axial_compression" not in by_check
    assert by_check["axial_tension"]["utilization"] == pytest.approx(0.4, rel=1e-12)
    assert by_check["combined"]["utilization"] == pytest.approx(0.8, rel=1e-12)


def test_missing_pressure_is_not_evaluated_not_passed():
    case = dict(CASE)
    del case["hydrostatic_pressure"]
    result = run_appraisal({**packet(), "load_cases": [case]})
    assert rows(result)["hydrostatic_collapse"]["utilization"] is None
    assert (result["passes"], result["code_pass"]) == (None, None)
    assert "not determined" in appraisal_markdown(result)
    failing = run_appraisal({**packet(), "load_cases": [{**case, "fb": 29.7}]})
    assert failing["passes"] is False


def test_submitted_ratios_compared():
    result = run_appraisal(packet(submitted={"combined": 0.8, "bending": 0.45}))
    by_check = rows(result)
    assert by_check["combined"]["discrepancy"] is False
    assert by_check["bending"]["discrepancy"] is True
    assert by_check["bending"]["delta"] == pytest.approx(0.05, rel=1e-9)
    assert (result["discrepancies"], result["submission_agrees"]) == (1, False)


def test_submitted_ratio_on_unevaluated_check_is_undetermined():
    case = {k: v for k, v in CASE.items() if k != "hydrostatic_pressure"}
    case["submitted"] = {"hydrostatic_collapse": 0.3, "bending": 0.4}
    result = run_appraisal({**packet(), "load_cases": [case]})
    # Ratios were submitted, so the comparison is not "nothing to compare".
    assert (result["submitted_checks"], result["submission_agrees"]) == (2, None)
    assert rows(result)["hydrostatic_collapse"]["discrepancy"] is None
    report = appraisal_markdown(result)
    assert ("- Submission agrees: not determined (utilisation not computed for "
            "storm / hydrostatic_collapse)") in report  # fmt: skip
    assert "no submitted ratios to compare" not in report
    # code_pass is None because utilisations are missing, not because of the basis.
    assert "not assessed" not in report
    assert "- Code pass: not determined (utilisation not computed for" in report


def test_only_unevaluated_ratio_submitted_reads_not_determined():
    case = {k: v for k, v in CASE.items() if k != "hydrostatic_pressure"}
    case["submitted"] = {"hydrostatic_collapse": 0.3}
    result = run_appraisal({**packet(), "load_cases": [case]})
    assert result["submission_agrees"] is None
    report = appraisal_markdown(result)
    assert "- Submission agrees: not determined (utilisation not computed for" in report


def test_no_submitted_ratios_reads_nothing_to_compare():
    result = run_appraisal(packet())
    assert result["submission_agrees"] is None
    assert "- Submission agrees: no submitted ratios to compare" in (
        appraisal_markdown(result)
    )


@pytest.mark.parametrize(
    "fb, declared, tol",
    [(10.8, "0.404", 0.01), (10.8, "0.3996", 0.001)],  # bending 10.8 / 27 = 0.4
)
def test_ratio_exactly_at_tolerance_agrees(fb, declared, tol):
    # |0.404 - 0.4| = 0.004 = 0.01 x 0.4 and |0.3996 - 0.4| = 0.0004 = 0.001 x 0.4:
    # exactly at the limit, which is not "more than" it.
    pk = {**packet(fb=fb, submitted={"bending": float(declared)}), "tolerance": tol}
    result = run_appraisal(pk)
    assert rows(result)["bending"]["discrepancy"] is False
    assert result["submission_agrees"] is True


def test_tolerance_walls_sweep():
    from decimal import Decimal

    from digitalmodel.code_checks.plan_appraisal_members import _row
    from digitalmodel.structural.jacket_topside.member_checks import MemberCheckResult

    flagged_wall = flagged_out = 0
    for k in range(1, 1501):
        uc = Decimal(k) / 1000
        result = MemberCheckResult("bending", float(uc), 1.0, float(uc), True)
        for sign in (1, -1):
            wall = float(uc * (1 + sign * Decimal("0.01")))
            out = float(uc * (1 + sign * Decimal("0.010001")))
            flagged_wall += _row("c", "bending", result, wall, 0.01)["discrepancy"]
            flagged_out += _row("c", "bending", result, out, 0.01)["discrepancy"]
    assert (flagged_wall, flagged_out) == (0, 3000)


def test_pressure_inputs_pass_through_to_calculator():
    extra = {"hydrostatic_pressure": 0.1, "unstiffened_length": 240.0,
             "sf_axial_compression": 1.67}  # fmt: skip
    by_check = rows(run_appraisal(packet(**extra)))
    direct = member_checks(
        TubularSection(24.0, 1.0, 36.0, 29000.0, 0.0),
        MemberLoads(fa=8.64, fb=10.8, **extra),
    )
    for check in ("hydrostatic_collapse", "axial_pressure"):
        assert by_check[check]["utilization"] == direct[check].unity_check


def test_numpy_integer_inputs_match_floats():
    pk = packet(fa=np.float32(8.0), fb=np.int32(10))
    pk["member"] = {"diameter": np.int32(24), "t": np.int64(1), "Fy": np.int32(36),
                    "E": np.int32(29000), "effective_length": np.int32(120)}  # fmt: skip
    ref = packet(fa=8.0, fb=10.0)
    ref["member"] = {**MEMBER, "effective_length": 120.0}
    assert run_appraisal(pk)["checks"] == run_appraisal(ref)["checks"]


def test_code_is_case_insensitive_and_report_renders():
    result = run_appraisal({**packet(), "code": " api-rp-2a-wsd "})
    text = appraisal_markdown(result)
    assert "API-RP-2A-WSD" in text and "Sec. 3.3.1" in text


BAD = [True, np.bool_(True), None, float("nan"), float("inf"), "36", complex(36, 0),
       np.ma.masked, datetime.timedelta(1), datetime.datetime(2026, 1, 1), -1.0]  # fmt: skip


@pytest.mark.parametrize("value", BAD, ids=repr)
@pytest.mark.parametrize("where,key", [("member", "diameter"), ("member", "t"),
                                       ("member", "Fy"), ("member", "E"),
                                       ("case", "unstiffened_length"),
                                       ("member", "effective_length"), ("case", "fa"),
                                       ("case", "fb"), ("case", "Cm"),
                                       ("case", "hydrostatic_pressure"),
                                       ("case", "sf_axial_compression"),
                                       ("packet", "tolerance")])  # fmt: skip
def test_bad_numbers_refused(where, key, value):
    pk = packet()
    block = {"member": pk["member"], "case": pk["load_cases"][0], "packet": pk}[where]
    block[key] = value
    with pytest.raises((TypeError, ValueError), match=rf"(^|\.){re.escape(key)} must"):
        run_appraisal(pk)


@pytest.mark.parametrize("mutate,field", [
    (lambda p: p["member"].pop("Fy"), "Fy"),
    (lambda p: p["load_cases"][0].pop("fa"), "fa"),
    (lambda p: p["member"].update(Fy_typo=36.0), "Fy_typo"),
    (lambda p: p["load_cases"][0].update(axial="Tension"), "axial"),
    (lambda p: p["load_cases"][0].update(axial=None), "axial"),
    (lambda p: p["load_cases"][0].update(one_third_increase=1), "one_third_increase"),
    (lambda p: p["load_cases"][0].update(one_third_increase="yes"), "one_third_increase"),
    (lambda p: p["load_cases"][0].update(name=None), "text name"),
    (lambda p: p["load_cases"][0].update(submitted={"axial_tension": 0.4}), "axial_tension"),
    (lambda p: p["load_cases"][0].update(submitted={"bending": float("nan")}), "bending"),
    (lambda p: p["load_cases"][0].update(submitted=None), "submitted"),
    (lambda p: p.update(load_cases=[]), "load_cases"),
    (lambda p: p.update(member=None), "member"),
    (lambda p: p.update(pipe={}), "pipe"),
])  # fmt: skip
def test_malformed_packets_refused(mutate, field):
    pk = copy.deepcopy(packet())
    mutate(pk)
    with pytest.raises((TypeError, ValueError), match=re.escape(field)):
        run_appraisal(pk)
