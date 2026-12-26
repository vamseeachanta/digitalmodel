"""Issue 2520: G2 statics checks and G5 report traceability keep their own records.

A G2 or G5 gate marked PASS must list its own checks, each with a criterion,
a disposition and a PASS status. Each malformed record below is signed and
approved where it serialises; a NaN or NumPy value leaves it unapproved, and the
gate check (B3) still refuses it first, before signature checks. These are logical admission
contract tests (agent-pack.md section 5, AQG r0); no engineering value or
native qualification is claimed.
"""

import math

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex import parallel_runner as runner
from digitalmodel.solvers.orcaflex.qa_admission import AdmissionRefused
from tests.solvers.orcaflex.qa_fixtures import make_qa

CASE = {"case_id": "control", "analysis": "statics"}
GOOD = {"criterion": "synthetic criterion", "disposition": "synthetic disposition",
        "status": "PASS"}


def admit(tmp_path, gate=None, gate_record=None):
    """Sign a record whose ``gate`` is ``gate_record``, then submit it once."""
    overrides = {gate: gate_record} if gate else None
    qa = make_qa([CASE], tmp_path, gate_overrides=overrides)
    return runner.check_cases([CASE], qa=qa, expected_dll="test-version")[0]


def test_control_keeps_its_own_statics_and_traceability_checks(tmp_path):
    qa = make_qa([CASE], tmp_path)
    gates = qa.requests["control"].record["gates"]
    assert gates["G2"]["checks"][0]["criterion"] == "synthetic statics criterion"
    assert gates["G5"]["checks"][0]["disposition"] == "synthetic traceability disposition"
    assert admit(tmp_path) == [CASE]


@pytest.mark.parametrize("gate", ("G2", "G5"))
def test_well_formed_check_register_is_admitted(tmp_path, gate):
    assert admit(tmp_path, gate, {"status": "PASS", "checks": [GOOD, GOOD]}) == [CASE]


@pytest.mark.parametrize("gate", ("G2", "G5"))
@pytest.mark.parametrize("checks", (
    "missing", [], None, "criterion", GOOD, (GOOD,), [[GOOD]], ["PASS"], [None],
))
def test_pass_gate_without_a_check_register_is_refused(tmp_path, gate, checks):
    record = {"status": "PASS"}
    if checks != "missing":
        record["checks"] = checks
    with pytest.raises(AdmissionRefused, match="B3") as exc:
        admit(tmp_path, gate, record)
    assert gate in str(exc.value)


@pytest.mark.parametrize("gate", ("G2", "G5"))
@pytest.mark.parametrize("field", ("criterion", "disposition", "status"))
@pytest.mark.parametrize("value", (
    "missing", "", "   ", None, True, np.bool_(True), 1, np.int32(1), math.nan,
    np.float64("nan"), 1.5, ["text"], {"text": "x"},
))
def test_each_check_needs_its_own_criterion_disposition_and_pass(tmp_path, gate, field, value):
    check = dict(GOOD)
    if value == "missing":
        del check[field]
    else:
        check[field] = value
    with pytest.raises(AdmissionRefused, match="B3"):
        admit(tmp_path, gate, {"status": "PASS", "checks": [GOOD, check]})


@pytest.mark.parametrize("gate", ("G2", "G5"))
@pytest.mark.parametrize("status", ("FAIL", "NOT_RUN", "NOT_APPLICABLE", "pass"))
def test_one_non_passing_check_refuses_the_gate(tmp_path, gate, status):
    with pytest.raises(AdmissionRefused, match="B3"):
        admit(tmp_path, gate, {"status": "PASS", "checks": [GOOD, dict(GOOD, status=status)]})


@pytest.mark.parametrize("gate", ("G2", "G5"))
@pytest.mark.parametrize("status", (np.array(["PASS"]), np.array(["PASS", "FAIL"])))
@pytest.mark.parametrize("level", ("gate", "check"))
def test_array_status_is_refused_before_signature_checks(tmp_path, gate, status, level):
    record = {"status": "PASS", "checks": [dict(GOOD)]}
    target = record if level == "gate" else record["checks"][0]
    target["status"] = status
    with pytest.raises(AdmissionRefused, match="B3"):
        admit(tmp_path, gate, record)


@pytest.mark.parametrize("gate", ("G2", "G5"))
def test_explained_not_applicable_needs_no_check_register(tmp_path, gate):
    record = {"status": "NOT_APPLICABLE", "reason": "No issued report"}
    assert admit(tmp_path, gate, record) == [CASE]
