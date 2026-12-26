"""Descriptive digest mirror equality (issue 2120, item 4).

``input_descriptor.physical_input_sha256`` repeats a digest already held in the
case's evidence list. These synthetic checks require the mirror to equal that
evidence; they establish no engineering authority.
"""

import copy
import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.ansys.analysis_records import validate_case

MANIFEST = (Path(__file__).resolve().parents[2]
            / "examples/ansys/analysis-evidence/manifest.json")
OTHER = "0" * 64


def _cases():
    return json.loads(MANIFEST.read_text(encoding="utf-8"))["cases"]


def _case(role="input"):
    """First committed case whose mirror equals evidence with ``role``."""
    for case in _cases():
        mirror = case["input_descriptor"].get("physical_input_sha256")
        if any(e["sha256"] == mirror and e["role"] == role for e in case["evidence"]):
            return copy.deepcopy(case)
    raise AssertionError("no committed case for role " + role)


def test_every_committed_mirror_still_validates():
    checked = 0
    for case in _cases():
        validate_case(case)
        checked += "physical_input_sha256" in case["input_descriptor"]
    assert checked == 8


@pytest.mark.parametrize("role", ["input", "source"])
def test_mirror_differing_from_evidence_is_refused(role):
    case = _case(role)
    case["input_descriptor"]["physical_input_sha256"] = OTHER
    with pytest.raises(ValueError, match="physical input digest"):
        validate_case(case)


def test_evidence_changed_under_unchanged_mirror_is_refused():
    case = _case("input")
    for item in case["evidence"]:
        if item["role"] == "input":
            item["sha256"] = OTHER
    with pytest.raises(ValueError, match="physical input digest"):
        validate_case(case)


def test_second_input_with_other_digest_is_refused():
    case = _case("input")
    case["evidence"].append({"id": "extra.inp", "sha256": OTHER,
                             "role": "input", "required": True})
    with pytest.raises(ValueError, match="physical input digest"):
        validate_case(case)


def test_mirror_matching_only_a_log_is_refused():
    case = _case("input")
    mirror = case["input_descriptor"]["physical_input_sha256"]
    for item in case["evidence"]:
        if item["sha256"] == mirror:
            item["role"] = "log"
    with pytest.raises(ValueError, match="physical input digest"):
        validate_case(case)


@pytest.mark.parametrize("bad", [
    None, True, np.bool_(True), 0, np.int32(0), float("nan"), 1j, b"0" * 64,
    "", "  ", "UNKNOWN", OTHER.upper(), OTHER[:-1], OTHER + "0", " " + OTHER[1:],
])
def test_malformed_mirror_is_refused(bad):
    case = _case("input")
    case["input_descriptor"]["physical_input_sha256"] = bad
    with pytest.raises(ValueError, match="physical input digest"):
        validate_case(case)


def test_unknown_mirror_and_absent_mirror_remain_allowed():
    case = _case("input")
    case["input_descriptor"]["physical_input_sha256"] = "unknown"
    validate_case(case)
    del case["input_descriptor"]["physical_input_sha256"]
    validate_case(case)
