"""Public citation and project applicability checks for offshore pipelines."""

import json
import runpy
from pathlib import Path

import pytest
from jsonschema import Draft202012Validator

ROOT = Path(__file__).resolve().parents[2] / "docs/domains/regulatory"


def read(name):
    return json.loads((ROOT / f"{name}.json").read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def check():
    return runpy.run_path(str(ROOT / "check_trace.py"))["check_trace"]


@pytest.mark.parametrize("country", ["canada", "uk", "norway", "brazil"])
def test_public_drafts(check, country):
    trace = read(country)
    Draft202012Validator(read("schema")).validate(trace)
    check(trace)
    assert trace["location"] == trace["assessment_date"] == "not established"
    assert all(row["status"] == "unresolved" for row in trace["records"])


def project():
    trace = read("uk")
    trace.update(location="UK North Sea", assessment_date="2025-03-01")
    trace["records"][0]["status"] = "candidate"
    return trace


@pytest.mark.parametrize("key", ["location", "assessment_date"])
def test_each_input_required_for_candidate(check, key):
    trace = project()
    check(trace)
    trace[key] = "not established"
    with pytest.raises(ValueError):
        check(trace)
    del trace[key]
    with pytest.raises(ValueError):
        check(trace)


def test_no_backdating(check):
    trace = project()
    trace["assessment_date"] = "1996-04-10"  # SI 1996/825 reg 1
    with pytest.raises(ValueError):
        check(trace)


@pytest.mark.parametrize(
    "change",
    [
        {"edition": "latest"},
        {"cited_code": "DNV-ST-F101"},
        {"source_url": "file:///example"},
        {"retrieved_at": "2026-02-30T00:00:00Z"},
        {"effective_date": "2025-02-30"},
        {"reviewer": " "},
    ],
)
def test_invalid_evidence(check, change):
    trace = read("canada")
    assert trace["records"][0]["edition"] == "M87"  # SOR/96-118 s 62(3)
    trace["records"][0].update(change)
    with pytest.raises(ValueError):
        check(trace)


def test_proposal_is_never_in_force(check):
    trace = read("brazil")
    proposal = next(r for r in trace["records"] if r["source_status"] == "proposed")
    proposal.update(source_status="in_force", effective_date="2026-01-01")
    with pytest.raises(ValueError):
        check(trace)


def test_no_numerical_approval(check):
    trace = project()
    trace["numerical_result"] = "pass"
    check(trace)
    assert trace["records"][0]["status"] == "candidate"
    trace["records"][0]["status"] = "approved"
    with pytest.raises(ValueError):
        check(trace)


def test_missing_accord_record(check):
    trace = read("canada")
    trace["records"].pop()
    with pytest.raises(ValueError):
        check(trace)


@pytest.mark.parametrize(
    "country, identifier, change",
    [
        ("norway", "steel", {"edition": "2026"}),
        ("uk", "psr-guidance", {"cited_code": "DNV-ST-F101"}),
        ("brazil", "sgso-consultation", {"effective_date": "2028-01-01"}),
        ("brazil", "sgso-consultation", {"status": "candidate"}),
        ("canada", "nl-accord", {"edition": "2023"}),
        ("canada", "ns-accord", {"source_url": "https://example.org/regulation"}),
    ],
)
def test_preserve_public_citations(check, country, identifier, change):
    trace = read(country)
    trace.update(location="offshore test segment", assessment_date="2025-06-01")
    next(r for r in trace["records"] if r["id"] == identifier).update(change)
    with pytest.raises(ValueError):
        check(trace)


def test_date_and_location_do_not_replace_effective_date(check):
    trace = project()
    trace["records"][0]["effective_date"] = "not established"
    with pytest.raises(ValueError):
        check(trace)
