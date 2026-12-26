"""Offline arithmetic and evidence checks for the AIC-13 CFD catalogue (issue #5855)."""

from pathlib import Path
import re

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / "docs/research/ai-compute-infrastructure/aic-13-cfd-catalogue-chip-server"
DOCUMENT = BASE.with_suffix(".md")
RECORDS = BASE.with_suffix(".records.yaml")
SOURCES = BASE.with_suffix(".sources.yaml")
CASE_MATRIX = ROOT / "docs/domains/cfd/cfd-programme-2026-12-cases.yaml"
UNTIMED = {"CS-06"}  # deferred two-phase immersion: no solver, no estimate


def _load(path):
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _grids(mesh):
    """Million-cell grid sizes written before 'M cells' in a records mesh string."""
    head = mesh.split("M cells")[0]
    return [float(x) for x in re.findall(r"\d+(?:\.\d+)?", head)]


def _problems():
    return _load(RECORDS)["problems"]


def _inputs(problem, matrix):
    """Kernel, grids (million cells) and steps: HT rows from the case matrix [R2], CS rows from the record."""
    if problem["existing_case"]:
        case = next(c for c in matrix["cases"] if c["id"] == problem["case_id"])
        steps = case["iterations_or_steps"]
        assert not isinstance(steps, list) or len(set(steps)) == 1, problem["case_id"]
        steps = steps[0] if isinstance(steps, list) else steps
        return case["kernel"], case["cells_million"], steps
    for key in ("kernel", "mesh", "iterations"):
        assert problem.get(key), f"{problem['case_id']}: timed row lacks {key}"
    return problem["kernel"], _grids(problem["mesh"]), problem["iterations"]


def test_every_row_is_timed_except_cs06():
    ids = [p["case_id"] for p in _problems()]
    assert len(ids) == 14 and len(set(ids)) == 14
    untimed = {p["case_id"] for p in _problems() if p.get("run_hours_m3") is None}
    assert untimed == UNTIMED


@pytest.mark.parametrize(
    "problem",
    [p for p in _problems() if p["case_id"] not in UNTIMED],
    ids=lambda p: p["case_id"],
)
def test_hours_memory_and_effort_follow_case_matrix(problem):
    matrix = _load(CASE_MATRIX)
    kernel, grids, steps = _inputs(problem, matrix)
    rate = matrix["rates_microseconds_per_cell_iteration"][kernel]["M3"]
    hours = sum(grids) * steps * rate / 3600  # unrounded, for the band
    assert problem["run_hours_m3"] == pytest.approx(round(hours, 1))
    if not problem["existing_case"]:
        gb_per_m = matrix["memory_gb_per_million_cells"][kernel]
        assert problem["memory_gb_largest"] == pytest.approx(max(grids) * gb_per_m)
    band = effort_band(hours)
    if problem.get("effort_raised_by"):
        # Documented set-up or solver needs may raise the effort, never lower it.
        assert ORDER[problem["effort"]] >= ORDER[band]
    else:
        assert problem["effort"] == band


ORDER = {"S": 0, "M": 1, "L": 2}


def effort_band(hours):
    """Effort from M3 hours, records notes: S under 5, M 5 to 25, L over 25."""
    if hours < 5:
        return "S"
    if hours <= 25:
        return "M"
    return "L"


@pytest.mark.parametrize(
    "hours, label",
    [(4.999, "S"), (5.0, "M"), (25.0, "M"), (25.001, "L"), (140.9722, "L")],
)
def test_effort_band_boundaries(hours, label):
    assert effort_band(hours) == label


def test_effort_labels_are_valid():
    for problem in _load(RECORDS)["problems"]:
        assert problem["effort"] in ORDER, problem["case_id"]
        reason = problem.get("effort_raised_by")
        assert reason is None or (isinstance(reason, str) and reason.strip())


def test_withdrawn_sources_are_not_validation_evidence():
    withdrawn = {s["id"] for s in _load(SOURCES)["sources"] if s["status"] == "withdrawn"}
    assert "C20" in withdrawn
    for problem in _load(RECORDS)["problems"]:
        for sid in withdrawn:
            assert f"[{sid}]" not in problem.get("validation", "")
            assert f"[{sid}]" not in problem.get("inputs", "")


def test_ocp_flow_points_include_rated_flow():
    kpis = " ".join(_load(RECORDS)["common_kpis"])
    assert "including 100 %" in kpis
    text = DOCUMENT.read_text(encoding="utf-8")
    assert "including 100 % of rated flow" in text


def test_no_full_class_step_from_seven_kelvin():
    text = DOCUMENT.read_text(encoding="utf-8")
    margin = 1400 * 0.005
    assert margin == pytest.approx(7.0)
    assert 32 + margin < 40
    assert "raise the coolant temperature by one ASHRAE step" not in text


HT03_RESULTS = ROOT / "docs/domains/cfd/runs/ht-03-micro-channel/results/results.json"


def test_ht03_plenum_losses_are_not_added_twice():
    import json

    runs = json.loads(HT03_RESULTS.read_text(encoding="utf-8"))["runs"]
    fine = next(r for r in runs if r["grid"] == "fine" and r["Re"] == 890)
    total = fine["dp_total_bar"] * 1e5
    assert total == pytest.approx(fine["dp_channel_Pa"] + fine["dp_plenum_Pa"])
    measured = fine["dp_measured_bar"] * 1e5
    assert 100 * (total / measured - 1) == pytest.approx(29.33, abs=0.01)
    text = DOCUMENT.read_text(encoding="utf-8")
    assert "after the plenum losses are added" not in text
    assert "replace the analytical loss terms" in text
