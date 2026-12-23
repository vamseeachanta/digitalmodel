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


def _load(path):
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _grids(mesh):
    """Million-cell grid sizes written before 'M cells' in a records mesh string."""
    head = mesh.split("M cells")[0]
    return [float(x) for x in re.findall(r"\d+(?:\.\d+)?", head)]


def _proposed():
    return [p for p in _load(RECORDS)["problems"] if p.get("kernel")]


@pytest.mark.parametrize("problem", _proposed(), ids=lambda p: p["case_id"])
def test_hours_memory_and_effort_follow_case_matrix(problem):
    matrix = _load(CASE_MATRIX)
    kernel = problem["kernel"]
    rate = matrix["rates_microseconds_per_cell_iteration"][kernel]["M3"]
    gb_per_m = matrix["memory_gb_per_million_cells"][kernel]
    grids = _grids(problem["mesh"])
    hours = sum(grids) * problem["iterations"] * rate / 3600
    assert problem["run_hours_m3"] == pytest.approx(round(hours, 1))
    assert problem["memory_gb_largest"] == pytest.approx(max(grids) * gb_per_m)
    if hours < 5:
        assert problem["effort"] == "S"
    else:
        assert problem["effort"] != "S"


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
