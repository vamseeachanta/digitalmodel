"""Committed GTM comparison matrices agree with the demo 04 results JSON.

Both matrices retain hand-maintained summaries of the cached demo results.
The vessel suitability demo refreshes only the separate ``suitability`` section
of ``vessel_comparison_matrix.json``. These checks derive the demo 04 fields from
``demo_04_shallow_pipelay_results.json`` and compare them cell by cell so a
results refresh that is not carried into the matrices fails here.

Derivation rules (pass means any status other than ``NO_GO``):

- ``go_nogo_matrix[pipe]["<depth>m"]`` is the case ``overall_status``.
- ``cases_pass`` counts cases whose status is not ``NO_GO``.
- ``pass_rate_pct`` is ``100 * cases_pass / cases_total`` rounded to 0.1.
- ``max_pipe_size_by_depth["<depth>m"]`` is the largest pipe size whose status
  at that depth is not ``NO_GO``; ``None`` when every size is ``NO_GO``.
"""

import json
from pathlib import Path

import pytest

RESULTS = Path(__file__).resolve().parents[2] / "examples" / "demos" / "gtm" / "results"
DEMO_04 = "demo_04_shallow_pipelay_results.json"


def _load(name):
    return json.loads((RESULTS / name).read_text(encoding="utf-8"))


def _pipe_inches(size):
    return float(size.removesuffix("in"))


def _expected_by_vessel():
    results = _load(DEMO_04)
    out = {}
    for case in results["cases"]:
        vessel = out.setdefault(case["vessel_name"], {})
        vessel.setdefault(case["pipe_size"], {})[f"{case['water_depth_m']}m"] = case[
            "overall_status"
        ]
    expected = {}
    for name, grid in out.items():
        statuses = [s for row in grid.values() for s in row.values()]
        passed = sum(s != "NO_GO" for s in statuses)
        depths = {d for row in grid.values() for d in row}
        max_pipe = {}
        for depth in sorted(depths, key=lambda d: float(d.removesuffix("m"))):
            ok = [p for p, row in grid.items() if row.get(depth, "NO_GO") != "NO_GO"]
            max_pipe[depth] = max(ok, key=_pipe_inches) if ok else None
        expected[name] = {
            "go_nogo_matrix": grid,
            "cases_pass": passed,
            "cases_total": len(statuses),
            "pass_rate_pct": round(100.0 * passed / len(statuses), 1),
            "max_pipe_size_by_depth": max_pipe,
        }
    return expected


EXPECTED = _expected_by_vessel()


def _vessel_matrix_entries():
    entries = {}
    for vessel in _load("vessel_comparison_matrix.json")["vessels"]:
        for cap in vessel["capabilities"].values():
            if cap.get("_source") == DEMO_04:
                entries[vessel["name"]] = cap
    return entries


def _structure_matrix_entries():
    for comp in _load("structure_comparison_matrix.json")["comparisons"]:
        if comp.get("demo_source") == "demo_04":
            return comp["by_vessel"]
    return {}


def test_matrices_cover_the_demo_04_vessels():
    assert set(_vessel_matrix_entries()) == set(EXPECTED)
    assert set(_structure_matrix_entries()) == set(EXPECTED)


@pytest.mark.parametrize("vessel", sorted(EXPECTED))
@pytest.mark.parametrize(
    "field",
    ["go_nogo_matrix", "cases_pass", "cases_total", "pass_rate_pct", "max_pipe_size_by_depth"],
)
def test_vessel_matrix_demo_04_field_matches_results(vessel, field):
    entry = _vessel_matrix_entries()[vessel]
    assert entry[field] == EXPECTED[vessel][field]


@pytest.mark.parametrize("vessel", sorted(EXPECTED))
def test_structure_matrix_demo_04_max_pipe_size_matches_results(vessel):
    entry = _structure_matrix_entries()[vessel]
    assert entry["max_pipe_size_by_depth"] == EXPECTED[vessel]["max_pipe_size_by_depth"]
