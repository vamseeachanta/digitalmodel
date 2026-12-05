"""Committed GTM comparison matrices agree with the demo 04 results JSON.

No code writes ``vessel_comparison_matrix.json`` or
``structure_comparison_matrix.json``; both are hand-maintained summaries of the
cached demo results.  These checks derive the demo 04 fields from
``demo_04_shallow_pipelay_results.json`` and compare them cell by cell so a
results refresh that is not carried into the matrices fails here.

Derivation rules (pass means any status other than ``NO_GO``):

- ``go_nogo_matrix[pipe]["<depth>m"]`` is the case ``overall_status``.
- ``cases_pass`` counts cases whose status is not ``NO_GO``.
- ``pass_rate_pct`` is ``100 * cases_pass / cases_total`` rounded to 0.1.
- ``max_pipe_size_by_depth["<depth>m"]`` is the largest pipe size whose status
  at that depth is not ``NO_GO``; ``None`` when every size is ``NO_GO``.
- ``limiting_factor`` is the ``governing_check`` of the case with the highest
  ``max_utilisation`` among cases not ``NO_GO`` (see ``_limiting_factor``).
- ``overall_score`` totals equal the single demo 04 capability of each vessel.
- Structure matrix ``min_tension_by_pipe[pipe]`` is the minimum ``T_top_te``
  over that pipe's cases not ``NO_GO``.
- The ``plv_comparison`` summary states the Shallow Water Barge GO and MARGINAL
  counts as ``"<n> GO and <m> MARGINAL"``.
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


def _limiting_factor(cases, util_key, check_key):
    # Rule: limiting_factor is the governing check of the case closest to its
    # limit, i.e. the highest max_utilisation among cases whose status is not
    # NO_GO (NO_GO cases are outside the vessel's capability, so they do not
    # define what limits it). Ties must agree on a single governing check.
    # "Most frequent governing check" was rejected: it ranks checks by case
    # count rather than by margin to the limit.
    feasible = [c for c in cases if c["overall_status"] != "NO_GO"]
    top = max(c[util_key] for c in feasible)
    checks = {c[check_key] for c in feasible if c[util_key] == top}
    assert len(checks) == 1, checks
    return checks.pop()


def _expected_by_vessel():
    results = _load(DEMO_04)
    out = {}
    cases_by_vessel = {}
    for case in results["cases"]:
        cases_by_vessel.setdefault(case["vessel_name"], []).append(case)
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
        cases = cases_by_vessel[name]
        min_tension = {}
        for c in cases:
            if c["overall_status"] != "NO_GO":
                prior = min_tension.get(c["pipe_size"], c["T_top_te"])
                min_tension[c["pipe_size"]] = min(prior, c["T_top_te"])
        expected[name] = {
            "go_nogo_matrix": grid,
            "cases_pass": passed,
            "cases_total": len(statuses),
            "pass_rate_pct": round(100.0 * passed / len(statuses), 1),
            "max_pipe_size_by_depth": max_pipe,
            "limiting_factor": _limiting_factor(cases, "max_utilisation", "governing_check"),
            "min_tension_by_pipe": min_tension,
            "n_go": statuses.count("GO"),
            "n_marginal": statuses.count("MARGINAL"),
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
    [
        "go_nogo_matrix",
        "cases_pass",
        "cases_total",
        "pass_rate_pct",
        "max_pipe_size_by_depth",
        "limiting_factor",
    ],
)
def test_vessel_matrix_demo_04_field_matches_results(vessel, field):
    entry = _vessel_matrix_entries()[vessel]
    assert entry[field] == EXPECTED[vessel][field]


@pytest.mark.parametrize("vessel", sorted(EXPECTED))
def test_vessel_matrix_demo_04_overall_score_matches_results(vessel):
    # Both demo 04 vessels carry only the demo 04 capability.
    vessels = _load("vessel_comparison_matrix.json")["vessels"]
    matrix_vessel = next(v for v in vessels if v["name"] == vessel)
    assert len(matrix_vessel["capabilities"]) == 1
    score = matrix_vessel["overall_score"]
    exp = EXPECTED[vessel]
    assert score["total_cases"] == exp["cases_total"]
    assert score["total_pass"] == exp["cases_pass"]
    assert score["pass_rate_pct"] == exp["pass_rate_pct"]


@pytest.mark.parametrize("vessel", sorted(EXPECTED))
@pytest.mark.parametrize("field", ["max_pipe_size_by_depth", "min_tension_by_pipe"])
def test_structure_matrix_demo_04_field_matches_results(vessel, field):
    entry = _structure_matrix_entries()[vessel]
    assert entry[field] == EXPECTED[vessel][field]


def test_plv_head_to_head_summary_states_barge_go_and_marginal_counts():
    barge = EXPECTED["Shallow Water Barge"]
    h2h = _load("vessel_comparison_matrix.json")["head_to_head"]["plv_comparison"]
    summary = h2h["Large PLV vs Shallow Water Barge"]["summary"]
    assert f"{barge['n_go']} GO and {barge['n_marginal']} MARGINAL" in summary
    if barge["n_marginal"]:
        assert "100% GO" not in summary
