"""Committed GTM comparison matrices agree with the demo 02, 03 and 05 results JSON.

Sibling of ``test_gtm_demo04_comparison_matrices.py``.  Both matrix files are
hand-maintained summaries of the cached demo results; these checks derive the
fields below from the results JSON and compare them cell by cell.

Derivation rules (pass means any status other than ``NO_GO``; demos 03 and 05
use the cases at ``metadata.reference_hs_m``):

- ``go_nogo_matrix[structure]["<depth>m"]`` is the case ``overall_status``.
- ``cases_pass``, ``cases_total`` and ``pass_rate_pct`` (rounded to 0.1) count
  those cases.
- ``max_structure_mass_te_by_depth`` (demo 03) and ``max_jumper_length_m_by_depth``
  (demo 05) are the largest ``mass_te`` / ``length_m`` that passes at that depth.
- ``limiting_factor`` starts with the governing phase of the case with the
  highest ``max_utilisation`` among cases not ``NO_GO`` (see ``_limiting_factor``);
  case, ``_`` and ``-`` are ignored in the comparison.
- ``overall_score`` totals are the sums over the vessel's capabilities.
- Structure matrix ``pass_count_by_structure`` and ``max_depth_by_structure``
  (deepest passing depth, ``None`` when none passes) for demos 03 and 05.
- Structure matrix demo 02 ``min_wt_by_code`` equals results
  ``min_wall_thickness`` and ``most_conservative_code_by_pipe`` equals results
  ``weight_penalty[pipe]["most_conservative"]``; results labels map to matrix
  keys by ``6"`` -> ``6in`` and spaces -> ``-`` (``API RP 1111`` -> ``API-RP-1111``).

Not checked, because the results do not state them directly: demo 03
``crane_util_at_1500m``, demo 05 ``crane_util_at_2000m``, demo 01
``max_allowable_span_by_current`` and ``viv_onset_span_by_pipe``, and demo 02
``weight_penalty_pct`` (results ``delta_pct`` is a wall-thickness percentage).
"""

import json
from pathlib import Path

import pytest

RESULTS = Path(__file__).resolve().parents[2] / "examples" / "demos" / "gtm" / "results"
DEMO_02 = "demo_02_wall_thickness_results.json"
DEMO_03 = "demo_03_mudmat_installation_results.json"
DEMO_05 = "demo_05_jumper_installation_results.json"

# (results file, case list key, vessel key, structure key, size key, max-by-depth field)
SOURCES = {
    DEMO_03: (
        "cases",
        "vessel_name",
        "structure_name",
        "mass_te",
        "max_structure_mass_te_by_depth",
    ),
    DEMO_05: (
        "results",
        "vessel",
        "jumper_name",
        "length_m",
        "max_jumper_length_m_by_depth",
    ),
}


def _load(name):
    return json.loads((RESULTS / name).read_text(encoding="utf-8"))


def _norm(text):
    return text.lower().replace("_", " ").replace("-", " ")


def _limiting_factor(cases):
    # Rule (same as the demo 04 test): limiting_factor is the governing phase of
    # the case closest to its limit, i.e. the highest max_utilisation among cases
    # whose status is not NO_GO. Ties must agree on a single governing phase.
    feasible = [c for c in cases if c["overall_status"] != "NO_GO"]
    top = max(c["max_utilisation"] for c in feasible)
    phases = {c["governing_phase"] for c in feasible if c["max_utilisation"] == top}
    assert len(phases) == 1, phases
    return phases.pop()


def _expected(source):
    list_key, vessel_key, struct_key, size_key, max_field = SOURCES[source]
    results = _load(source)
    ref_hs = results["metadata"]["reference_hs_m"]
    by_vessel = {}
    for case in results[list_key]:
        if case["hs_m"] == ref_hs:
            by_vessel.setdefault(case[vessel_key], []).append(case)
    expected = {}
    for vessel, cases in by_vessel.items():
        grid, passed_depths, max_by_depth = {}, {}, {}
        for c in cases:
            depth = f"{c['water_depth_m']}m"
            grid.setdefault(c[struct_key], {})[depth] = c["overall_status"]
            passed_depths.setdefault(c[struct_key], [])
            max_by_depth.setdefault(depth, None)
            if c["overall_status"] != "NO_GO":
                passed_depths[c[struct_key]].append(c["water_depth_m"])
                prior = max_by_depth[depth]
                max_by_depth[depth] = (
                    c[size_key] if prior is None else max(prior, c[size_key])
                )
        statuses = [c["overall_status"] for c in cases]
        passed = sum(s != "NO_GO" for s in statuses)
        expected[vessel] = {
            "go_nogo_matrix": grid,
            "cases_pass": passed,
            "cases_total": len(statuses),
            "pass_rate_pct": round(100.0 * passed / len(statuses), 1),
            max_field: max_by_depth,
            "limiting_factor": _limiting_factor(cases),
            "pass_count_by_structure": {s: len(d) for s, d in passed_depths.items()},
            "max_depth_by_structure": {
                s: max(d) if d else None for s, d in passed_depths.items()
            },
        }
    return expected


EXPECTED = {source: _expected(source) for source in SOURCES}
VESSEL_FIELDS = ["go_nogo_matrix", "cases_pass", "cases_total", "pass_rate_pct"]


def _vessel_matrix():
    return _load("vessel_comparison_matrix.json")


def _capability(vessel, source):
    for v in _vessel_matrix()["vessels"]:
        if v["name"] == vessel:
            caps = [c for c in v["capabilities"].values() if c.get("_source") == source]
            assert len(caps) == 1
            return caps[0]
    raise AssertionError(f"{vessel} missing from vessel matrix")


def _structure_comparison(demo):
    comps = [
        c
        for c in _load("structure_comparison_matrix.json")["comparisons"]
        if c["demo_source"] == demo
    ]
    assert len(comps) == 1
    return comps[0]


CASES = [(source, vessel) for source in SOURCES for vessel in sorted(EXPECTED[source])]


@pytest.mark.parametrize(("source", "vessel"), CASES)
@pytest.mark.parametrize("field", VESSEL_FIELDS + ["max_by_depth"])
def test_vessel_matrix_field_matches_results(source, vessel, field):
    if field == "max_by_depth":
        field = SOURCES[source][4]
    assert _capability(vessel, source)[field] == EXPECTED[source][vessel][field]


@pytest.mark.parametrize(("source", "vessel"), CASES)
def test_vessel_matrix_limiting_factor_names_governing_phase(source, vessel):
    label = _capability(vessel, source)["limiting_factor"]
    assert _norm(label).startswith(_norm(EXPECTED[source][vessel]["limiting_factor"]))


@pytest.mark.parametrize("vessel", sorted(EXPECTED[DEMO_05]))
def test_vessel_matrix_overall_score_matches_results(vessel):
    matrix_vessel = next(v for v in _vessel_matrix()["vessels"] if v["name"] == vessel)
    sources = [cap["_source"] for cap in matrix_vessel["capabilities"].values()]
    assert sorted(sources) == sorted(SOURCES)
    total = sum(EXPECTED[s][vessel]["cases_total"] for s in sources)
    passed = sum(EXPECTED[s][vessel]["cases_pass"] for s in sources)
    score = matrix_vessel["overall_score"]
    assert score["total_cases"] == total
    assert score["total_pass"] == passed
    assert score["pass_rate_pct"] == round(100.0 * passed / total, 1)


def test_csv_head_to_head_jumper_text_matches_results():
    jumpers = EXPECTED[DEMO_05]
    h2h = _vessel_matrix()["head_to_head"]["csv_comparison"]["Large CSV vs Medium CSV"]
    # "Identical" go/no-go results and the governing phase named in the text.
    assert (
        jumpers["Large CSV"]["go_nogo_matrix"]
        == jumpers["Medium CSV"]["go_nogo_matrix"]
    )
    for vessel in jumpers:
        assert _norm(jumpers[vessel]["limiting_factor"]) in _norm(
            h2h["jumper_advantage"]
        )
    # The summary names the longest jumper that is GO at every depth.
    longest = max(
        float(name.removeprefix("Jumper-").removesuffix("m"))
        for name, row in jumpers["Large CSV"]["go_nogo_matrix"].items()
        if set(row.values()) == {"GO"}
    )
    assert f"Jumper-{longest:g}m" in h2h["summary"]


@pytest.mark.parametrize(
    ("source", "demo"), [(DEMO_03, "demo_03"), (DEMO_05, "demo_05")]
)
@pytest.mark.parametrize("field", ["pass_count_by_structure", "max_depth_by_structure"])
def test_structure_matrix_field_matches_results(source, demo, field):
    by_vessel = _structure_comparison(demo)["by_vessel"]
    assert set(by_vessel) == set(EXPECTED[source])
    for vessel, entry in by_vessel.items():
        assert entry[field] == EXPECTED[source][vessel][field], vessel


def _matrix_key(label):
    return label.replace('"', "in").replace(" ", "-")


def test_structure_matrix_demo_02_min_wt_by_code_matches_results():
    results = _load(DEMO_02)["min_wall_thickness"]
    expected = {}
    for pipe, by_code in results.items():
        for code, wt in by_code.items():
            expected.setdefault(_matrix_key(code), {})[_matrix_key(pipe)] = wt
    assert _structure_comparison("demo_02")["min_wt_by_code"] == expected


def test_structure_matrix_demo_02_most_conservative_code_matches_results():
    results = _load(DEMO_02)
    expected = {}
    for pipe, penalty in results["weight_penalty"].items():
        by_code = results["min_wall_thickness"][pipe]
        # The stated code is also the one with the thickest minimum wall.
        assert penalty["most_conservative"] == max(by_code, key=by_code.get)
        expected[_matrix_key(pipe)] = _matrix_key(penalty["most_conservative"])
    assert (
        _structure_comparison("demo_02")["most_conservative_code_by_pipe"] == expected
    )
