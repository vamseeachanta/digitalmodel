"""The GTM comparison matrices agree with the demo 01, 03 and 05 results.

``demo_comparison_matrix.gif`` is rendered from two hand-maintained summaries.
These checks derive their demo 01, 03 and 05 fields from the committed results,
so a results refresh that is not carried into the summaries fails here. The
demo 04 fields are checked in ``test_gtm_demo04_comparison_matrices.py``.

Derivation rules (pass means any status other than ``NO_GO``):

- demos 03 and 05 use the cases at the reference sea state, Hs = 2.0 m;
- utilisations are the case maximum (demo 03 in per cent, demo 05 as a ratio);
- demo 01 spans are ``max_allowable_span_m`` at e/D = 1.0 for each swept
  current; the onset span is the shortest swept span above the in-line or the
  cross-flow limit of any case.
"""

import json
from pathlib import Path

import pytest

RESULTS = Path(__file__).resolve().parents[2] / "examples" / "demos" / "gtm" / "results"
VESSELS = ("Large CSV", "Medium CSV")
HS_REFERENCE_M = 2.0


def _load(name):
    return json.loads((RESULTS / name).read_text(encoding="utf-8"))


def _cases():
    """(capability, vessel, structure) -> depth -> (status, utilisation)."""
    table = {}
    for case in _load("demo_03_mudmat_installation_results.json")["cases"]:
        if case["hs_m"] == HS_REFERENCE_M:
            key = ("mudmat_installation", case["vessel_name"], case["structure_name"])
            table.setdefault(key, {})[case["water_depth_m"]] = (
                case["overall_status"], case["max_utilisation"])
    for case in _load("demo_05_jumper_installation_results.json")["results"]:
        if case["hs_m"] == HS_REFERENCE_M:
            key = ("jumper_installation", case["vessel"], case["jumper_name"])
            table.setdefault(key, {})[case["water_depth_m"]] = (
                case["overall_status"], max(case["phase_utilisations"].values()))
    return table


CASES = _cases()
CAPABILITIES = ("mudmat_installation", "jumper_installation")


def _rows(capability, vessel):
    return {k[2]: row for k, row in CASES.items() if k[:2] == (capability, vessel)}


def _vessel(name):
    return next(v for v in _load("vessel_comparison_matrix.json")["vessels"] if v["name"] == name)


def _comparison(source):
    return next(c for c in _load("structure_comparison_matrix.json")["comparisons"]
                if c["demo_source"] == source)


@pytest.mark.parametrize("vessel", VESSELS)
@pytest.mark.parametrize("capability", CAPABILITIES)
def test_vessel_matrix_matches_results(capability, vessel):
    rows = _rows(capability, vessel)
    entry = _vessel(vessel)["capabilities"][capability]
    assert entry["go_nogo_matrix"] == {
        name: {f"{depth}m": status for depth, (status, _) in row.items()}
        for name, row in rows.items()}
    statuses = [status for row in rows.values() for status, _ in row.values()]
    passed = sum(status != "NO_GO" for status in statuses)
    assert (entry["cases_pass"], entry["cases_total"]) == (passed, len(statuses))
    assert entry["pass_rate_pct"] == round(100.0 * passed / len(statuses), 1)


@pytest.mark.parametrize("vessel", VESSELS)
def test_longest_jumper_by_depth_matches_results(vessel):
    longest = {}
    for name, row in _rows("jumper_installation", vessel).items():
        length = int(name.removeprefix("Jumper-").removesuffix("m"))
        for depth, (status, _) in row.items():
            if status != "NO_GO":
                longest[f"{depth}m"] = max(length, longest.get(f"{depth}m", 0))
    entry = _vessel(vessel)["capabilities"]["jumper_installation"]
    assert entry["max_jumper_length_m_by_depth"] == longest


@pytest.mark.parametrize("vessel", VESSELS)
def test_overall_score_is_the_sum_of_the_capabilities(vessel):
    entry = _vessel(vessel)
    passed = sum(c["cases_pass"] for c in entry["capabilities"].values())
    total = sum(c["cases_total"] for c in entry["capabilities"].values())
    score = entry["overall_score"]
    assert (score["total_pass"], score["total_cases"]) == (passed, total)
    assert score["pass_rate_pct"] == round(100.0 * passed / total, 1)


@pytest.mark.parametrize("vessel", VESSELS)
@pytest.mark.parametrize(
    ("capability", "source", "field", "depth", "scale", "digits"),
    [("mudmat_installation", "demo_03", "crane_util_at_1500m", 1500, 100.0, 1),
     ("jumper_installation", "demo_05", "crane_util_at_2000m", 2000, 1.0, 4)])
def test_structure_matrix_matches_results(
        vessel, capability, source, field, depth, scale, digits):
    rows = _rows(capability, vessel)
    entry = _comparison(source)["by_vessel"][vessel]
    passing = {name: [d for d, (status, _) in row.items() if status != "NO_GO"]
               for name, row in rows.items()}
    assert entry["pass_count_by_structure"] == {n: len(d) for n, d in passing.items()}
    assert entry["max_depth_by_structure"] == {n: max(d, default=None) for n, d in passing.items()}
    assert entry[field] == {n: round(scale * row[depth][1], digits) for n, row in rows.items()}


def test_free_span_fields_match_results():
    spans, onset = {}, {"inline": {}, "crossflow": {}}
    for case in _load("demo_01_freespan_results.json")["cases"]:
        if case["pipe_type"] != "pipeline":
            continue
        size = case["nominal_size"]
        if float(case["e_over_d"]) == 1.0:
            spans.setdefault(size, {})[f"{case['v_current_ms']}ms"] = case["max_allowable_span_m"]
        for screen, limit in (("inline", "in_line_limit_m"), ("crossflow", "cross_flow_limit_m")):
            if case["span_m"] > case[limit]:
                onset[screen][size] = min(case["span_m"], onset[screen].get(size, case["span_m"]))
    entry = _comparison("demo_01")
    assert entry["max_allowable_span_by_current"] == spans
    assert entry["viv_onset_span_by_pipe"] == onset
