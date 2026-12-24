"""Marine operations benchmark: every case in benchmarks/marine_operations/cases.yaml.

Each case runs through the public API (benchmarks/marine_operations/run.py) and
is compared with a standard, textbook or hand-checked closed-form value. A case
that disagrees is a finding with an open issue; it is marked xfail (strict)
here until the module is fixed, so a fix shows up as XPASS. Cases marked
``assumed`` rest on a source value that could not be confirmed from two
sources; they run but are not scored.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "marine_operations" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_marine_operations_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()
SCORED = run.scored(CASES)

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "snap-refuses-nan-load":
        "#6010: snapback_recoil_energy returns NaN kJ for a NaN line load",
    "snap-refuses-compressive-load":
        "#6010: snapback_recoil_energy returns 3268.9 kJ for a -50 t line load",
    "splash-varying-buoyancy-refuses-nan":
        "#6011: varying_buoyancy_force returns NaN N for a NaN amplitude",
    "splash-varying-buoyancy-refuses-negative-amplitude":
        "#6011: varying_buoyancy_force returns -502590.8 N for a -1 m amplitude",
    "scatter-refuses-nan-count":
        "#6013: weather_window_operability returns NaN % for a NaN count",
    "scatter-refuses-negative-count":
        "#6013: weather_window_operability returns 100 % with a negative count",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"berth-": 6, "bp-": 4, "snap-": 4, "sling-": 5, "slingset-": 4, "splash-": 3,
          "tip-": 3, "scatter-": 3, "hslimit-": 2, "window-": 6, "persistence-": 1,
          "wow-": 1, "jtube-": 8, "lay-": 3, "layline-": 2, "reel-": 4}

# Deckhand MCP tools ported from functions in scope -> they must have scored cases.
# slay_strain (API RP 1111 S-lay) is scored in benchmarks/pipeline.
# towline_load is not here: the module's TowEquipment takes an efficiency the tool
# does not have, and its MBL factor cases are assumed (not scored).
MCP_TOOLS = {"berthing_energy", "bollard_pull_required", "snapback_energy",
             "sling_tension", "scatter_workability", "weather_window", "jtube_pull_in"}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", [_param(c) for c in SCORED])
def test_case_matches_reference(case):
    result = run.run_case(case)
    failures = [
        f"{row['output']}: expected {row['expected']!r}, got {row['actual']!r}"
        for row in result["rows"] if not row["passes"]
    ]
    assert result["passes"], "; ".join(failures)


@pytest.mark.parametrize("case", CASES, ids=[c["id"] for c in CASES])
def test_case_is_documented(case):
    source = case["source"]
    assert source["type"] in SOURCE_TYPES
    assert source["ref"].strip()
    assert case.get("hand_calculation", "").strip(), "show the arithmetic"
    assert case["function"].count(":") == 1
    assert case["expected"]
    run._check_units(case)  # every input and output carries a unit
    if case.get("assumed"):
        assert "not scored" in source["ref"], "say why an assumed case is not scored"


@pytest.mark.parametrize("case", [c for c in CASES if c.get("assumed")],
                         ids=[c["id"] for c in CASES if c.get("assumed")])
def test_assumed_case_runs(case):
    """Assumed cases are not scored, but they must still run through the API."""
    assert run.run_case(case)["rows"]


def test_no_padeye_or_lift_factor_case():
    """Padeye checks and lift factors are benchmarked in benchmarks/structural."""
    for case in CASES:
        assert "lifting_lug" not in case["function"]


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_mcp_tools_have_scored_cases():
    covered = {c.get("mcp_tool") for c in SCORED} - {None}
    assert covered == MCP_TOOLS, (
        f"no scored case for {sorted(MCP_TOOLS - covered)}; "
        f"scored but not claimed {sorted(covered - MCP_TOOLS)}")


def test_towline_load_has_no_scored_case():
    """Only assumed cases map to towline_load; a constructor refusal is not tool coverage."""
    assert not [c["id"] for c in SCORED if c.get("mcp_tool") == "towline_load"]


def test_known_gaps_name_existing_scored_cases():
    ids = {c["id"] for c in SCORED}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assumed = len(CASES) - len(SCORED)
    assert f"{passed}/{len(SCORED)} cases pass ({assumed} assumed cases not scored)" in out.getvalue()
    assert passed == len(SCORED) - len(KNOWN_GAPS)


def test_refusal_adapter_does_not_swallow_other_errors():
    with pytest.raises(TypeError):
        run._refusal({"target": "math:sqrt", "args": ["not a number"]})
    assert run._refusal({"target": "math:sqrt", "args": [-1.0]}) == {"refused": True}
    assert run._refusal({"target": "math:sqrt", "args": [4.0]}) == {"refused": False}


def test_refusal_adapter_builds_inputs_outside_the_check():
    """A ValueError while building the inputs is a broken case, not a refusal."""
    bad = {"new": "numpy:float64", "args": ["not a number"]}
    with pytest.raises(ValueError):
        run._refusal({"target": "math:sqrt", "args": [bad]})
    with pytest.raises(ValueError):
        run._refusal({"target": "math:sqrt", "kwargs": {"x": bad}})


def test_numeric_strings_are_refused():
    with pytest.raises(ValueError):
        run._no_numeric_strings({"x": "1.0e8"}, "kwargs")
    with pytest.raises(ValueError):
        run._no_numeric_strings(["nan"], "kwargs")
