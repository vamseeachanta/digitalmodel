"""Asset integrity benchmark: every case in benchmarks/asset_integrity/cases.yaml.

Each case runs through the public API (benchmarks/asset_integrity/run.py) and is
compared with a published table, a standard or a hand-checked closed form. A
case that disagrees is a finding with an open benchmark-gap issue; it is marked
xfail (strict) here until the module is fixed, so a fix shows up as XPASS.
Cases marked ``assumed`` (value not confirmed in two public sources) run but
are kept out of the score.
"""

from __future__ import annotations

import importlib.util
import io
import math
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "asset_integrity" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_asset_integrity_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()
SCORED = [c for c in CASES if not c.get("assumed")]
ASSUMED = [c for c in CASES if c.get("assumed")]

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "ffs-level1-mawp-design-factor":
        "#6032: check_ffs_level1 mawp_psi = 2 SMYS E t/OD, no design factor; 1560 psi "
        "against 1123.2 psi (49 CFR 192.105, class 1)",
    "cyl-hoop-numpy-int-inputs": "#6033: cylinder_pressure_limits refuses numpy.int64 inputs",
    "pv-shell-loss-numpy-int": "#6033: pressure_vessel_metal_loss refuses numpy.int64 inputs",
    "flaw-extents-numpy-int-length": "#6033: FlawFootprint refuses a numpy.int64 length",
    "dnv-through-wall-zero-capacity":
        "#6035: 0.999 clamp gives 7.845 psi for d = t instead of 0",
    "rstreng-through-wall-zero": "#6035: 0.999 clamp gives 4.364 psi for A/A0 = 1 instead of 0",
}

SOURCE_TYPES = {"published_table", "standard", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"b31g-": 12, "modb31g-": 12, "folias-": 4, "rstreng-": 4, "dnv-": 15,
          "safety-factor-": 2, "ffs-": 2, "remaining-life-": 4, "api579-": 3, "cyl-": 3,
          "pv-": 3, "flaw-": 3, "thickness-": 1, "dent-": 2, "nde-": 2, "residual-": 3}

# The Deckhand MCP tool that calls these modules, and its function.
MCP_TOOLS = {"corrosion_capacity": "digitalmodel.asset_integrity.dnv_rp_f101:dnv_f101_single_defect"}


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


@pytest.mark.parametrize("case", ASSUMED, ids=[c["id"] for c in ASSUMED])
def test_assumed_case_runs(case):
    """Assumed cases are not scored, but their call must still run."""
    result = run.run_case(case)
    assert result["rows"]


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
        assert "ASSUMED" in case["hand_calculation"]


def test_part_a_psf_is_left_to_the_lookup_pilot():
    """dnv_f101_psf is scored cell by cell in the lookup-table pilot (#5801)."""
    for case in CASES:
        assert not case["function"].endswith(":dnv_f101_psf")
        assert not case["function"].endswith(":dnv_f101_combined_loading")


def test_mcp_tools_are_covered():
    for tool, function in MCP_TOOLS.items():
        ids = [c["id"] for c in SCORED if c["function"] == function and tool.replace("_", "-") in c["id"]]
        assert len(ids) >= 2, f"{tool}: {ids}"


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_known_gaps_name_scored_cases():
    ids = {c["id"] for c in SCORED}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assert f"{passed}/{len(SCORED)} cases pass ({len(ASSUMED)} assumed" in out.getvalue()
    assert passed == len(SCORED) - len(KNOWN_GAPS)


def test_runner_raises_case_needs_the_named_exception():
    case = {"id": "x", "call": "math:sqrt", "args": [-1.0], "raises": "ValueError",
            "expected": {"error": "ValueError"}, "units": {"error": "-"}}
    assert run.run_case(case)["passes"]
    case = dict(case, args=[4.0])
    assert not run.run_case(case)["passes"]  # returned a number: refusal missing


def test_runner_infinite_expected_matches_only_infinity():
    assert run._within(math.inf, math.inf, {"rel": 1e-9})[0]
    assert not run._within(15.5, math.inf, {"rel": 1e-9})[0]
