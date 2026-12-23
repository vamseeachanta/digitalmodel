"""Economics and production benchmark: every case in benchmarks/economics_production/cases.yaml.

Each case runs through the public API (benchmarks/hydrodynamics/run.py) and is
compared with a textbook, standard, published or hand-checked value. A case
that disagrees is a finding with an open benchmark-gap issue; it is marked
xfail (strict) here until the module is fixed, so a fix shows up as XPASS.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "economics_production" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_economics_production_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "mb-undersaturated-oil-ooip":
        "#5977: tank material balance uses Bo - 1 for Bo - Boi and unweighted cw + cf; "
        "OOIP 290,653 STB against 11,201,282 STB",
    "buildup-horner-skin":
        "#5978: Horner skin uses p* in place of p1hr; s = 3.609 against 2.000",
    "buildup-horner-permeability-q200":
        "#5979: buildup analysis hard-codes q = 100 STB/d and tp = 24 h; k = 25 md against 50 md",
    "arps-eur-limit-above-initial-rate":
        "#5980: arps_cumulative returns -82,843 STB when the economic limit exceeds qi",
    "arps-rate-nan-days-refused": "#5982: arps_rate returns NaN for a NaN time",
    "arps-rate-negative-decline-refused": "#5982: arps_rate returns a rate above qi for D < 0",
    "ipr-vogel-nan-pwf-refused": "#5983: VogelIpr.flow_rate returns 0 for a NaN Pwf",
    "ipr-linear-nan-pwf-refused": "#5983: LinearIpr.flow_rate returns 0 for a NaN Pwf",
    "ipr-fetkovich-nan-pwf-refused": "#5983: FetkovichIpr.flow_rate returns 0 for a NaN Pwf",
    "ipr-composite-nan-pwf-refused": "#5983: CompositeIpr.flow_rate returns 0 for a NaN Pwf",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"arps-": 15, "decline-mcp-": 8, "profile-": 10, "reserves-": 1, "ipr-": 15,
          "pi-": 6, "volumetric-": 3, "mb-": 2, "buildup-": 3, "irr-": 6, "payback-": 4,
          "tariff-": 2, "well-": 4, "lcoe-": 2, "escalation-": 1}

# Public MCP tools that call the scored modules (sensitivity map, contract table).
MCP_TOOLS = {"decline_and_eur": 8, "wind_lcoe": 2}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", [_param(c) for c in CASES])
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


def test_mcp_tools_are_covered():
    """decline_and_eur ports ProductionForecast.arps_decline_analysis and monthly_rate."""
    for tool, minimum in MCP_TOOLS.items():
        count = sum(c.get("mcp_tool") == tool for c in CASES)
        assert count >= minimum, f"{tool}: {count} cases, want {minimum}"


def test_unusual_inputs_are_covered():
    """Limits and unusual inputs: b = 0 and b = 1, zero rate, NaN and NumPy integers."""
    text = (RUNNER.parent / "cases.yaml").read_text(encoding="utf-8")
    assert sum("'nan': True" in str(c) for c in CASES) >= 8
    assert "int64" in text
    assert any("zero-rate" in c["id"] for c in CASES)
    assert any(c["id"].endswith("harmonic-b1") for c in CASES)


def test_error_cases_name_an_exception():
    for case in CASES:
        if "error" in case["expected"]:
            assert case["expected"]["error"].endswith("Error"), case["id"]


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_known_gaps_name_existing_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assert f"{passed}/{len(CASES)} cases pass" in out.getvalue()
    assert passed == len(CASES) - len(KNOWN_GAPS)
