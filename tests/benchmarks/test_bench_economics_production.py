"""Economics and production benchmark: every case in benchmarks/economics_production/cases.yaml.

Each case runs through the public API (benchmarks/hydrodynamics/run.py) and is
compared with a textbook, standard, published or hand-checked value. A case
that disagrees is a finding with an open benchmark-gap issue; it is marked
xfail (strict) here until the module is fixed, so a fix shows up as XPASS.
"""

from __future__ import annotations

import importlib.util
import io
import math
import sys
from pathlib import Path

import numpy as np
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
        "#5978: Horner skin uses p* in place of p1hr, unweighted ct and no producing-time "
        "term; s = 3.780 against 2.000",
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


REFUSAL_BASES = ("module docstring", "function docstring", "function validation", "benchmark criterion")


def test_refusal_cases_state_their_basis():
    """Every refusal case names one basis; only IPR flow_rate needs the benchmark criterion."""
    refusals = [c for c in CASES if "error" in c["expected"]]
    for case in refusals:
        ref = case["source"]["ref"]
        assert any(basis in ref for basis in REFUSAL_BASES), case["id"]
    criterion = sorted(c["id"] for c in refusals if "benchmark criterion" in c["source"]["ref"])
    assert criterion == ["ipr-composite-nan-pwf-refused", "ipr-fetkovich-nan-pwf-refused",
                         "ipr-linear-nan-pwf-refused", "ipr-vogel-nan-pwf-refused"]
    for case in refusals:
        if case.get("call", "").startswith("digitalmodel.marine_ops.arps:"):
            assert "module docstring" in case["source"]["ref"], case["id"]


def test_known_gaps_name_existing_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assert f"{passed}/{len(CASES)} cases pass" in out.getvalue()
    assert passed == len(CASES) - len(KNOWN_GAPS)


# Cases whose output is the whole list of internal rates: the length is scored too.
IRR_LIST_CASES = ["irr-single-period", "irr-two-period-quadratic", "irr-three-period-level-growth",
                  "irr-two-roots-abandonment", "irr-lorie-savage-pump", "irr-numpy-int64-flows",
                  "irr-trailing-zero-flow"]


@pytest.mark.parametrize("case_id", IRR_LIST_CASES)
def test_irr_case_refuses_a_spurious_extra_root(case_id, monkeypatch):
    """A list with the right rates plus one more (a spurious root) must fail."""
    case = next(c for c in CASES if c["id"] == case_id)
    good = run.run_case(case)["rows"][0]["actual"]
    assert isinstance(good, list)
    for wrong in (good + [good[-1] + 0.1], good[:-1], []):
        monkeypatch.setattr(run, "_resolve", lambda _target, rates=wrong: lambda **kw: rates)
        assert not run.run_case(case)["passes"], (case_id, wrong)


def test_irr_reviewer_lists_fail(monkeypatch):
    """The two wrong lists from the review: [0.1, 0.2] and [0.25, 4.0, 5.0]."""
    by_id = {c["id"]: c for c in CASES}
    for case_id, rates in [("irr-single-period", [0.1, 0.2]),
                           ("irr-lorie-savage-pump", [0.25, 4.0, 5.0])]:
        monkeypatch.setattr(run, "_resolve", lambda _target, r=rates: lambda **kw: r)
        assert not run.run_case(by_id[case_id])["passes"], case_id


def test_list_comparison_unusual_inputs():
    tol = {"rel": 1.0e-9}
    assert run._within([0.1, 0.2], [0.1, 0.2], tol)[0]
    assert run._within([], [], tol)[0]
    assert run._within([np.int32(1), np.float64(2.0)], [1.0, 2.0], tol)[0]
    assert not run._within([0.1], [0.1, 0.2], tol)[0]
    assert not run._within([0.1, 0.2], [0.1], tol)[0]
    assert not run._within([float("nan")], [0.1], tol)[0]
    assert not run._within(0.1, [0.1], tol)[0]
    assert not run._within(None, [0.1], tol)[0]
    assert not run._within([None], [0.1], tol)[0]


def _horner_samples(monkeypatch, inputs):
    """Run the Horner adapter and return the (dt, p) samples it generated."""
    from digitalmodel.marine_ops.reservoir.modeling import WellTestAnalysis

    samples = []
    original = WellTestAnalysis.add_test_data

    def record(self, dt, p):
        samples.append((dt, p))
        return original(self, dt, p)

    monkeypatch.setattr(WellTestAnalysis, "add_test_data", record)
    run.ADAPTERS["horner_buildup"][0](dict(inputs))
    return samples


def test_horner_fixture_is_textbook_buildup_for_skin_2(monkeypatch):
    """Saturation-weighted ct and the finite producing-time term (Earlougher Ch. 5).

    ct = So co + Sw cw + cf = 0.7 x 1e-5 + 0.3 x 3e-6 + 3e-6 = 10.9e-6 1/psi;
    s = 1.151 [(p1hr - pwf)/m - log10(k/(phi mu ct rw^2)) + 3.23 + log10((tp + 1)/tp)].
    """
    inputs = next(c for c in CASES if c["id"] == "buildup-horner-skin")["inputs"]
    samples = _horner_samples(monkeypatch, inputs)
    pwf = samples[0][1]
    assert pwf == pytest.approx(2867.685628, abs=1.0e-6)
    m = 162.6 * 100.0 * 1.25 * 1.2 / (50.0 * 30.0)
    p1hr = 3000.0 - m * math.log10(25.0)
    ct = 0.7 * 1.0e-5 + 0.3 * 3.0e-6 + 3.0e-6
    s = 1.151 * ((p1hr - pwf) / m - math.log10(50.0 / (0.2 * 1.2 * ct * 0.328 ** 2))
                 + 3.23 + math.log10(25.0 / 24.0))
    assert s == pytest.approx(2.0, abs=1.0e-9)
