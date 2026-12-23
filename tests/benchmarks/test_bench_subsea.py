"""Subsea and seabed benchmark: every case in benchmarks/subsea/cases.yaml.

Each case runs through the public API (benchmarks/subsea/run.py) and is
compared with a standard, textbook, published or hand-checked value. A case
that disagrees is a finding with an open benchmark-gap issue; it is marked
xfail (strict) here until the module is fixed, so a fix shows up as XPASS.
Cases marked ``assumed`` (formula not confirmed from two sources) run but are
kept out of the score.
"""

from __future__ import annotations

import importlib.util
import io
import sys
import warnings
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "subsea" / "run.py"
PIPELINE_CASES = ROOT / "benchmarks" / "pipeline" / "cases.yaml"

_spec = importlib.util.spec_from_file_location("bench_subsea_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "mudmat-drained-deep-embedment-D-over-B-1p2":
        "#6027: depth factor caps k at 1 for D/B > 1; Hansen uses arctan(D/B), q_ult +2.5 %",
    "mudmat-undrained-deep-embedment-D-over-B-2":
        "#6027: dc = 1.4 instead of 1 + 0.4 arctan(2) = 1.4429",
    "snapback-nan-load-refused": "#6028: NaN line load returns NaN",
    "snapback-nan-elongation-refused": "#6028: NaN elongation passes the <= 0 guard",
    "snapback-negative-load-refused": "#6028: a compressive load returns positive energy",
    "seabed-pressure-nan-surface-refused": "#6029: surface pressure is not validated",
    "weight-buildup-numpy-int-density": "#6030: Pipe refuses NumPy integer scalars",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"weight-": 12, "abs-": 10, "peak-": 3, "current-": 5, "morison-": 3, "seabed-": 8,
          "mudmat-": 10, "jtube-": 10, "jumper-": 6, "snapback-": 5, "thermal-": 3}

# Deckhand MCP tools whose engine functions this benchmark scores.
MCP_TOOLS = {"stability_weight", "submerged_pipe_weight", "morison_pipe_loads", "seabed_pressure",
             "mudmat_bearing_capacity", "jtube_pull_in", "snapback_energy", "thermal_growth"}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.filterwarnings("ignore::DeprecationWarning")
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
    run._check_units(case)  # every keyword input and output carries a unit
    if "mcp_tool" in case:
        assert case["mcp_tool"] in MCP_TOOLS


def _pipeline_signatures():
    data = yaml.safe_load(PIPELINE_CASES.read_text(encoding="utf-8"))
    out = set()
    for c in data["cases"]:
        inputs = c.get("inputs") or {}
        values = {k: (v["value"] if isinstance(v, dict) and "value" in v else v) for k, v in inputs.items()}
        out.add((c["function"], tuple(sorted((k, repr(v)) for k, v in values.items()))))
    return out


def test_no_case_repeats_the_pipeline_benchmark():
    """Cases already scored in benchmarks/pipeline are skipped, not repeated."""
    seen = _pipeline_signatures()
    for case in CASES:
        kwargs = case.get("kwargs") or {}
        key = (case["function"], tuple(sorted((k, repr(v)) for k, v in kwargs.items())))
        assert key not in seen, case["id"]


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_every_mcp_tool_is_scored():
    assert {c["mcp_tool"] for c in CASES if "mcp_tool" in c} == MCP_TOOLS


def test_known_gaps_name_existing_scored_cases():
    by_id = {c["id"]: c for c in CASES}
    assert set(KNOWN_GAPS) <= set(by_id)
    assert not any(by_id[i].get("assumed") for i in KNOWN_GAPS)


def test_runner_prints_pass_count_without_assumed_cases():
    out = io.StringIO()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) - len(KNOWN_GAPS)


def test_error_output_reports_a_refusal_and_a_return():
    refused = {"id": "t", "function": "math:sqrt", "call": "math:sqrt", "args": [-1.0],
               "expected": {"error": "ValueError"}, "units": {"error": "-"}}
    assert run.run_case(refused)["passes"]
    returned = dict(refused, args=[4.0])
    result = run.run_case(returned)
    assert not result["passes"] and result["rows"][0]["actual"] is None


def test_special_float_and_numpy_scalar_inputs():
    import math

    import numpy as np

    assert math.isnan(run._build({"float": "nan"}))
    value = run._build({"numpy": "int64", "value": 7})
    assert isinstance(value, np.int64) and value == 7
    run._no_numeric_strings({"x": {"float": "nan"}}, "kwargs")  # allowed on purpose
    with pytest.raises(ValueError):
        run._no_numeric_strings({"x": "1.0e8"}, "kwargs")
