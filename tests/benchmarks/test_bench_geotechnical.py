"""Geotechnical benchmark: every case in benchmarks/geotechnical/cases.yaml.

Each case runs through the public API (benchmarks/geotechnical/run.py) and is
compared with a standard, textbook, published or hand-checked value. A case
that disagrees is a finding with an open benchmark-gap issue; it is marked
xfail (strict) here until the module is fixed, so a fix shows up as XPASS.
Cases marked ``assumed`` (value not confirmed from two sources) run, but are
kept out of the score.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "geotechnical" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_geotechnical_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

_CLAY_INPUTS = "#5986: skin_friction_clay does not check su (zero, NaN, negative)"
_NUMPY_INT = "#5987: _finite/_number refuse NumPy integers (isinstance int, float)"
_PILE_INPUTS = "#5988: pile_capacity does not check D or layer thickness"
_MUDMAT_SIGN = "#5990: mudmat_bearing_capacity accepts negative su and c'"
_GRAVITY = "#5996: gravity_anchor_sliding does not check W' or su"
_HANSEN_DEPTH = ("#5989: undrained Hansen sc x dc product (cross term) and k held at 1 for D/B > 1; "
                 "Hansen phi = 0 adds s'c + d'c")

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
    "alpha-zero-su": _CLAY_INPUTS,
    "alpha-nan-su": _CLAY_INPUTS,
    "alpha-negative-su": _CLAY_INPUTS,
    "sand-friction-int64-stress": _NUMPY_INT,
    "sand-bearing-int64-stress": _NUMPY_INT,
    "pile-axial-int64-diameter": _NUMPY_INT,
    "py-int64-depth": _NUMPY_INT,
    "sandlat-int64-depth": _NUMPY_INT,
    "pile-alpha-nan-diameter": _PILE_INPUTS,
    "pile-alpha-negative-diameter": _PILE_INPUTS,
    "pile-multilayer-negative-thickness": _PILE_INPUTS,
    "mudmat-undrained-embedded-DB0p5": _HANSEN_DEPTH,
    "mudmat-undrained-deep-DB2": _HANSEN_DEPTH,
    "mudmat-negative-su": _MUDMAT_SIGN,
    "mudmat-negative-cohesion": _MUDMAT_SIGN,
    "py-matlock-transition-below-2p5D":
        "#5993: soft_clay_py floors XR at 2.5 D (5 m, not 3.2432 m)",
    "gravity-base-friction-nan-weight": _GRAVITY,
    "gravity-undrained-bearing-negative-su": _GRAVITY,
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"alpha-": 8, "endbearing-": 3, "sand-": 12, "pile-": 10, "mudmat-": 20,
          "suction-": 4, "drag-": 3, "py-": 7, "lateral-": 2, "sandlat-": 2,
          "sandfriction-": 2, "gravity-": 5}

# Deckhand MCP tool -> the public function it ports (benchmarks/mcp_independent_check).
MCP_TOOLS = {
    "pile_axial_capacity_clay": "digitalmodel.geotechnical.pile_capacity:alpha_method_capacity",
    "mudmat_bearing_capacity": "digitalmodel.geotechnical.mudmat:mudmat_bearing_capacity",
}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    return pytest.param(case, id=case["id"], marks=marks)


SCORED = [c for c in CASES if not c.get("assumed")]
ASSUMED = [c for c in CASES if c.get("assumed")]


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
    """Not scored, but the call must still go through the public API."""
    result = run.run_case(case)
    assert result["assumed"] is True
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


def test_case_count_in_range():
    assert 40 <= len(CASES) <= 100


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_mcp_tool_functions_are_scored():
    functions = {c["function"] for c in SCORED}
    for tool, function in MCP_TOOLS.items():
        assert function in functions, f"{tool}: {function} has no scored case"
        assert any(c["id"].startswith(("pile-mcp-", "mudmat-mcp-")) and c["function"] == function
                   for c in SCORED), f"{tool}: no case reuses the independent-check inputs"


def test_known_gaps_name_scored_cases():
    ids = {c["id"] for c in SCORED}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assert f"{passed}/{len(SCORED)} cases pass" in out.getvalue()
    assert f"{len(ASSUMED)} assumed cases run but not scored" in out.getvalue()
    assert passed == len(SCORED) - len(KNOWN_GAPS)


def test_raises_case_fails_on_a_returned_value():
    case = {"id": "x", "function": "math:sqrt", "call": "math:sqrt", "args": [4.0],
            "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"].startswith("no exception")


def test_raises_case_needs_the_named_class():
    base = {"id": "x", "function": "math:sqrt", "call": "math:sqrt", "args": [-1.0],
            "units": {"raises": "-"}}
    assert run.run_case({**base, "expected": {"raises": "ValueError"}})["passes"]
    assert not run.run_case({**base, "expected": {"raises": "TypeError"}})["passes"]


def test_raises_case_fails_when_its_own_arguments_fail():
    """A ValueError while building the inputs is a broken case, not a refusal."""
    case = {"id": "x", "function": "math:fabs", "call": "math:fabs",
            "args": [{"new": "math:sqrt", "args": [-1.0]}],
            "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    result = run.run(  # run() reports a crash as a failing case
        [case])[0]
    assert not result["passes"]
    assert "input construction" in result["error"]


def test_int64_builder_gives_a_numpy_integer():
    import numpy as np

    value = run._build({"int64": 7})
    assert isinstance(value, np.int64) and value == 7
