"""Golden cases from the Node server (aceengineer-website tests/js/fixtures/mcp-golden.json).

The fixture is a verbatim copy. Cases for tools not yet registered in
digitalmodel.mcp_public are skipped, so the same file serves the migration.
Comparison rules follow tests/js/mcp-server.test.js: numbers within a relative
tolerance of 1e-9, exact warnings, references and refusal text.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import pytest

from digitalmodel.mcp_public import core

FIXTURES = Path(__file__).parent / "fixtures"
GOLDEN = json.loads((FIXTURES / "mcp-golden.json").read_text(encoding="utf-8"))
PARITY = json.loads((FIXTURES / "node-parity.json").read_text(encoding="utf-8"))
REGISTERED = set(core.TOOL_BY_NAME)
CASES = [c for c in GOLDEN["cases"] if c["tool"] in REGISTERED]


def assert_close(actual, expected, where="result"):
    if isinstance(expected, dict):
        assert isinstance(actual, dict) and set(actual) == set(expected), where
        for key in expected:
            assert_close(actual[key], expected[key], f"{where}.{key}")
    elif isinstance(expected, list):
        assert isinstance(actual, list) and len(actual) == len(expected), where
        for i, (a, e) in enumerate(zip(actual, expected)):
            assert_close(a, e, f"{where}[{i}]")
    elif isinstance(expected, (int, float)) and not isinstance(expected, bool):
        assert isinstance(actual, (int, float)) and not isinstance(actual, bool), where
        assert math.isclose(actual, expected, rel_tol=1e-9, abs_tol=0.0), (
            where,
            actual,
            expected,
        )
    else:
        assert actual == expected, (where, actual, expected)


def test_three_tools_registered_with_good_and_refused_cases():
    assert REGISTERED == {"pipe_burst", "submerged_pipe_weight", "stability_weight"}
    assert GOLDEN["notice"] == core.NOTICE
    for name in REGISTERED:
        cases = [c for c in CASES if c["tool"] == name]
        assert sum("outcome" in c for c in cases) >= 2
        assert sum("refused" in c for c in cases) >= 1


@pytest.mark.parametrize(
    "case", CASES, ids=[f"{c['tool']}: {c['label']}" for c in CASES]
)
def test_golden_case(case):
    is_error, payload = core.call_tool(case["tool"], case["arguments"])
    if "refused" in case:
        assert is_error is True
        assert payload == case["refused"]
        return
    assert is_error is False
    assert_close(payload["result"], case["outcome"]["result"])
    if case["tool"] == "pipe_burst":  # adjacent binary64 ratios around D/t = 15
        assert payload["result"]["d_over_t"] == case["outcome"]["result"]["d_over_t"]
    assert payload["warnings"] == case["outcome"]["warnings"]
    assert payload["method"]["references"] == case["outcome"]["references"]
    assert payload["notice"] == core.NOTICE
    assert payload["inputs"] == case["arguments"]


@pytest.mark.parametrize("case", PARITY["refusals"], ids=lambda c: c["tool"])
def test_refusal_text_matches_node(case):
    assert core.call_tool(case["tool"], case["arguments"]) == (True, case["text"])


@pytest.mark.parametrize("case", PARITY["hashes"], ids=lambda c: c["tool"])
def test_input_hash_matches_node(case):
    is_error, payload = core.call_tool(case["tool"], case["arguments"])
    assert not is_error
    assert payload["input_hash"] == case["input_hash"]


@pytest.mark.parametrize(
    ("value", "text"),
    [
        (15, "15"),
        (15.0, "15"),
        (0.1, "0.1"),
        (1e21, "1e+21"),
        (1e20, "100000000000000000000"),
        (1e-7, "1e-7"),
        (1.5e-6, "0.0000015"),
        (-2.5e-10, "-2.5e-10"),
        (123456.789, "123456.789"),
        (0.0, "0"),
    ],
)
def test_js_number_format(value, text):
    assert core._js_number(value) == text


def test_unknown_tool():
    with pytest.raises(core.UnknownTool):
        core.call_tool("not_a_tool", {})


def test_unexpected_failure_does_not_echo_input(monkeypatch):
    tool = core.TOOL_BY_NAME["pipe_burst"]

    def boom(args):
        raise RuntimeError("value 0.46875 leaked")

    monkeypatch.setattr(tool, "compute", boom)
    args = next(
        c["arguments"] for c in CASES if c["tool"] == "pipe_burst" and "outcome" in c
    )
    assert core.call_tool("pipe_burst", args) == (True, core.UNCOMPLETED)
