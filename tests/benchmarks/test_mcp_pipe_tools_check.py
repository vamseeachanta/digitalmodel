"""Independent check of the pipe tools of the public MCP server (group A, pipes).

The cases live in benchmarks/mcp_independent_check/pipes/cases.py. Each has an
expected value from a published closed form or worked example. Two subjects
are judged against the same cases:

* the captured tool responses (observations.json), replayed offline;
* the digitalmodel functions that each tool ports, run here.

A failing case must be recorded with the issue that holds the evidence (``gap``
for the tool, ``engine_gap`` for the function); when the fault is fixed the
case passes and the test asks for the record to be removed.
"""

from __future__ import annotations

import importlib.util
import json
import math
import sys
from pathlib import Path

import numpy as np
import pytest

_DIR = (
    Path(__file__).resolve().parents[2]
    / "benchmarks"
    / "mcp_independent_check"
    / "pipes"
)


def _load(name):
    spec = importlib.util.spec_from_file_location(name, _DIR / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


cases = _load("cases")
engine = _load("engine")
check = _load("check")

_CAPTURE = json.loads((_DIR / "observations.json").read_text(encoding="utf-8"))
_IDS = [f"{c['tool']}-{c['case']}" for c in cases.CASES]


def test_every_tool_has_six_cases_of_several_kinds():
    by_tool = cases.by_tool()
    assert len(by_tool) == 14
    for tool, items in by_tool.items():
        kinds = {c["kind"] for c in items}
        assert len(items) >= 6, tool
        assert {"typical", "limit"} <= kinds and kinds & {"nonlinear", "unusual"}, tool
        for c in items:
            assert c["note"] and c["source"] in cases.SOURCES and c["tol"] > 0


def test_tool_replay_reproduces_results_table():
    rows, _ = check.evaluate(_CAPTURE)
    assert check.table(rows) == (_DIR / "results.csv").read_text(encoding="utf-8")


def test_live_spot_check_matches_capture():
    assert check.live_differences(_CAPTURE) == []


@pytest.mark.parametrize("c", cases.CASES, ids=_IDS)
def test_tool_case(c):
    rows, outcomes = check.evaluate(_CAPTURE, selected=[c])
    ok = outcomes[c["tool"], c["case"]]
    if c["gap"]:
        assert not ok, f"recorded gap #{c['gap']} now passes: remove it from the case"
    else:
        assert ok, [
            r for r in rows if r[:2] == [c["tool"], c["case"]] and r[-1] != "match"
        ]


@pytest.mark.parametrize(
    "c",
    [c for c in cases.CASES if not c["interface_only"]],
    ids=[i for i, c in zip(_IDS, cases.CASES) if not c["interface_only"]],
)
def test_engine_case(c):
    item = dict(args=c["args"], **engine.run(c))
    capture = dict(observations={c["tool"]: {c["case"]: item}})
    rows, outcomes = check.evaluate(capture, engine_mode=True, selected=[c])
    ok = outcomes[c["tool"], c["case"]]
    if c["engine_gap"]:
        assert not ok, (
            f"recorded gap #{c['engine_gap']} now passes: remove it from the case"
        )
    else:
        assert ok, rows


def test_engine_table_reproduces():
    capture = dict(meta=_CAPTURE["meta"], observations=check.engine_items())
    rows, _ = check.evaluate(capture, engine_mode=True)
    assert check.table(rows) == (_DIR / "engine_results.csv").read_text(
        encoding="utf-8"
    )


# --- unusual inputs to the comparison itself ---------------------------------


def test_compare_accepts_numpy_scalars():
    assert check.compare(np.int64(3), 3.0, 1e-9)[0] == "match"
    assert check.compare(2.5, np.float64(2.5), 1e-9)[0] == "match"
    assert check.compare(0, np.float64(0.0), 1e-9)[0] == "match"


def test_compare_refuses_nan_and_tiny_false_zero():
    assert check.compare(1.0, math.nan, 1e-9)[0] == "missing number"
    assert check.compare(1.0, math.inf, 1e-9)[0] == "missing number"
    assert check.compare(1e-15, 0.0, 1e-9)[0] == "wrong"
    assert check.compare(True, 1, 1e-9)[0] == "wrong"
    with pytest.raises(ValueError):
        check.compare(math.nan, 1.0, 1e-9)


# --- unusual inputs to the ported functions ----------------------------------


def _first_number(args):
    for key, value in args.items():
        if isinstance(value, (int, float)) and not isinstance(value, bool):
            return key
    raise AssertionError("no numeric argument")


# Functions that accept NaN or infinity without refusing it, with the issue that
# records it. seabed_pressure surface NaN is #6029 (fix in PR #6130).
NAN_GAPS = {
    ("pipe_burst", "outside_diameter_m"): cases.NAN_ISSUE,
    ("pipe_burst", "wall_thickness_m"): cases.NAN_ISSUE,
    ("pipe_combined_loading", "effective_tension_kn"): cases.NAN_ISSUE,
}


@pytest.mark.parametrize("tool", sorted(cases.by_tool()))
@pytest.mark.parametrize("bad", [math.nan, math.inf], ids=["nan", "inf"])
def test_engine_refuses_non_finite_first_input(tool, bad):
    c = next(c for c in cases.by_tool()[tool] if c["expected"] != cases.REFUSED)
    key = _first_number(c["args"])
    out = engine.run(dict(c, args=dict(c["args"], **{key: bad})))
    if (tool, key) in NAN_GAPS:
        if "error" not in out:
            return  # recorded gap
        pytest.fail(f"recorded gap #{NAN_GAPS[tool, key]} now refuses {key}: remove it")
    assert "error" in out, out


def test_engine_nan_gaps_still_present():
    for tool, key in NAN_GAPS:
        c = next(c for c in cases.by_tool()[tool] if c["expected"] != cases.REFUSED)
        out = engine.run(dict(c, args=dict(c["args"], **{key: math.nan})))
        assert "error" not in out, f"{tool} {key}: recorded gap now refuses NaN"


def _numpy(x):
    if isinstance(x, dict):
        return {k: _numpy(v) for k, v in x.items()}
    if isinstance(x, list):
        return [_numpy(v) for v in x]
    if isinstance(x, bool) or not isinstance(x, (int, float)):
        return x
    return np.int64(x) if isinstance(x, int) else np.float64(x)


# compare_b31_wall_thickness refuses NumPy integers: issues #5992 and #6174.
NUMPY_GAPS = {"pipe_wall_thickness"}


@pytest.mark.parametrize(
    "c",
    [c for c in cases.CASES if c["expected"] != cases.REFUSED],
    ids=[i for i, c in zip(_IDS, cases.CASES) if c["expected"] != cases.REFUSED],
)
def test_engine_numpy_scalars_give_the_same_result(c):
    plain = engine.run(c)
    numpy = engine.run(dict(c, args=_numpy(c["args"])))
    if c["tool"] in NUMPY_GAPS and any(isinstance(v, int) for v in _flat(c["args"])):
        assert "error" in numpy, "recorded NumPy gap now passes: remove it"
        return
    assert ("error" in plain) == ("error" in numpy), numpy
    for field, value in plain.get("result", {}).items():
        if isinstance(value, float):
            assert numpy["result"][field] == pytest.approx(value, rel=1e-15, abs=0)


def _flat(x):
    if isinstance(x, dict):
        for v in x.values():
            yield from _flat(v)
    elif isinstance(x, list):
        for v in x:
            yield from _flat(v)
    elif not isinstance(x, bool):
        yield x
