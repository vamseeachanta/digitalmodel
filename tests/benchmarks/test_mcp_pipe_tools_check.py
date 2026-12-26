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


def test_every_judged_engine_case_compares_at_least_one_field():
    rows, out = check.evaluate(
        dict(observations=check.engine_items()), engine_mode=True
    )
    judged = {(r[0], r[1]) for r in rows if r[-1] != "not returned"}
    assert judged == set(out)
    for key in [
        ("propagating_buckle", "between_limits"),
        ("propagating_buckle", "deep"),
        ("pipe_pressure_containment_dnv", "design_within"),
    ]:
        assert out[key] and key in judged


def _one(name):
    return next(c for c in cases.CASES if c["case"] == name)


def test_engine_case_with_no_returned_field_is_an_error():
    c = _one("design_within")
    bare = dict(c, engine_expected=None)
    item = dict(args=c["args"], **engine.run(c))
    with pytest.raises(SystemExit, match="nothing is judged"):
        check.evaluate(
            dict(observations={c["tool"]: {c["case"]: item}}),
            engine_mode=True,
            selected=[bare],
        )


def test_tool_result_missing_every_expected_field_fails():
    c = _one("thin_wall")
    item = dict(args=c["args"], response="result", result={})
    rows, out = check.evaluate(
        dict(observations={c["tool"]: {c["case"]: item}}), selected=[c]
    )
    assert out == {(c["tool"], c["case"]): False}
    assert rows and "match" not in {r[-1] for r in rows}


@pytest.mark.parametrize(
    "item",
    [
        dict(response="no_reply", error="no reply"),
        dict(response="rpc_error", error="JSON-RPC -32603: Internal error"),
        dict(response="rpc_error", error="JSON-RPC -32700: Parse error"),
        dict(response="tool_error", error="TypeError: x is undefined"),
        dict(response="adapter_error", error="TypeError: unsupported operand"),
        dict(error="Input refused. no response type recorded"),
    ],
    ids=["no-reply", "internal", "parse", "tool-fault", "adapter", "unclassified"],
)
def test_refusal_case_needs_an_input_rejection(item):
    c = _one("factor_without_type")
    obs = {c["tool"]: {c["case"]: dict(args=c["args"], **item)}}
    rows, out = check.evaluate(dict(observations=obs), selected=[c])
    assert out == {(c["tool"], c["case"]): False}
    assert rows[0][-1] == "wrong"


def test_captured_refusals_are_input_rejections():
    for c in cases.CASES:
        if c["expected"] == cases.REFUSED:
            item = _CAPTURE["observations"][c["tool"]][c["case"]]
            assert item["response"] == "refused", c["case"]
            assert item["error"].startswith("Input refused.")


def test_capture_classifies_each_reply_kind():
    capture = _load("capture")
    ok = dict(result=dict(content=[dict(text="{}")], isError=True))
    assert capture.item(None, {})["response"] == "no_reply"
    assert (
        capture.item(dict(error=dict(code=-32603, message="Internal error")), {})[
            "response"
        ]
        == "rpc_error"
    )
    assert capture.item(ok, {})["response"] == "tool_error"
    ok["result"]["content"][0]["text"] = "Input refused. smys_mpa: must be finite"
    assert capture.item(ok, {})["response"] == "refused"


def test_engine_adapter_exception_is_not_a_refusal():
    c = _one("operational")
    out = engine.run(dict(c, args=dict(c["args"], effective_tension_kn=None)))
    assert out["response"] == "adapter_error", out
    obs = {c["tool"]: {c["case"]: dict(args=c["args"], **out)}}
    refusal = dict(c, expected=cases.REFUSED)
    assert check.evaluate(dict(observations=obs), selected=[refusal])[1] == {
        (c["tool"], c["case"]): False
    }


def test_engine_refusal_is_raised_by_digitalmodel():
    for c in cases.CASES:
        if c["expected"] == cases.REFUSED and not c["interface_only"]:
            out = engine.run(c)
            if c["engine_gap"]:
                assert out["response"] == "result", c["case"]
            else:
                assert out["response"] == "refused", (c["case"], out)


# --- unusual inputs to the comparison itself ---------------------------------


def test_compare_accepts_numpy_scalars():
    assert check.compare(np.int64(3), 3.0, 1e-9)[0] == "match"
    assert check.compare(np.int32(3), np.int32(3), 1e-9)[0] == "match"
    assert check.compare(np.int32(0), 0.0, 1e-9)[0] == "match"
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


# Functions that accept NaN or infinity in the first input, with the issue that records it.
# None on main since #6218 (which closed #6187 and #6188). Add an entry as (tool, field): issue.
NAN_GAPS: dict = {}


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
    assert out["response"] == "refused", out


def _numpy(x, integer=np.int64):
    if isinstance(x, dict):
        return {k: _numpy(v, integer) for k, v in x.items()}
    if isinstance(x, list):
        return [_numpy(v, integer) for v in x]
    if isinstance(x, bool) or not isinstance(x, (int, float)):
        return x
    return integer(x) if isinstance(x, int) else np.float64(x)


# Tools whose function refuses NumPy scalars, with the issue. None on main since #5992 and #6174 closed.
NUMPY_GAPS: set = set()


@pytest.mark.parametrize("integer", [np.int64, np.int32], ids=["int64", "int32"])
@pytest.mark.parametrize(
    "c",
    [c for c in cases.CASES if c["expected"] != cases.REFUSED],
    ids=[i for i, c in zip(_IDS, cases.CASES) if c["expected"] != cases.REFUSED],
)
def test_engine_numpy_scalars_give_the_same_result(c, integer):
    plain = engine.run(c)
    numpy = engine.run(dict(c, args=_numpy(c["args"], integer)))
    if c["tool"] in NUMPY_GAPS and any(isinstance(v, int) for v in _flat(c["args"])):
        assert "error" in numpy, "recorded NumPy gap now passes: remove it"
        return
    assert plain["response"] == numpy["response"] == "result", numpy
    assert plain["result"].keys() == numpy["result"].keys()
    for field, value in plain.get("result", {}).items():
        if isinstance(value, float):
            assert check.is_number(numpy["result"][field])
            assert numpy["result"][field] == pytest.approx(value, rel=1e-15, abs=0)
        else:
            assert numpy["result"][field] == value


def _flat(x):
    if isinstance(x, dict):
        for v in x.values():
            yield from _flat(v)
    elif isinstance(x, list):
        for v in x:
            yield from _flat(v)
    elif not isinstance(x, bool):
        yield x


@pytest.mark.parametrize("engine_mode", [False, True])
def test_absence_requires_an_omitted_key(engine_mode):
    c = _one("geometry_only")
    result = dict(c["expected"])
    item = dict(args=c["args"], response="result", result=result)
    obs = {c["tool"]: {c["case"]: item}}
    _, out = check.evaluate(dict(observations=obs), engine_mode, [c])
    assert not out[c["tool"], c["case"]]


@pytest.mark.parametrize("bad", ["absent", None, False, math.nan, "", 10**400])
def test_invalid_engine_value_is_judged(bad):
    c = _one("operational")
    item = dict(args=c["args"], **engine.run(c))
    item["result"]["yield_tension_kn"] = bad
    obs = {c["tool"]: {c["case"]: item}}
    _, out = check.evaluate(dict(observations=obs), True, [c])
    assert not out[c["tool"], c["case"]]


def test_missing_engine_value_cannot_hide_behind_a_matching_field():
    c = _one("operational")
    item = dict(args=c["args"], **engine.run(c))
    del item["result"]["yield_tension_kn"]
    obs = {c["tool"]: {c["case"]: item}}
    _, out = check.evaluate(dict(observations=obs), True, [c])
    assert not out[c["tool"], c["case"]]


@pytest.mark.parametrize("error", [None, "", "Internal error"])
def test_refused_label_alone_is_insufficient(error):
    c = _one("factor_without_type")
    item = dict(args=c["args"], response="refused")
    if error is not None:
        item["error"] = error
    obs = {c["tool"]: {c["case"]: item}}
    _, out = check.evaluate(dict(observations=obs), selected=[c])
    assert not out[c["tool"], c["case"]]


def test_success_requires_a_result_response():
    c = _one("thin_wall")
    item = dict(args=c["args"], response="no_reply", result=c["expected"])
    obs = {c["tool"]: {c["case"]: item}}
    _, out = check.evaluate(dict(observations=obs), selected=[c])
    assert not out[c["tool"], c["case"]]


def test_capture_rejects_string_error_flag():
    capture = _load("capture")
    msg = dict(result=dict(content=[dict(text="Input refused.")], isError="false"))
    assert capture.item(msg, {})["response"] == "tool_error"


def test_bool_cannot_replace_numeric_argument():
    c = _one("integers_zero_alpha")
    item = _CAPTURE["observations"][c["tool"]][c["case"]]
    args = dict(item["args"], expansion_coefficient_per_c=False)
    obs = {c["tool"]: {c["case"]: dict(item, args=args)}}
    with pytest.raises(SystemExit, match="out of date"):
        check.evaluate(dict(observations=obs), selected=[c])


def test_live_boolean_is_not_an_integer():
    capture = json.loads((_DIR / "observations.json").read_text(encoding="utf-8"))
    result = capture["observations"]["propagating_buckle"]["deep"]["result"]
    result["depth_exceeds_transition"] = 1
    assert check.live_differences(capture)


@pytest.mark.parametrize("tol", [True, math.inf, math.nan, None, "", -1, 1e300])
def test_invalid_tolerance_cannot_pass(tol):
    with pytest.raises(ValueError):
        check.compare(0, 0, tol)


@pytest.mark.parametrize("bad", [math.nan, math.inf, None, False, "", "0", -1])
def test_invalid_utilisation_cannot_pass(bad):
    with pytest.raises(ValueError):
        cases.grade(bad)


def test_engine_numpy_sweep_checks_verdict(monkeypatch):
    c = _one("operational")
    run = engine.run

    def changed_verdict(case):
        item = run(case)
        if isinstance(case["args"]["smys_mpa"], np.integer):
            item["result"]["pass_fail"] = "FAIL"
        return item

    monkeypatch.setattr(engine, "run", changed_verdict)
    with pytest.raises(AssertionError):
        test_engine_numpy_scalars_give_the_same_result(c, np.int32)


def test_signed_bending_has_no_pressure_credit():
    # API RP 1111 Eq. (13), bending-only case. 2 * 0.015 / (0.0159 / 0.6478)
    result = cases.bending(0.3239, 0.0159, 450, -1.5, 0, 10, 0, 0.7, 2)
    assert result["utilisation"] == pytest.approx(1.22226415)
    assert result["pass_fail"] == "FAIL"


@pytest.mark.parametrize(
    "name,field,bad",
    [
        ("operational", "effective_tension_kn", False),
        ("pressure_at_limit", "internal_pressure_mpa", True),
        ("installation", "ovality_percent", True),
        ("installation", "external_pressure_mpa", -1),
        ("b31_4", "design_pressure_mpa", True),
        ("checked", "ovality_percent", False),
        ("high_tol_corr", "fabrication_tolerance_pct", "1"),
        ("design_within", "design_pressure_mpa", math.nan),
        ("upper_limits", "expansion_coefficient_per_c", 1e300),
    ],
)
def test_adapter_cannot_report_a_result_for_invalid_data(name, field, bad):
    c = _one(name)
    item = engine.run(dict(c, args=dict(c["args"], **{field: bad})))
    assert item["response"] != "result"


def test_readme_matches_engine_and_replay():
    from digitalmodel.hydrostatics.fluid_column import G_STANDARD

    readme = (_DIR / "README.md").read_text(encoding="utf-8")
    assert f"g default `G_STANDARD` = {G_STANDARD}" in readme
    rows, tool_out = check.evaluate(_CAPTURE)
    _, engine_out = check.evaluate(dict(observations=check.engine_items()), True)
    assert check.markdown(rows, tool_out, engine_out) in readme


@pytest.mark.parametrize("bad", [math.nan, None, "FAIL", "", 0, -1, 1e300])
def test_verdict_requires_a_boolean(bad):
    with pytest.raises(TypeError):
        engine.verdict(bad)


def test_containment_reference_requires_wall_after_deductions():
    with pytest.raises(ValueError):
        cases.containment(0.3239, 0.0159, 450, 535, "normal", corr=0.0159)


def test_jtube_angle_cannot_be_a_boolean():
    c = _one("vertical_lift")
    args = dict(c["args"], path=[cases.straight(150, True)])
    assert engine.run(dict(c, args=args))["response"] == "adapter_error"


def test_unused_design_pressure_cannot_be_an_empty_object():
    c = _one("design_within")
    args = dict(c["args"], design_pressure_mpa={})
    assert engine.run(dict(c, args=args))["response"] == "adapter_error"


def test_invalid_overbend_cannot_hide_behind_sagbend():
    with pytest.raises(ValueError):
        cases.slay_check(0.3239, 0.0159, 450, 150, 110, 200, math.nan, 0.5, 0.7, 1, 2)


def test_external_pressure_cannot_pass_internal_loading_reference():
    with pytest.raises(ValueError):
        cases.combined(0.3239, 0.0159, 450, 535, 0, 5, 0, 0.9)


def test_slay_radius_limit_in_decimal_metres():
    def at_radius(radius):
        return cases.slay_check(0.3239, 0.0159, 450, radius, 110, 0, 0, 0.5, 0.7, 1, 2)

    assert at_radius(3.239)["sagbend_strain"] == 0.05
    with pytest.raises(ValueError):
        at_radius(3.2)


@pytest.mark.parametrize(
    "formula,args",
    [
        (cases.combined, (0.3239, 0.0159, 450, 535, 20, 5, False, 0.9)),
        (cases.bending, (0.3239, 0.0159, 450, True, 0, 10, 0, 0.7, 2)),
        (cases.slay_check, (0.3239, 0.0159, 450, 150, 110, 200, 0, 0.5, 0.7, 0, 2)),
        (cases.arc_tension, (50, 0, 0.2, 10, 0, math.pi / 2, -1)),
        (cases.bending, (0.5, 0.01, 450, 0, 0, 0, 0, 0.7, -1)),
        (cases.bending, (0.51, 0.01, 450, 0, 0, 0, 0, 0.7, 2)),
    ],
)
def test_bad_reference_input_cannot_produce_a_pass(formula, args):
    with pytest.raises(ValueError):
        formula(*args)
