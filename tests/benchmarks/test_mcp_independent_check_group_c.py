"""Independent check of the group C Deckhand MCP tools (benchmarks/mcp_independent_check/group_c).

Two channels per case. ``direct`` calls the digitalmodel (or worldenergydata) function the
tool is ported from; it is skipped only when the optional worldenergydata package itself is absent
(any other import failure fails). ``mcp`` replays the
captured live reply in ``group_c/capture``; no network call is made. A case with a confirmed
finding names its issue in ``known_gap`` for that channel and runs as a strict xfail, so a
fix turns it into a failure that asks for the mark to be removed.
"""

from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace

import pytest

GROUP_C = Path(__file__).resolve().parents[2] / "benchmarks" / "mcp_independent_check" / "group_c"


def _load_runner():
    spec = importlib.util.spec_from_file_location("mcp_group_c_check", GROUP_C / "check_c.py")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


RUNNER = _load_runner()
MODULES = {tool: RUNNER.load(tool) for tool in RUNNER.TOOLS}


class KnownGapError(Exception):
    """Only the documented failure can satisfy a strict xfail."""


def _params(channel):
    for tool, module in MODULES.items():
        for case in module.CASES:
            if channel not in case.get("channels", ("mcp", "direct")):
                continue
            marks = []
            gap = case.get("known_gap", {}).get(channel)
            if gap:
                marks.append(pytest.mark.xfail(strict=True, raises=KnownGapError, reason=f"known gap {gap}"))
            yield pytest.param(tool, case, id=f"{tool}-{case['id']}", marks=marks)


def test_every_tool_has_six_cases_of_each_required_kind():
    for tool, module in MODULES.items():
        kinds = {c["kind"] for c in module.CASES}
        assert len(module.CASES) >= 6, tool
        assert {"typical", "limit", "unusual"} <= kinds, tool
        assert module.UNITS_AND_DEFAULTS, tool


@pytest.mark.parametrize(("tool", "case"), list(_params("mcp")))
def test_mcp_reply_matches_independent_value(tool, case):
    capture = json.loads((GROUP_C / "capture" / f"{tool}.json").read_text(encoding="utf-8"))
    item = capture["replies"][case["id"]]
    assert RUNNER.args_match(item["args"], case["args"]), "inputs changed: refresh the capture with --live"
    rows = RUNNER.mcp_rows(case, item)
    bad = [r for r in rows if r[-1] not in RUNNER.PASSING]
    assert not bad, bad


@pytest.mark.parametrize(("tool", "case"), list(_params("direct")))
def test_ported_function_matches_independent_value(tool, case):
    rows = RUNNER.direct_rows(MODULES[tool], case)
    if rows[0][-1] == "not run":  # only the optional package itself being absent gives this verdict
        pytest.skip(rows[0][2])
    if case.get("known_gap", {}).get("direct") and rows[0][-1] == "unexpected raise":
        if rows[0][2] == case["gap_error"]:
            raise KnownGapError(rows[0][2])
    bad = [r for r in rows if r[-1] not in RUNNER.PASSING]
    assert not bad, bad


# --- The runner itself: a required refusal, a skip and an input mismatch cannot pass silently. ---


def _case(tool, case_id):
    return next(c for c in MODULES[tool].CASES if c["id"] == case_id)


def _verdict(fn, case):
    return RUNNER.direct_rows(SimpleNamespace(direct=fn), case)[0][-1]


def _boom(exc):
    def fn(_):
        raise exc

    return fn


def test_required_refusal_fails_on_a_normal_return_or_the_wrong_exception():
    case = _case("corrosion_capacity", "unusual_100c_missing_reduction_refused")
    assert _verdict(lambda a: {}, case) not in RUNNER.PASSING
    assert _verdict(lambda a: 1 / 0, case) not in RUNNER.PASSING
    assert _verdict(_boom(ValueError("unrelated message")), case) not in RUNNER.PASSING
    right = ValueError("smts_derating_psi is required above 50 degC: reduced for temperature")
    assert _verdict(_boom(right), case) == "raised"


def test_every_direct_refusal_names_what_the_function_must_do():
    for tool, module in MODULES.items():
        for c in module.CASES:
            if c["expected"].get("refused") and "direct" in c.get("channels", ("mcp", "direct")):
                assert c.get("direct_expected"), (tool, c["id"])


def test_schema_only_rows_are_reported_and_never_counted_as_passes():
    case = _case("wind_lcoe", "unusual_energy_above_8760_refused")
    rows = RUNNER.direct_rows(SimpleNamespace(direct=lambda a: {"lcoe_usd_per_mwh": 1.0}), case)
    assert rows[0][-1] == "schema only" and "schema only" not in RUNNER.PASSING
    assert RUNNER.case_state([("mcp", "", "", "", "", "", "refused")] + [("direct",) + rows[0]]) == "pass"


def test_zero_bore_pipe_must_raise():
    case = _case("corrosion_capacity", "unusual_diameter_equal_twice_wall_refused")
    assert case["direct_expected"] == {"raises": "ValueError", "match": "2t < D, else no pipe bore"}
    assert _verdict(lambda a: {"capacity_pressure_psi": 125449.610}, case) == "missed raise"


def test_only_the_optional_package_being_absent_leaves_a_row_unchecked():
    case = _case("cost_escalation_factor", "typical_tool_example_2010_to_2020")
    absent = ModuleNotFoundError("No module named 'worldenergydata'", name="worldenergydata")
    assert _verdict(_boom(absent), case) == "not run"
    for exc in (
        ModuleNotFoundError("No module named 'digitalmodel'", name="digitalmodel"),
        ModuleNotFoundError("No module named 'worldenergydata.cost'", name="worldenergydata.cost"),
        ImportError("cannot import name 'mcp_tool'"),
    ):
        assert _verdict(_boom(exc), case) == "unexpected raise", exc


def test_strict_fails_on_unchecked_cases_and_findings():
    assert RUNNER.exit_code({("t", "a"): "pass"}, strict=True) == 0
    assert RUNNER.exit_code({("t", "a"): "pass", ("t", "b"): "unchecked"}, strict=True) == 1
    assert RUNNER.exit_code({("t", "a"): "fail"}, strict=True) == 1
    assert RUNNER.exit_code({("t", "a"): "unchecked"}, strict=False) == 0
    assert RUNNER.case_state([("direct", "import", "", "", "", "", "not run")]) == "unchecked"


def test_strict_filtered_run_without_packages_exits_nonzero():
    """The second reader's reproduction: python -S hides site-packages, so nothing imports."""
    run = subprocess.run(
        [sys.executable, "-S", str(GROUP_C / "check_c.py"), "--tool", "cost_escalation_factor", "--strict"],
        capture_output=True, text=True, env={"PYTHONPATH": "", "PATH": ""}, check=False,
    )
    assert run.returncode == 1, run.stderr
    assert "0 of 12 cases pass" in run.stderr


def test_inputs_match_allows_only_last_bit_float_differences():
    a = {"q": [774.5677163510708, 1], "m": "exponential"}
    assert RUNNER.args_match(a, {"q": [774.5677163510707, 1], "m": "exponential"})
    assert not RUNNER.args_match(a, {"q": [774.5677163510708 * (1 + 1e-9), 1], "m": "exponential"})
    assert not RUNNER.args_match(a, {"q": [774.5677163510708, 1.5], "m": "exponential"})
    assert not RUNNER.args_match(a, {"q": [774.5677163510708, True], "m": "exponential"})
    assert not RUNNER.args_match(a, {"q": [774.5677163510708], "m": "exponential"})
    assert not RUNNER.args_match({"x": float("nan")}, {"x": float("nan")})


def test_compare_accepts_numpy_integers_and_refuses_nan_or_a_missing_field():
    np = pytest.importorskip("numpy")
    assert RUNNER.compare(19387, np.int32(19387), {"rel": 1e-9})[1] == "match"
    assert RUNNER.compare(19387, np.int64(19387), {"rel": 1e-9})[1] == "match"
    assert RUNNER.compare(1.0, float("nan"), {"rel": 1e-9})[1] == "missing number"
    assert RUNNER.compare(1.0, RUNNER.lookup({}, "absent_column"), {"rel": 1e-9})[1] == "missing number"
    assert RUNNER.compare(1.0, True, {"rel": 1e-9})[1] == "missing number"


def test_capture_holds_no_name_on_the_identifier_deny_list():
    red = RUNNER.redactor()
    for path in sorted((GROUP_C / "capture").glob("*.json")):
        data = json.loads(path.read_text(encoding="utf-8"))
        assert RUNNER.redact(data, red) == data, path.name


def test_a_refusal_for_the_wrong_reason_fails_on_both_channels():
    """The second reader's third-round reproduction: right exception type and refusal prefix, wrong reason."""
    case = _case("pile_axial_capacity_clay", "unusual_wall_half_diameter_refused")
    direct = RUNNER.direct_rows(SimpleNamespace(direct=_boom(ValueError("could not convert string to float"))), case)
    live = RUNNER.mcp_rows(case, {"error": "Input refused. Unknown argument."})
    assert direct[0][-1] == "wrong reason"
    assert live[0][-1] == "wrong reason"
    assert RUNNER.case_state([("direct",) + direct[0], ("mcp",) + live[0]]) == "fail"
    right_direct = _boom(ValueError("wall_thickness_m must be less than half the pile diameter"))
    assert _verdict(right_direct, case) == "raised"
    right_live = "Input refused. wall_thickness_m must be less than half of outside_diameter_m. Received: ..."
    assert RUNNER.mcp_rows(case, {"error": right_live})[0][-1] == "refused"


def test_every_claimed_rejection_names_a_case_specific_reason():
    for tool, module in MODULES.items():
        for c in module.CASES:
            channels = c.get("channels", ("mcp", "direct"))
            if c["expected"].get("refused") and "mcp" in channels:
                assert RUNNER._reason(c.get("refusal_match")), (tool, c["id"])
            want = c.get("direct_expected", c["expected"])
            if want.get("raises") and "direct" in channels:
                assert RUNNER._reason(want.get("match")), (tool, c["id"])


@pytest.mark.parametrize(
    "case_text",
    [
        'dict(id="r", expected={"refused": True}, direct_expected={"raises": "ValueError", "match": "wall too thick"})',
        'dict(id="r", expected={"refused": True}, refusal_match="wall too thick", direct_expected={"raises": "ValueError"})',
        'dict(id="r", expected={"refused": True}, refusal_match="", direct_expected={"raises": "ValueError", "match": "x"})',
        'dict(id="r", channels=("direct",), expected={"raises": "ValueError", "match": ""})',
    ],
)
def test_loader_refuses_a_rejection_without_a_reason(tmp_path, monkeypatch, case_text):
    filler = "".join(
        f'dict(id="v{i}", kind="typical", status="confirmed", source="s", note="n", args={{}}, expected={{"x": 1}}),'
        for i in range(6)
    )
    bad = case_text.replace("dict(", 'dict(kind="unusual", status="confirmed", source="s", note="n", args={}, ', 1)
    (tmp_path / "fake_tool.py").write_text(f'TOOL = "fake_tool"\nCASES = [{filler} {bad}]\n', encoding="utf-8")
    monkeypatch.setattr(RUNNER, "CASE_DIR", tmp_path)
    with pytest.raises(AssertionError):
        RUNNER.load("fake_tool")
    good = 'refusal_match="wall too thick", direct_expected={"raises": "ValueError", "match": "wall too thick"}'
    ok = f'dict(id="r", kind="unusual", status="confirmed", source="s", note="n", args={{}}, expected={{"refused": True}}, {good})'
    (tmp_path / "fake_tool.py").write_text(f'TOOL = "fake_tool"\nCASES = [{filler} {ok}]\n', encoding="utf-8")
    assert len(RUNNER.load("fake_tool").CASES) == 7  # the same file with both reasons loads


@pytest.mark.parametrize("error", [None, False, "", "Input refused. Wrong field. Received: {reason}"])
def test_refusal_requires_a_reason_before_the_echo(error):
    case = _case("pile_axial_capacity_clay", "unusual_wall_half_diameter_refused")
    if isinstance(error, str):
        error = error.format(reason=case["refusal_match"])
    assert RUNNER.mcp_rows(case, {"error": error})[0][-1] not in RUNNER.PASSING


def test_refusal_prefix_and_generic_geometry_error_are_insufficient():
    assert not RUNNER._reason("Input refused.")
    case = _case("corrosion_capacity", "unusual_diameter_equal_twice_wall_refused")
    assert _verdict(_boom(ValueError("Invalid geometry: unrelated dimension")), case) == "wrong reason"


def test_no_fields_compared_cannot_pass_with_another_channel():
    module = SimpleNamespace(DIRECT_FIELDS=set(), direct=lambda a: {})
    case = dict(args={}, expected={"x": 1})
    for rows in (RUNNER.direct_rows(module, case), RUNNER.mcp_rows(dict(expected={}), {"result": {}})):
        assert RUNNER.case_state([("match",), *rows]) != "pass"


def test_absent_means_no_such_field():
    case = dict(expected={"rates.1": "absent"})
    assert RUNNER.mcp_rows(case, {"result": {"rates": [1]}})[0][-1] == "match"
    assert RUNNER.mcp_rows(case, {"result": {"rates": [1, "absent"]}})[0][-1] == "wrong value"


def test_nonfinite_and_non_scalar_numbers_cannot_match():
    np = pytest.importorskip("numpy")
    assert not RUNNER.args_match(float("inf"), float("inf"))
    assert not RUNNER.args_match(1.0, 10**400)
    for value in (10**400, np.timedelta64(1, "D"), np.timedelta64(1, "ns")):
        assert RUNNER.compare(1, value, {})[1] == "missing number"


@pytest.mark.parametrize("tool, case_id", [
    ("pile_axial_capacity_clay", "unusual_nan_diameter_direct"),
    ("decline_and_eur", "unusual_nan_rate_direct"),
])
def test_fixed_nan_refusals_are_checked(tool, case_id):
    case = _case(tool, case_id)
    assert "direct" not in case.get("known_gap", {})
    assert RUNNER.direct_rows(MODULES[tool], case)[0][-1] == "raised"


def test_known_gap_does_not_hide_an_unrelated_failure(monkeypatch):
    tool = "cost_escalation_factor"
    case = _case(tool, "unusual_numpy_integer_inputs_direct")
    monkeypatch.setattr(MODULES[tool], "direct", _boom(ImportError("missing dependency")))
    param = next(p for p in _params("direct") if p.values == (tool, case))
    assert param.marks[0].kwargs.get("raises") is KnownGapError
    with pytest.raises(AssertionError, match="missing dependency"):
        test_ported_function_matches_independent_value(tool, case)


def test_small_angle_bearing_factor_cannot_be_zero():
    case = _case("mudmat_bearing_capacity", "unusual_small_friction_angle_table44_phi2")
    # Hansen N_gamma at 2 degrees, EM 1110-1-1905 Table 4-4 rounded to 0.01.
    for value, verdict in [(0.010301267891404058, "match"), (0, "wrong value")]:
        rows = RUNNER.mcp_rows(case, {"result": {"bearing_factors": {"ngamma": value}}})
        assert next(row[-1] for row in rows if row[0] == "bearing_factors.ngamma") == verdict


@pytest.mark.parametrize("rates", [None, [], {}, False, "absent", {"0": 0.28095}])
def test_missing_second_rate_requires_a_list_with_one_root(rates):
    case = _case("cash_flow_value", "published_numpy_irr_28_percent")
    item = {"result": {"irr_per_period": 0.28095, "rates_per_period": rates}}
    assert RUNNER.case_state(RUNNER.mcp_rows(case, item)) == "fail"


@pytest.mark.parametrize("case_id, rates", [
    ("limit_double_root_one_rate", []),
    ("limit_double_root_one_rate", [0.01]),
    ("nonlinear_two_positive_roots_no_irr", [0.1, 0.2, 0.3]),
    ("unusual_numpy_irr_two_nonnegative_roots", [-0.8702012475, 0.0885983385, 0.7095595277, 1]),
])
def test_irr_root_list_must_be_complete_on_both_channels(case_id, rates):
    tool = "cash_flow_value"
    case = _case(tool, case_id)
    capture = json.loads((GROUP_C / "capture" / f"{tool}.json").read_text(encoding="utf-8"))
    original = capture["replies"][case_id]["result"]
    for result, expected_state in [(original, "pass"), (dict(original, rates_per_period=rates), "fail")]:
        module = SimpleNamespace(direct=lambda _, r=result: r, DIRECT_FIELDS=MODULES[tool].DIRECT_FIELDS)
        assert RUNNER.case_state(RUNNER.mcp_rows(case, {"result": result})) == expected_state
        assert RUNNER.case_state(RUNNER.direct_rows(module, case)) == expected_state
