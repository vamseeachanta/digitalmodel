"""Process piping, thermal and water pipelines benchmark: benchmarks/process_thermal/cases.yaml.

Each case runs through the public API (benchmarks/process_thermal/run.py) and is
compared with a standard, textbook, published or hand-checked value. A case
that disagrees is a finding with an open benchmark-gap issue; it is marked
xfail (strict) here until the module is fixed, so a fix shows up as XPASS.
Cases marked ``assumed`` (value not confirmed from two sources) run but are
not scored.
"""

from __future__ import annotations

import copy
import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "process_thermal" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_process_thermal_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()
SCORED = [c for c in CASES if not c.get("assumed")]

# Case id -> issue for a known discrepancy (do not change the module here).
# #5992, #5997, #5998, #5995 and #6001 were fixed on main (#6166, #6089, #6197,
# #6256, #6257); their cases now pass.
KNOWN_GAPS: dict[str, str] = {
    "mat-en10025-s355-tensile-3-16mm": "#5999: S355 SMTS 510 MPa is the t < 3 mm value; 470 MPa for 3-16 mm",
    "mat-en10025-s275-tensile-3-16mm": "#5999: S275 SMTS 430 MPa is the t < 3 mm value; 410 MPa for 3-16 mm",
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"b313-": 8, "b31": 14, "hydro-": 2, "line-": 1, "npsh-": 2, "thermal-growth-": 6,
          "anchor-force-": 3, "cw-": 6, "dw-": 4, "hw-": 4, "korteweg-": 3, "joukowsky-": 3,
          "surge-": 2, "ca-": 10, "mat-": 8, "lp-": 6, "heat-": 8, "cool-": 5, "dc-": 2, "iso8861-": 1}

# Deckhand MCP tools whose ported functions are scored here.
MCP_TOOLS = {"pipe_wall_thickness", "thermal_growth"}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    if case.get("assumed"):
        marks.append(pytest.mark.skip(reason=f"assumed, not scored: {case['assumed']}"))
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


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_mcp_tools_are_covered():
    named = {c["mcp_tool"] for c in SCORED if c.get("mcp_tool")}
    assert MCP_TOOLS <= named


def test_known_gaps_name_scored_cases():
    ids = {c["id"] for c in SCORED}
    assert set(KNOWN_GAPS) <= ids


def test_case_count_in_range():
    assert 40 <= len(SCORED) <= 100


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assert f"{passed}/{len(SCORED)} cases pass" in out.getvalue()
    assert passed == len(SCORED) - len(KNOWN_GAPS)


def _case(case_id):
    return copy.deepcopy(next(c for c in CASES if c["id"] == case_id))


def test_refusal_adapter_reports_a_return():
    out = run._refusal({"call": "math:hypot", "kwargs": {}})  # hypot() returns 0.0
    assert out == {"refused": False, "result": 0.0}


def test_refusal_adapter_rejects_missing_arguments():
    # A call that cannot bind is a broken case, never a refusal.
    for call in ("math:sqrt", "builtins:abs"):
        out = run._refusal({"call": call, "kwargs": {}})
        assert out["refused"] is None and out["result"].startswith("case error")


def test_misspelt_constructor_argument_is_not_a_refusal():
    # Second reader's reproduction: valid pressure, misspelt keyword.
    case = _case("b313-nan-pressure-refused")
    kw = case["inputs"]["kwargs"]["design"]["kwargs"]
    kw["pressure_pa"] = 5000000.0
    kw["qualty_factor"] = kw.pop("quality_factor")
    result = run.run_case(case)
    assert result["passes"] is False
    assert "quality_factor" in result["detail"]


def test_missing_constructor_argument_is_not_a_refusal():
    case = _case("b313-nan-pressure-refused")
    case["inputs"]["kwargs"]["design"]["kwargs"].pop("quality_factor")
    assert run.run_case(case)["passes"] is False


def test_refusal_of_another_input_does_not_count():
    # NaN pressure is still present, but y is also invalid: the control fails.
    case = _case("b313-nan-pressure-refused")
    case["inputs"]["kwargs"]["design"]["kwargs"]["y"] = -1.0
    result = run.run_case(case)
    assert result["passes"] is False and "control call" in result["detail"]
    # A negative length elsewhere makes the control call fail too.
    case = _case("dw-nan-flow-refused")
    case["inputs"]["kwargs"]["length_m"] = -1.0
    result = run.run_case(case)
    assert result["passes"] is False and "control call" in result["detail"]


def test_refusal_must_match_the_named_exception_and_text():
    case = _case("lp-unknown-schedule-refused")
    case["inputs"]["refuses"]["raises"] = "ValueError"  # the module raises KeyError
    result = run.run_case(case)
    assert result["passes"] is False and "not the expected refusal" in result["detail"]
    case = _case("b313-nan-pressure-refused")
    case["inputs"]["refuses"]["match"] = "outside_diameter_m"
    assert run.run_case(case)["passes"] is False


def test_valid_input_in_a_refusal_case_fails():
    case = _case("b313-nan-pressure-refused")
    case["inputs"]["kwargs"]["design"]["kwargs"]["pressure_pa"] = 5.0e6
    assert run.run_case(case)["passes"] is False


@pytest.mark.parametrize(
    "case", [c for c in CASES if c.get("expected", {}).get("refused") is True],
    ids=lambda c: c["id"])
def test_expected_refusal_names_exception_input_and_valid_value(case):
    rule = case["inputs"]["refuses"]
    assert {"raises", "match", "input", "valid"} <= set(rule) <= {
        "raises", "match", "input", "valid", "by"}
    names = [rule["raises"]] if isinstance(rule["raises"], str) else rule["raises"]
    assert set(names) <= {"ValueError", "TypeError", "KeyError"}
    assert rule["match"].strip()


def test_source_has_only_type_and_ref():
    # An unquoted comma-and-colon in a flow-style ref splits it into extra keys.
    for case in CASES:
        assert set(case["source"]) == {"type", "ref"}, case["id"]


def test_int64_builder_gives_a_numpy_integer():
    import numpy as np

    value = run._build({"int64": 7})
    assert isinstance(value, np.int64) and value == 7


def test_conversion_error_in_the_bad_input_is_not_a_refusal():
    # Second reader's reproduction (round 3): numpy.int64("length_m") raises a
    # ValueError whose text names the input; that is a broken fixture.
    case = _case("dw-bool-length-refused")
    case["inputs"]["kwargs"]["length_m"] = {"int64": "length_m"}
    result = run.run_case(case)
    assert result["passes"] is False
    assert result["detail"].startswith("case error")


def test_conversion_error_inside_a_constructor_is_not_a_refusal():
    case = _case("b313-nan-pressure-refused")
    case["inputs"]["kwargs"]["design"]["kwargs"]["pressure_pa"] = {"int64": "pressure_pa"}
    result = run.run_case(case)
    assert result["passes"] is False
    assert result["detail"].startswith("case error")


# A function that takes a keyword and a constructor that refuses a bad value
# (Fraction(numerator="x") raises ValueError), to test ``refuses.by``.
_CTOR_CASE = {
    "call": "copy:copy",
    "refuses": {"raises": "ValueError", "match": "Fraction", "input": "x.kwargs.numerator",
                "valid": 3},
    "kwargs": {"x": {"new": "fractions:Fraction", "kwargs": {"numerator": "x"}}},
}


def test_constructor_refusal_counts_only_when_targeted():
    case = copy.deepcopy(_CTOR_CASE)
    out = run._refusal(case)  # the called function is the validator by default
    assert out["refused"] is None and out["result"].startswith("case error")
    case["refuses"]["by"] = "x"  # the constructor is named as the validator
    assert run._refusal(case)["refused"] is True


def test_targeted_constructor_must_enclose_the_bad_input():
    case = copy.deepcopy(_CTOR_CASE)
    case["refuses"]["by"] = "y"
    out = run._refusal(case)
    assert out["refused"] is None and "refuses.by" in out["result"]


def test_targeted_constructor_does_not_excuse_a_conversion_error():
    case = copy.deepcopy(_CTOR_CASE)
    case["refuses"]["by"] = "x"
    case["kwargs"]["x"]["kwargs"]["numerator"] = {"int64": "Fraction"}
    out = run._refusal(case)
    assert out["refused"] is None and out["result"].startswith("case error")


def test_targeted_constructor_that_accepts_is_not_a_refusal():
    case = copy.deepcopy(_CTOR_CASE)
    case["refuses"]["by"] = "x"
    case["kwargs"]["x"]["kwargs"]["numerator"] = 7
    out = run._refusal(case)
    assert out["refused"] is False


def test_nan_and_numpy_int32_outputs_are_compared_safely():
    import numpy as np

    assert run._within(float("nan"), 1.0, {"rel": 1.0e-6}) == (False, float("inf"))
    value = run._extract({"n": np.int32(5)}, "n")
    assert type(value) is int and value == 5
    assert run._within(value, 5, {"rel": 1.0e-9})[0]


def test_numpy_int32_bad_input_reaches_the_validator():
    import numpy as np

    # A numpy.int32 given as the input itself reaches the validator unchanged.
    case = copy.deepcopy(_CTOR_CASE)
    case["refuses"]["by"] = "x"
    case["kwargs"]["x"]["kwargs"]["numerator"] = np.int32(4)
    out = run._refusal(case)
    assert out["refused"] is False and out["result"] == 4


@pytest.mark.parametrize("actual, expected", [(1, True), (0, False), (2**63 - 1, 2**63 - 2)])
def test_exact_comparisons_keep_types_and_integer_precision(actual, expected):
    assert not run._within(actual, expected, {"abs": 0})[0]


@pytest.mark.parametrize("bad", [True, float("inf"), -1, float("nan"), None, "1", []])
def test_bad_tolerance_cannot_pass_even_with_a_valid_fallback(bad):
    assert not run._within(2, 1, {"rel": 1, "abs": bad})[0]


@pytest.mark.parametrize("value", [True, 1.5, "7", []])
def test_int64_fixture_does_not_coerce_nonintegers(value):
    with pytest.raises(ValueError, match="int64"):
        run._build({"int64": value})


def test_int64_limits_and_inclusive_tolerance():
    for value in (-(2**63), 2**63 - 1):
        assert run._build({"int64": value}) == value
    assert run._within(101, 100, {"rel": 0.01})[0]
    assert run._within(13, 10, {"rel": 0.3})[0]
    assert run._within(99, 100, {"abs": 1})[0]


def test_refusal_requires_a_specific_rule():
    case = _case("dw-nan-flow-refused")
    case["inputs"]["refuses"]["match"] = ""
    assert not run.run([case])[0]["passes"]
    del case["inputs"]["refuses"]
    assert not run.run([case])[0]["passes"]


def test_empty_expected_cannot_pass():
    case = _case("heat-plane-wall")
    case["expected"] = {}
    assert not run.run([case])[0]["passes"]


def test_wrong_instance_class_cannot_pass_by_member_name_alone():
    case = _case("anchor-force-12in-50K")
    case["function"] = case["call"] = "builtins:str.fully_restrained_thermal_force"
    assert not run.run([case])[0]["passes"]


def test_documented_function_must_be_the_call():
    case = _case("heat-plane-wall")
    case["function"] = "math:sqrt"
    assert not run.run([case])[0]["passes"]


@pytest.mark.parametrize("ids", [["missing"], ["heat-plane-wall", "missing"]])
def test_unknown_selection_is_an_error(ids):
    with pytest.raises(SystemExit) as exc:
        run.main(["--strict", *(arg for name in ids for arg in ("--id", name))])
    assert exc.value.code == 2


def test_empty_case_file_is_an_error(tmp_path):
    path = tmp_path / "empty.yaml"
    path.write_text("cases: []", encoding="utf-8")
    with pytest.raises(ValueError, match="empty"):
        run.load_cases(path)


def test_iso8861_heat_case_records_the_combustion_credit():
    case = _case("iso8861-heat-governs")
    # Inventions 7(3) 78 (2022), eqs. 2–5, with the benchmark's 12.5 K rise.
    qc = 2000 * 0.002 / 1.13
    gross = 300 / (1.13 * 1.01 * 12.5)
    assert case["expected"]["q"] == pytest.approx(gross + 0.6 * qc)
    assert "omits the credit" not in case["assumed"]
    low = _case("iso8861-combustion-governs")
    assert run._resolve(low["call"])(*run._build(low["args"])).q_heat_m3s == 0
    assert "gross" in low["hand_calculation"].lower()


def test_mixed_float_and_integer_do_not_lose_a_unit():
    assert not run._within(float(2**63), 2**63 - 1, {"abs": 0})[0]


def test_large_opposite_signs_at_relative_limit():
    assert run._within(1e308, -1e308, {"rel": 2})[0]


def test_broken_refusal_is_never_a_null_success():
    case = _case("dw-nan-flow-refused")
    case["inputs"]["kwargs"]["length_m"] = -1
    case["expected"]["refused"] = None
    assert not run.run([case])[0]["passes"]


def test_property_cannot_silently_drop_arguments():
    case = {"id": "property", "call": "builtins:complex.real",
            "instance": {"new": "builtins:complex", "args": [2, 3]},
            "args": [False], "expected": {"real": 2}, "units": {"real": "-"}}
    assert not run.run([case])[0]["passes"]


def test_rti_balance_does_not_rule_out_simultaneous_losses():
    case = _case("dc-return-temperature-index")
    # Equal 20% bypass and recirculation leave the two mass flows equal.
    supply = case["kwargs"]["t_supply_c"]
    rise = case["kwargs"]["dt_equipment_k"]
    exhaust = supply + rise / 0.8
    assert 0.8 * exhaust + 0.2 * supply == case["kwargs"]["t_return_c"]
    assert run.run_case(case)["rows"][0]["actual"] == 100
    assert "no bypass, no recirculation" not in case["hand_calculation"]


@pytest.mark.parametrize("grade, minimum", [("s355", 470), ("s275", 410)])
def test_tensile_band_includes_three_mm(grade, minimum):
    case = _case(f"mat-en10025-{grade}-tensile-3-16mm")
    assert "3 <= t <= 16 mm" in case["hand_calculation"]
    assert case["expected"]["smts"] == minimum


def test_nontext_assumption_cannot_hide_a_failure(tmp_path):
    path = tmp_path / "cases.yaml"
    path.write_text("cases: [{id: bad, assumed: .nan}]", encoding="utf-8")
    with pytest.raises(ValueError, match="assumed"):
        run.load_cases(path)
