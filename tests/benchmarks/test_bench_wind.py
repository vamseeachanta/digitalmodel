"""Wind benchmark: every case in benchmarks/wind/cases.yaml.

Each case runs through the public API (benchmarks/wind/run.py) and is compared
with a published value or an independent closed-form calculation. A case that
disagrees is a finding with an open benchmark-gap issue; it is marked xfail
(strict) here until the module is fixed, so a fix shows up as XPASS. A case
marked ``assumed`` (value not confirmed from two sources) is run but kept out
of the score; it is a non-strict xfail if it disagrees. A harness error
(run.HarnessError) is never absorbed by either xfail.
"""

from __future__ import annotations

import importlib.util
import io
import math
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "wind" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_wind_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
KNOWN_GAPS: dict[str, str] = {
}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"atmos-": 8, "profile-": 8, "averaging-": 8, "loads-": 5, "vortex-": 7,
          "turbine-": 10, "resource-": 3, "cost-": 6, "wake-": 4, "propulsion-": 7,
          "tube-": 2, "cable-": 1}

# Unusual inputs the benchmark must keep exercising.
UNUSUAL = {"nan": 8, "numpy-int": 6, "numpy-int32": 2, "zero": 4}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        # raises=AssertionError: only a case failure counts as the known gap;
        # a harness error (run.HarnessError) is reported as a plain failure.
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True,
                                       raises=AssertionError))
    elif case.get("assumed"):
        # raises=AssertionError (review round 4): an assumed value may disagree,
        # but a harness error in an assumed case is still a plain failure.
        marks.append(pytest.mark.xfail(reason="assumed value, not scored", strict=False,
                                       raises=AssertionError))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", [_param(c) for c in CASES])
def test_case_matches_reference(case):
    _check_result(run.run_case(case))


def _check_result(result):
    """Raise AssertionError for a case failure and run.HarnessError for a harness error."""
    if result.get("harness_error"):
        raise run.HarnessError(result["error"])
    if "error" in result:
        raise AssertionError(result["error"])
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
    assert bool(case.get("expected")) != ("raises" in case), "give expected or raises"
    if source["type"] in ("standard", "published_table") and not case.get("assumed"):
        assert source.get("checked", "").strip() or "hand_calculation" in case
    if case.get("assumed"):
        assert source.get("checked", "").strip(), "say what could not be confirmed"
    run._check_units(case)  # every input and output carries a unit


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_unusual_inputs_are_covered():
    for word, minimum in UNUSUAL.items():
        count = sum(word in c["id"] for c in CASES)
        assert count >= minimum, f"{word}: {count} cases, want {minimum}"


def test_mcp_wind_lcoe_is_covered():
    """The Deckhand MCP tool wind_lcoe ports lcoe_fcr (docs/domains/sensitivity-map.yaml)."""
    assert any(c["function"] == "digitalmodel.wind_energy.costing:lcoe_fcr"
               and "mcp" in c["id"] for c in CASES)


def test_known_gaps_name_existing_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids
    assert not any(CASES[i].get("assumed") for i, c in enumerate(CASES) if c["id"] in KNOWN_GAPS)


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) - len(KNOWN_GAPS)


def test_raises_case_fails_when_the_call_returns():
    case = {"id": "probe", "function": "math:sqrt", "call": "math:sqrt",
            "kwargs": {}, "args": [4.0], "raises": "ValueError", "units": {}}
    assert not run.run_case(case)["passes"]
    case["args"] = [-1.0]
    assert run.run_case(case)["passes"]


def test_timeout_case_reports_a_call_that_does_not_return():
    case = {"id": "probe", "function": "time:sleep", "call": "time:sleep",
            "args": [30.0], "kwargs": {}, "expected": {"x": 0.0}, "units": {"x": "-"},
            "timeout_s": 1}
    result = run.run_case(case)
    assert not result["passes"] and result["error"].startswith("TimeoutError")


def test_numpy_scalar_builder():
    import numpy as np

    value = run._build({"np": "int64", "value": 8})
    assert isinstance(value, np.int64) and value == 8


def test_timeout_case_runs_without_fork(monkeypatch):
    """The timeout child shall not need the POSIX-only "fork" start method (#6017 review)."""
    import multiprocessing

    real = multiprocessing.get_context

    def no_fork(method=None):
        if method == "fork":
            raise ValueError("cannot find context for 'fork'")  # as on Windows
        return real(method)

    monkeypatch.setattr(multiprocessing, "get_context", no_fork)
    case = {"id": "probe", "function": "math:sqrt", "call": "math:sqrt",
            "args": [16.0], "kwargs": {}, "expected": {"x": 4.0}, "units": {"x": "-"},
            "timeout_s": 60}
    result = run.run_case(case)
    assert result["passes"], result
    assert not result.get("harness_error")


def test_timeout_case_keeps_numpy_and_nan_results():
    case = {"id": "probe", "function": "numpy:float64", "call": "numpy:float64",
            "args": [float("nan")], "kwargs": {}, "expected": {"x": 0.0}, "units": {"x": "-"},
            "timeout_s": 60}
    result = run.run_case(case)
    assert not result["passes"] and not result.get("harness_error")
    assert math.isnan(result["rows"][0]["actual"])


def test_harness_error_is_not_a_case_failure():
    """A child that dies without a result is a harness error, not a timeout or a known gap."""
    case = {"id": "probe", "function": "os:_exit", "call": "os:_exit",
            "args": [3], "kwargs": {}, "expected": {"x": 0.0}, "units": {"x": "-"},
            "timeout_s": 60}
    result = run.run_case(case)
    assert not result["passes"]
    assert result.get("harness_error") is True
    assert not result["error"].startswith("TimeoutError")
    with pytest.raises(run.HarnessError):
        _check_result(result)


def test_known_gaps_expect_only_case_failures():
    """A strict xfail for a known gap shall not swallow a harness error."""
    for case in CASES:
        if case["id"] in KNOWN_GAPS:
            (mark,) = _param(case).marks
            assert mark.kwargs.get("raises") is AssertionError


# Worked intermediates corrected in review round 2: each printed value shall
# appear in its case and reproduce from the formula to the printed precision.
_F = 0.41 * 0.06
_B60 = _F * math.log(60.0)
WORKED = [
    ("atmos-density-height-1000m", "4.2558798", 9.80665 / (287.05287 * 0.0065) - 1.0),
    ("atmos-density-height-tropopause", "0.3639176",
     1.225 * (1 - 0.0065 * 11000 / 288.15) ** (9.80665 / (287.05287 * 0.0065) - 1.0)),
    ("averaging-froya-dnv-10min-at-10m", "1.10093698", 1 + _F * (1 + 0.043 * 30) * math.log(6.0)),
    ("averaging-froya-iso-c-10min-at-50m", "0.70182139", 5.0 ** -0.22),
    ("averaging-froya-iso-c-10min-at-50m", "0.11453725", 0.06 * 2.72 * 5.0 ** -0.22),
    ("averaging-froya-iso-c-10min-at-50m", "1.0841415",
     1 + 0.41 * 0.06 * 2.72 * 5.0 ** -0.22 * math.log(6.0)),
    ("averaging-froya-dnv-1min-at-50m", "1.1922715",
     1 + 0.41 * 0.06 * 2.72 * 5.0 ** -0.22 * math.log(60.0)),
    ("averaging-froya-convert-1min-to-10min", "39.336417",
     (-(1 + _B60) + math.sqrt((1 + _B60) ** 2 + 4 * 0.043 * _B60 * 50.0)) / (2 * 0.043 * _B60)),
    ("averaging-froya-iso-c-10min-at-50m", "1.2439933", 1 + 0.0573 * math.sqrt(7.0) * math.log(5.0)),
    # Review 3: the printed C is carried into the next step, so it must hold
    # enough digits; 0.1516015 x ln 5 + 1 = 1.24399320 would round to 1.2439932.
    ("averaging-froya-iso-c-10min-at-50m", "0.1516015501", 0.0573 * math.sqrt(7.0)),
    ("averaging-froya-iso-c-10min-at-50m", "1.2439933", 1 + 0.1516015501 * math.log(5.0)),
    ("wake-gaussian-10d-rotor-average", "0.42824450", 0.6544039299 ** 2),
    ("profile-en1991-cat4-terrain-factor", "1.23330956", 20.0 ** 0.07),
    ("turbine-density-correction-cut-in", "3.10958469", 3.0 * (1.225 / 1.1) ** (1 / 3)),
    ("wake-gaussian-10d-rotor-average", "0.86727670",
     8 * 0.65440393 ** 2 * (1 - math.exp(-1 / (8 * 0.65440393 ** 2)))),
]


@pytest.mark.parametrize("case_id, printed, value", WORKED, ids=[f"{w[0]}={w[1]}" for w in WORKED])
def test_worked_intermediates_reproduce(case_id, printed, value):
    case = next(c for c in CASES if c["id"] == case_id)
    assert printed in case["hand_calculation"]
    decimals = len(printed.split(".")[1])
    assert abs(value - float(printed)) <= 0.5 * 10.0 ** -decimals


def test_froya_convert_root_reproduces_the_input_speed():
    u0 = 39.33641653
    assert u0 * (1 + _B60 * (1 + 0.043 * u0)) == pytest.approx(50.0, rel=1e-9)
    assert u0 * (1 + _F * (1 + 0.043 * u0) * math.log(6.0)) == pytest.approx(44.002994, rel=1e-7)


def test_sail_force_rotation_is_not_credited_to_circ896():
    case = next(c for c in CASES if c["id"] == "propulsion-sail-forces-60deg")
    assert case["source"]["type"] == "hand_calculation"
    assert "not an MEPC.1/Circ.896 result" in case["source"]["ref"]


# Review round 3, point 1: a setup error (constructor or input) shall never be
# credited as the refusal a ``raises`` case expects, nor reach a known-gap xfail
# as an AssertionError. Both the in-process path and the child path are checked.
_SETUP_PROBES = [
    # FroyaTypeModel.from_mapping raises for missing coefficients: no instance exists.
    ("empty-coefficients", lambda c: c["instance"]["args"].__setitem__(1, {})),
    # A register entry that does not exist: KeyError while building the inputs.
    ("absent-register-item",
     lambda c: c["instance"]["args"].__setitem__(1, {"item": "absent", "of": {}})),
]


def _froya_nan_case(edit, timeout):
    import copy

    case = copy.deepcopy(next(c for c in CASES if c["id"] == "averaging-froya-convert-nan-refused"))
    edit(case)
    if timeout:
        case["timeout_s"] = 60
    else:
        case.pop("timeout_s", None)
    return case


@pytest.mark.parametrize("timeout", [False, True], ids=["in-process", "child"])
@pytest.mark.parametrize("name, edit", _SETUP_PROBES, ids=[p[0] for p in _SETUP_PROBES])
def test_setup_error_is_a_harness_error_not_a_refusal(name, edit, timeout):
    case = _froya_nan_case(edit, timeout)
    if timeout:
        result = run.run_case(case)
    else:
        with pytest.raises(run.HarnessError):
            run.run_case(case)
        (result,) = run.run([case])
    assert not result["passes"], result
    assert result.get("harness_error") is True, result
    assert "before the call" in result["error"]
    with pytest.raises(run.HarnessError):
        _check_result(result)


def test_setup_error_in_a_value_case_is_a_harness_error():
    case = {"id": "probe", "function": "math:sqrt", "call": "math:sqrt",
            "args": [{"item": "absent", "of": {}}], "kwargs": {},
            "expected": {"x": 2.0}, "units": {"x": "-"}}
    with pytest.raises(run.HarnessError):
        run.run_case(case)
    case["timeout_s"] = 60
    assert run.run_case(case).get("harness_error") is True


@pytest.mark.parametrize("value", [float("nan"), "int32"], ids=["nan", "numpy-int32"])
def test_call_errors_stay_case_results(value):
    """The call's own exception is still a case result, not a harness error."""
    arg = {"np": "int32", "value": -4} if value == "int32" else value
    case = {"id": "probe", "function": "math:sqrt", "call": "math:sqrt",
            "args": [arg], "kwargs": {}, "raises": "ValueError", "units": {}}
    result = run.run_case(case)
    if value == "int32":  # sqrt(-4) raises ValueError from the call itself
        assert result["passes"] and not result.get("harness_error")
    else:  # sqrt(nan) returns nan: the refusal is missing, a case failure
        assert not result["passes"] and not result.get("harness_error")


# Review round 3, points 2 and 3: citations that do not hold the cited value.
_WRONG_CITATIONS = {
    # 0.41 in this preprint is the von Karman constant, not the gust coefficient.
    "wes-2025-245": "averaging-froya",
    # Describes Jensen only qualitatively (decay 0.05); gives no deficit equation.
    "wes-2023-98": "wake-jensen",
}


@pytest.mark.parametrize("ref", sorted(_WRONG_CITATIONS))
def test_withdrawn_citations_are_gone(ref):
    for case in CASES:
        text = " ".join(str(v) for v in case["source"].values())
        assert ref not in text, case["id"]


def test_froya_gust_and_intensity_have_two_independent_checks():
    checked = next(c for c in CASES if c["id"] == "averaging-froya-dnv-10min-at-10m")["source"]["checked"]
    assert "Jeans" in checked and "Eqs. 3 and 6" in checked
    assert "BOEM 2018-057" in checked and "Eq. 5-3" in checked and "Eq. 5-6" in checked


def test_froya_profile_does_not_count_one_study_twice():
    checked = next(c for c in CASES if c["id"] == "averaging-froya-iso-c-10min-at-50m")["source"]["checked"]
    assert "same study" in checked


def test_jensen_cites_the_deficit_equation():
    for case_id, (ct, k, x, d) in {"wake-jensen-5d": (0.8, 0.04, 500.0, 100.0),
                                   "wake-jensen-onshore-k": (0.6, 0.075, 700.0, 126.0)}.items():
        case = next(c for c in CASES if c["id"] == case_id)
        value = (1 - math.sqrt(1 - ct)) / (1 + 2 * k * x / d) ** 2
        assert value == pytest.approx(case["expected"]["deficit"], rel=1e-7)
    checked = next(c for c in CASES if c["id"] == "wake-jensen-5d")["source"]["checked"]
    assert "Ma, Archer and Vasel-Be-Hagh" in checked and "Eqs. 6-7" in checked


@pytest.mark.parametrize("strict", [True, False], ids=["strict", "lenient"])
@pytest.mark.parametrize("ids, missing", [
    (["turbine-density-correction-cut-in-typo"], ["turbine-density-correction-cut-in-typo"]),
    (["turbine-density-correction-cut-in", "turbine-density-correction-near-rated-typo"],
     ["turbine-density-correction-near-rated-typo"]),
    (["no-such-a", "no-such-b", "no-such-a"], ["no-such-a", "no-such-b"]),
], ids=["only-unknown", "known-plus-unknown", "two-unknown-repeated"])
def test_unknown_case_id_exits_nonzero_and_names_it(ids, missing, strict, capsys):
    argv = [a for i in ids for a in ("--id", i)] + (["--strict"] if strict else [])
    assert run.main(argv) == 2
    captured = capsys.readouterr()
    for case_id in missing:
        assert case_id in captured.err
    assert "cases pass" not in captured.out  # nothing ran, so no score is printed
    assert "turbine-density-correction-cut-in:" not in captured.err.replace(
        "turbine-density-correction-cut-in-typo", "")


def test_known_case_ids_still_run_strict(capsys):
    argv = ["--strict", "--id", "turbine-density-correction-cut-in",
            "--id", "turbine-density-correction-near-rated"]
    assert run.main(argv) == 0
    assert "2/2 cases pass" in capsys.readouterr().out


# Review round 4, point 1: a harness error in an assumed case shall fail both
# gates. The assumed xfail takes only AssertionError, and --strict counts a
# harness error whether or not the case is scored.
_ASSUMED_PROBE = {"id": "probe-assumed-absent-register-item", "assumed": True,
                  "function": "math:sqrt", "call": "math:sqrt",
                  "args": [{"item": "absent", "of": {}}], "kwargs": {},
                  "expected": {"x": 2.0}, "units": {"x": "-"}}


def _write_cases(tmp_path, cases):
    import yaml

    path = tmp_path / "cases.yaml"
    path.write_text(yaml.safe_dump({"cases": cases}), encoding="utf-8")
    return path


def test_assumed_xfail_expects_only_case_failures():
    assumed = [c for c in CASES if c.get("assumed")]
    assert assumed
    for case in assumed + [_ASSUMED_PROBE]:
        (mark,) = _param(case).marks
        assert mark.kwargs.get("raises") is AssertionError, case["id"]


def test_assumed_harness_error_is_raised_not_absorbed():
    with pytest.raises(run.HarnessError):
        run.run_case(dict(_ASSUMED_PROBE))
    (result,) = run.run([dict(_ASSUMED_PROBE)])
    assert result["assumed"] and result["harness_error"]
    with pytest.raises(run.HarnessError):
        _check_result(result)


def test_strict_fails_on_an_assumed_harness_error(tmp_path, capsys):
    passing = {"id": "probe-sqrt", "function": "math:sqrt", "call": "math:sqrt",
               "args": [4.0], "kwargs": {}, "expected": {"x": 2.0}, "units": {"x": "-"}}
    path = _write_cases(tmp_path, [passing, _ASSUMED_PROBE])
    assert run.main(["--strict", "--cases", str(path)]) == 1
    assert "1/1 cases pass" in capsys.readouterr().out
    assert run.main(["--cases", str(path)]) == 0  # lenient: a finding, not a broken run


# Review round 4, point 2: --strict shall not pass a run that scored nothing.
def test_strict_fails_when_nothing_is_scored(tmp_path, capsys):
    empty = _write_cases(tmp_path, [])
    assert run.main(["--strict", "--cases", str(empty)]) == 2
    assert "nothing scored" in capsys.readouterr().err
    assert run.main(["--cases", str(empty)]) == 0
    failing_assumed = {"id": "probe-assumed-fails", "assumed": True,
                       "function": "math:sqrt", "call": "math:sqrt", "args": [4.0],
                       "kwargs": {}, "expected": {"x": 3.0}, "units": {"x": "-"}}
    only_assumed = _write_cases(tmp_path, [failing_assumed])
    assert run.main(["--strict", "--cases", str(only_assumed)]) == 2


@pytest.mark.parametrize("actual, expected", [(2**53 + 1, 2**53), (2.0**53, 2**53 + 1)])
def test_zero_tolerance_preserves_large_integer_differences(actual, expected):
    assert not run._within(actual, expected, {"abs": 0, "rel": 0})[0]


@pytest.mark.parametrize("value, flag", [(0, False), (1, True)])
def test_numeric_output_cannot_pass_a_boolean_check(value, flag):
    assert not run._within(value, flag, {})[0]
    assert run._within(flag, flag, {})[0]


@pytest.mark.parametrize("change", [
    {"units": "x"}, {"units": {"x": None}}, {"outputs": {"x": "."}},
    {"tolerance": {"x": {"other": 1}}}, {"timeout_s": 10**500},
    {"expected": {}}, {"expected": {"x": math.nan}}, {"expected": {"x": math.inf}},
    {"raises": "ValueError", "args": [-1]},
    {"assumed": "false", "args": [9]}, {"units": {}}, {"outputs": {"x": "missing"}},
    {"args": ["4"]}, {"id": ""}, {"id": True},
    {"call": "builtins:list.count", "instance": "aaa", "args": ["a"]},
    {"call": "unknown:Class.upper", "instance": "abc", "args": [], "expected": {"x": "ABC"}},
    *[{"tolerance": {"rel": v}} for v in (True, None, "bad", -1, math.inf, math.nan)],
    *[{"timeout_s": v} for v in (True, None, "", 0, -1, math.inf, math.nan)],
])
def test_invalid_case_cannot_hide_in_assumed_results(change, tmp_path):
    good = {"id": "good", "call": "math:sqrt", "args": [4], "expected": {"x": 2}, "units": {"x": "-"}}
    bad = {**good, "id": "bad", "assumed": True, **change}
    path = _write_cases(tmp_path, [good, bad])
    assert run.main(["--strict", "--cases", str(path)]) == 1
    result, = run.run([bad])
    assert result.get("harness_error") and not result["passes"]


@pytest.mark.parametrize("timeout", [False, True])
def test_bad_signature_cannot_earn_an_expected_type_error(timeout):
    case = {"id": "missing-argument", "call": "math:sqrt", "args": [], "raises": "TypeError"}
    if timeout:
        case["timeout_s"] = 60
    result, = run.run([case])
    assert result.get("harness_error") and not result["passes"]


def test_tube_second_moment_shows_the_fourth_power_difference():
    case = next(c for c in CASES if c["id"] == "tube-second-moment")
    difference = 0.5**4 - 0.48**4
    assert f"{difference:.8f}" in case["hand_calculation"]
    assert math.pi * difference / 64 == pytest.approx(case["expected"]["I"], rel=1e-7)
