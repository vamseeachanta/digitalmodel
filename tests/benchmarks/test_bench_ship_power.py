"""Ship power and fuel benchmark: every case in benchmarks/ship_power/cases.yaml.

Each case runs through the public API (benchmarks/ship_power/run.py) and is
compared with a published, standard or hand-checked value. A case that
disagrees is a finding with an open benchmark-gap issue; it is marked xfail
(strict) here until the module is fixed, so a fix shows up as XPASS. A case
marked ``assumed`` (value confirmed by one source only) is run but not scored.
"""

from __future__ import annotations

import importlib.util
import io
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "ship_power" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_ship_power_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()
SCORED = [c for c in CASES if not c.get("assumed")]

# Case id -> issue for a known discrepancy (do not change the module here).
# Empty: the six NaN refusals were fixed on main (#6062 by #6110, #6063 by
# #6123, #6064 by #6108) and now pass; a new gap goes here as a strict xfail.
KNOWN_GAPS: dict[str, str] = {}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"ittc57-": 8, "reynolds-": 2, "froude-": 4, "power-": 8, "holtrop-": 20,
          "transfer-": 3, "fuel-": 15, "tonnage-": 6, "trade-": 2, "wind-assist-": 2,
          "circ896-": 3, "relay-": 6, "droop-": 4, "loadflow-": 1}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", [_param(c) for c in SCORED])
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


@pytest.mark.parametrize("case", [c for c in CASES if c.get("assumed")],
                         ids=lambda c: c["id"])
def test_assumed_case_runs(case):
    """An assumed case is out of the score but must still run."""
    assert run.run(([case]))[0].get("error") is None


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_case_count_in_range():
    assert 40 <= len(SCORED) <= 100


def test_known_gaps_name_existing_scored_cases():
    assert set(KNOWN_GAPS) <= {c["id"] for c in SCORED}


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out, cases=CASES)
    assert f"{passed}/{len(SCORED)} cases pass" in out.getvalue()
    assert passed == len(SCORED) - len(KNOWN_GAPS)


def test_refusal_case_fails_when_the_call_returns():
    """A refusal case that gets a value back is a failure, not a pass."""
    case = {"id": "probe", "function": "math:sqrt", "call": "math:sqrt",
            "args": [4.0], "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"] == "returned 2"


def test_refusal_case_fails_on_another_exception():
    case = {"id": "probe", "function": "operator:truediv", "call": "operator:truediv",
            "args": [1.0, 0.0], "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"].startswith("ZeroDivisionError")


def test_numpy_scalar_builders():
    import numpy as np

    assert isinstance(run._build({"int64": 7}), np.int64)
    assert isinstance(run._build({"float64": 0.5}), np.float64)


def _case(case_id):
    import copy

    return copy.deepcopy(next(c for c in CASES if c["id"] == case_id))


def test_refusal_case_with_a_setup_error_is_not_a_pass():
    """A typo in an input (here the curve enum) must not count as the refusal.

    Review repro: relay-refuses-at-pickup with 500 A fault current fails (the
    relay returns 1.30808 s); the same case with ``curve_type: [typo]`` used to
    pass because CurveType('typo') raised ValueError before the relay ran.
    """
    returns = _case("relay-refuses-at-pickup")
    returns["kwargs"]["fault_current_A"] = 500.0
    result = run.run_case(returns)
    assert not result["passes"]
    assert result["rows"][0]["actual"].startswith("returned 1.30808")

    typo = _case("relay-refuses-at-pickup")
    typo["kwargs"]["fault_current_A"] = 500.0
    typo["kwargs"]["curve_type"]["args"] = ["typo"]
    with pytest.raises(ValueError, match="typo"):
        run.run_case(typo)  # a setup error propagates, it is not a refusal
    reported = run.run([typo])[0]
    assert not reported["passes"]
    assert "error" in reported


def test_refusal_case_with_an_unknown_target_is_not_a_pass():
    case = {"id": "probe", "function": "math:no_such", "call": "math:no_such",
            "args": [4.0], "expected": {"raises": "AttributeError"}, "units": {"raises": "-"}}
    assert not run.run([case])[0]["passes"]


def _instance_probe(target, error, new="builtins:list", args=(3,)):
    return {"id": "probe", "function": target, "call": target, "instance": {"new": new},
            "args": list(args), "expected": {"raises": error}, "units": {"raises": "-"}}


@pytest.mark.parametrize("target, error", [
    ("builtins:list.no_such", "AttributeError"),  # member does not exist
    ("builtins:typo.index", "ValueError"),        # declared class does not exist
    ("builtins:dict.index", "AttributeError"),    # instance is not of the declared class
])
def test_instance_refusal_with_a_bad_owner_or_member_is_not_a_pass(target, error):
    """Review round 3 repro: a setup fault must crash the case, not be scored.

    The missing member and the nonexistent class passed in round 2 without
    running any operation under test. The wrong owner (dict.index on a list)
    already failed in round 2, but as a failed refusal row from AttributeError
    inside the handler; it is here for the setup-crash assertion below.
    """
    result = run.run([_instance_probe(target, error)])[0]
    assert not result["passes"]
    assert "error" in result  # a setup crash, not a failed refusal row


def test_instance_refusal_of_a_real_method_passes():
    assert run.run([_instance_probe("builtins:list.index", "ValueError")])[0]["passes"]


def test_instance_refusing_property_getter_passes(tmp_path, monkeypatch):
    """A real refusing getter: the property is evaluated inside the handler."""
    (tmp_path / "bench_probe_mod.py").write_text(
        "import functools\n"
        "class Gauge:\n"
        "    @property\n"
        "    def reading(self):\n"
        "        raise ValueError('no reading')\n"
        "    @property\n"
        "    def zero(self):\n"
        "        return 0.0\n"
        "    @property\n"
        "    def popper(self):\n"
        "        return [].pop\n"
        "    @functools.cached_property\n"
        "    def cached(self):\n"
        "        return [].pop\n", encoding="utf-8")
    monkeypatch.syspath_prepend(str(tmp_path))
    refusing = _instance_probe("bench_probe_mod:Gauge.reading", "ValueError",
                               new="bench_probe_mod:Gauge", args=())
    assert run.run_case(refusing)["passes"]
    returning = _instance_probe("bench_probe_mod:Gauge.zero", "ValueError",
                                new="bench_probe_mod:Gauge", args=())
    result = run.run_case(returning)
    assert not result["passes"]
    assert result["rows"][0]["actual"] == "returned 0"
    # Review round 4 repro: a getter that returns a callable returned normally;
    # the runner must not call the value and credit its IndexError to the getter.
    callable_value = _instance_probe("bench_probe_mod:Gauge.popper", "IndexError",
                                     new="bench_probe_mod:Gauge", args=())
    cached_value = _instance_probe("bench_probe_mod:Gauge.cached", "IndexError",
                                   new="bench_probe_mod:Gauge", args=())
    for case in (callable_value, cached_value):
        result = run.run_case(case)
        assert not result["passes"]
        assert result["rows"][0]["actual"].startswith("returned <built-in method pop")
    missing = _instance_probe("bench_probe_mod:Gauge.readin", "AttributeError",
                              new="bench_probe_mod:Gauge", args=())
    with pytest.raises(AttributeError, match="readin"):
        run.run_case(missing)


def test_refusal_still_passes_when_the_operation_refuses():
    case = {"id": "probe", "function": "math:sqrt", "call": "math:sqrt",
            "args": [-1.0], "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    assert run.run_case(case)["passes"]


@pytest.mark.parametrize("case_id", ["holtrop-total-h82", "holtrop-total-numpy-int-dimensions",
                                     "holtrop-workflow-hull-resistance"])
def test_total_without_the_bulb_term_fails(case_id):
    """The paper comparison (rel 1e-3) alone would accept a total that dropped RB.

    RB = 49.188 N; a total without it, 1792141.364 N, is 0.062 % below the
    paper's 1793260 N. The full-precision sum check (abs 1 N) must reject it.
    """
    case = _case(case_id)
    rb = 49.187715769920764
    v = 12.86111111111111
    rt_without_rb = 1792190.551666 - rb
    assert run._within(rt_without_rb, 1793260.0, {"rel": 1.0e-3})[0]  # the gap
    assert not run._within(rt_without_rb, case["expected"]["rt_sum"],
                           run._tolerance_for(case, "rt_sum"))[0]
    if "pe_sum" in case["expected"]:
        assert not run._within(rt_without_rb * v, case["expected"]["pe_sum"],
                               run._tolerance_for(case, "pe_sum"))[0]


@pytest.mark.parametrize("bad", [float("nan"), None])
def test_sum_check_rejects_nan_and_missing(bad):
    case = _case("holtrop-total-h82")
    assert not run._within(bad, case["expected"]["rt_sum"], run._tolerance_for(case, "rt_sum"))[0]


def test_sum_check_accepts_numpy_int32():
    import numpy as np

    assert run._within(np.int32(1792191), 1792190.551666, {"abs": 1.0})[0]


@pytest.mark.parametrize("case_id", ["holtrop-total-h82", "holtrop-total-numpy-int-dimensions",
                                     "holtrop-workflow-hull-resistance"])
def test_total_case_fails_when_the_module_drops_the_bulb(case_id, monkeypatch):
    """Mutation check: a total_resistance that omits RB must fail the case."""
    from digitalmodel.naval_architecture import holtrop_mennen

    monkeypatch.setattr(holtrop_mennen, "bulbous_bow_resistance", lambda *a, **k: 0.0)
    result = run.run_case(_case(case_id))
    assert not result["passes"]
    failed = {row["output"] for row in result["rows"] if not row["passes"]}
    assert "rt_sum" in failed
    assert "rt" not in failed  # the paper comparison alone does not see it


@pytest.mark.parametrize("actual, expected, tol", [
    (1, True, {}), (0.0, False, {}),
    (2**53 + 1, 2**53, {"abs": 0}),
    (10**100 + 1, 0, {"abs": 10**100}),
    (1, 1, {"typo": 1}),
    (2, 1, {"rel": True}), (1, 0, {"abs": float("inf")}),
    (1, 1, {"abs": float("nan"), "rel": 0}),
    (1, 1, {"rel": -1, "abs": 0}),
])
def test_invalid_comparison_cannot_pass(actual, expected, tol):
    assert not run._within(actual, expected, tol)[0]


def test_numeric_limits_are_inclusive():
    import numpy as np

    assert not run._within(np.bool_(True), 1, {"abs": 0})[0]
    assert run._within(2**53 + 1, 2**53, {"abs": 1})[0]
    assert run._within(1e308, -1e308, {"rel": 2})[0]
    assert run._within(1.01, 1.0, {"rel": 0.01})[0]
    assert not run._within(np.nextafter(1.01, 2), 1.0, {"rel": 0.01})[0]


@pytest.mark.parametrize("expected", [{}, {"raises": "ValueError", "cf": 0.0}])
def test_missing_or_contradictory_expectation_fails(expected):
    case = _case("ittc57-refuses-re100")
    case["expected"] = expected
    case["units"]["cf"] = "-"
    # A successful call with no comparison also used to earn a pass.
    if not expected:
        case["kwargs"]["rn"] = 1e7
    assert not run.run([case])[0]["passes"]


@pytest.mark.parametrize("data", ["cases: []", "cases: [{id: x, assumed: 'false'}]"])
def test_empty_or_ambiguous_score_is_rejected(tmp_path, data):
    path = tmp_path / "cases.yaml"
    path.write_text(data, encoding="utf-8")
    with pytest.raises(ValueError):
        run.load_cases(path)


@pytest.mark.parametrize("ids", [["typo"], ["ittc57-re1e7", "typo"]])
def test_strict_selection_requires_every_requested_id(ids):
    with pytest.raises(SystemExit) as exc:
        run.main(["--strict", *[arg for name in ids for arg in ("--id", name)]])
    assert exc.value.code == 2


@pytest.mark.parametrize("spec", [
    {"float64": None}, {"int64": True}, {"int64": 3.9},
    {"array": [None]}, {"linspace": [0, 1, 2.5]},
])
def test_numeric_builders_do_not_silently_change_input(spec):
    with pytest.raises(ValueError):
        run._build(spec)


@pytest.mark.parametrize("key, value", [
    ("speed_kn", True), ("ullage_fraction", False),
    ("length_to_diameter", 1e308), ("speed_kn", 1e308),
])
def test_lost_bog_rejects_boolean_inputs_and_zero_loss_from_underflow(key, value):
    inputs = _case("fuel-lost-bog-fixed-point")["inputs"]
    inputs[key] = value
    with pytest.raises(ValueError):
        run._lost_bog_balance(inputs)


@pytest.mark.parametrize("case", [
    {"call": "math:sqrt"},
    _instance_probe("builtins:list.index", "TypeError", args=()),
    _instance_probe("builtins:complex.real", "ValueError", new="builtins:complex"),
    {"call": "math:pi", "args": [1]},
])
def test_bad_arguments_are_setup_errors(case):
    probe = {"id": "probe", "units": {"raises": "-"},
             "expected": {"raises": "TypeError"}, **case}
    result = run.run([probe])[0]
    assert not result["passes"] and "error" in result


def test_builtin_without_signature_can_refuse_a_value():
    case = {"id": "probe", "call": "math:log", "args": [-1],
            "units": {"raises": "-"}, "expected": {"raises": "ValueError"}}
    assert run.run_case(case)["passes"]


def test_non_data_descriptor_returning_a_callable_is_not_a_refusal(monkeypatch):
    class Reading:
        def __get__(self, obj, owner):
            return [].pop

    class Gauge:
        reading = Reading()

    monkeypatch.setattr(run, "Gauge", Gauge, raising=False)
    owner = f"{run.__name__}:Gauge"
    case = _instance_probe(owner + ".reading", "IndexError", new=owner, args=())
    result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"].startswith("returned ")

@pytest.mark.parametrize("value", [float("nan"), 2, -1, 1e308])
def test_report_requires_boolean_verdicts(value):
    result = {"id": "probe", "passes": value, "rows": []}
    with pytest.raises(ValueError):
        run.report([result], out=io.StringIO())


@pytest.mark.parametrize("unit", ["", None, False])
def test_units_require_a_nonempty_label(unit):
    case = _case("ittc57-re1e7")
    case["units"]["rn"] = unit
    assert not run.run([case])[0]["passes"]


def test_malformed_override_cannot_fall_back_to_looser_tolerance():
    case = _case("ittc57-re1e7")
    case["expected"]["cf"] = 0.00301
    case["tolerance"] = {"rel": 0.01, "cf": 0}
    assert not run.run([case])[0]["passes"]
