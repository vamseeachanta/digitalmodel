"""Technical safety and seismic benchmark: every case in benchmarks/safety_seismic/cases.yaml.

Each case runs through the public API (benchmarks/safety_seismic/run.py) and is
compared with a standard, textbook or hand-checked value. A case that disagrees
is a finding with an open benchmark-gap issue; it is marked xfail (strict) here
until the module is fixed, so a fix shows up as XPASS. Cases marked ``assumed``
(value not confirmable from two sources) run but are kept out of the score.
"""

from __future__ import annotations

import importlib.util
import io
import math
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "safety_seismic" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_safety_seismic_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
# kinematics-nan-record-refused passes since KinematicResult refuses NaN (#2313).
KNOWN_GAPS: dict[str, str] = {}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"impact-": 15, "moveoff-": 8, "fire-": 10, "sdof-": 8, "spectrum-": 8,
          "im-": 5, "layer-": 10, "record-": 3, "baseline-": 8, "kinematics-": 2}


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
    if case.get("assumed"):
        assert "assumed" in source["ref"].lower(), "say why the value is assumed"
    run._check_units(case)  # every input and output carries a unit


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_known_gaps_name_existing_scored_cases():
    by_id = {c["id"]: c for c in CASES}
    assert set(KNOWN_GAPS) <= set(by_id)
    assert not any(by_id[i].get("assumed") for i in KNOWN_GAPS)


def test_runner_prints_score_without_assumed_cases():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assumed = sum(bool(c.get("assumed")) for c in CASES)
    scored = len(CASES) - assumed
    assert f"{passed}/{scored} cases pass" in out.getvalue()
    assert f"{assumed} assumed cases" in out.getvalue()
    assert passed == scored - len(KNOWN_GAPS)


# Runner behaviour the case format relies on.
def test_raises_output_fails_when_the_call_returns():
    case = {"id": "x", "function": "m:f", "call": "math:sqrt", "args": [4.0],
            "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    assert not run.run_case(case)["passes"]


def test_raises_output_rejects_another_exception_class():
    case = {"id": "x", "function": "m:f", "call": "math:sqrt", "args": ["a"],
            "expected": {"raises": "ValueError"}, "units": {"raises": "-"}}
    result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"] == "TypeError"


def test_infinite_expected_matches_only_the_same_infinity():
    assert run._within(math.inf, math.inf, {"rel": 1e-9})[0]
    assert not run._within(-math.inf, math.inf, {"rel": 1e-9})[0]
    assert not run._within(1e308, math.inf, {"rel": 1e-9})[0]
    assert not run._within(math.nan, math.inf, {"rel": 1e-9})[0]


def test_adapter_inputs_are_built():
    """{new: numpy:int64} reaches the module as a NumPy integer, not a dict."""
    import numpy as np

    built = run._build({"new": "numpy:int64", "args": [5]})
    assert isinstance(built, np.int64) and built == 5


# Review round 2: each refusal case must be refused by the API it names, and
# a shortcut must not pass a value case.
BY_ID = {c["id"]: c for c in CASES}


def _with_input(case, name, value):
    """Copy of a case with one call kwarg or adapter input replaced."""
    import copy

    changed = copy.deepcopy(case)
    for field in ("kwargs", "inputs"):
        if name in changed.get(field, {}):
            changed[field][name] = value
    return changed


def test_gas_pool_refusal_fails_for_a_valid_two_phase_scenario():
    """A valid scenario must not score as refused through a later missing-flux error."""
    valid = _with_input(BY_ID["fire-gas-pool-refused"], "phase", "two_phase")
    assert not run.run_case(valid)["passes"]


@pytest.mark.parametrize("case_id", [
    "fire-gas-pool-refused", "fire-open-ventilation-controlled-refused",
    "fire-zero-release-rate-refused"])
def test_scenario_refusals_call_the_constructor_alone(case_id):
    case = BY_ID[case_id]
    assert "adapter" not in case
    assert case["call"] == "digitalmodel.technical_safety:FireScenario"


def test_raises_match_rejects_a_different_reason():
    case = {"id": "x", "function": "m:f", "call": "math:sqrt", "args": [-1.0],
            "expected": {"raises": "ValueError"}, "raises_match": "no such reason",
            "units": {"raises": "-"}}
    result = run.run_case(case)
    assert not result["passes"]
    case["raises_match"] = "math domain"
    assert run.run_case(case)["passes"]


def test_kinematics_nan_case_reaches_compute_kinematics(monkeypatch):
    """Once the reader refuses NaN, the case must still exercise compute_kinematics."""
    import digitalmodel.seismic as seismic
    from digitalmodel.seismic.response_spectrum import calculations

    def reader_refuses(*args, **kwargs):
        raise ValueError("reader refuses non-finite samples")

    calls = []

    def spy(record, baseline=None):
        calls.append(record)
        raise ValueError("compute_kinematics reached")

    monkeypatch.setattr(seismic, "read_ascii_accelerogram", reader_refuses)
    monkeypatch.setattr(calculations, "compute_kinematics", spy)
    run.run_case(BY_ID["kinematics-nan-record-refused"])
    assert len(calls) == 1
    assert math.isnan(calls[0].acceleration_m_s2[1])


def test_rigid_limit_rejects_returning_pga():
    """SA = PGA (ratio 1) is the shortcut; rel error 5.1e-4 must fail."""
    case = BY_ID["spectrum-rigid-limit-sa-equals-pga"]
    expected = case["expected"]["SA_over_A"]
    tol = run._tolerance_for(case, "SA_over_A")
    assert not run._within(1.0, expected, tol)[0]
    # Exact ramp solution from rest, through the first crest. The transient
    # is still measurable even though the natural period is only 20 ms.
    w, z, h = 100 * math.pi, .05, .001
    d, wd = z*w, w*math.sqrt(1-z*z)
    u = v = 0.
    for i in range(253):
        g = math.sin(2*math.pi*i*h)
        m = (math.sin(2*math.pi*(i+1)*h) - g) / h
        dt = h if i < 252 else 11*h/32
        p, q = -g/w**2 + 2*z*m/w**3, -m/w**2
        a = u - p
        b = (v - q + d*a) / wd
        c, s = math.cos(wd*dt), math.sin(wd*dt)
        free = math.exp(-d*dt) * (a*c + b*s)
        u = p + dt*q + free
        v = q - d*free + wd*math.exp(-d*dt)*(b*c - a*s)
    assert run._within(abs(w*w*u + 2*d*v), expected, tol)[0]


def test_fire_water_flags_are_listed_independently_of_the_model():
    assert run.FIRE_WATER_FLAGS == (
        "spray_from_below", "spray_from_both_sides", "spray_from_above",
        "all_surfaces_covered", "supply_survives_accident",
        "immediate_detection_and_activation", "availability_assured",
        "scenario_effectiveness_demonstrated", "equipment_or_piping_target")
    assert len(run.FIRE_WATER_FLAGS) == 9


def test_worked_calculations_print_the_corrected_figures():
    text = {c["id"]: c["hand_calculation"] for c in CASES}
    assert "0.9518402717" in text["sdof-free-undamped-discrete-n20"]
    assert "6.275326" in text["sdof-free-damped-5pct"]
    assert "-0.99979556" in text["sdof-free-damped-5pct"]
    assert "1852/3600" in text["moveoff-units-minute-knot"]
    assert "0.514444 " not in text["moveoff-units-minute-knot"]


@pytest.mark.parametrize("case_id, field, name, value", [
    ("sdof-numpy-int64-period", "inputs", "T", 1),
    ("moveoff-numpy-int64-release", "inputs", "release_time", 60),
    ("baseline-pre-event-mean-numpy-int", "kwargs", "samples", 3),
])
def test_numpy_int32_inputs_give_the_same_result(case_id, field, name, value):
    import copy

    case = copy.deepcopy(BY_ID[case_id])
    case[field][name] = {"new": "numpy:int32", "args": [value]}
    assert run.run_case(case)["passes"]


def test_nan_result_never_matches_a_finite_expectation():
    assert not run._within(math.nan, 1.0004001584624307, {"rel": 2e-5})[0]
    assert not run._within(math.nan, 0.0, {"abs": 1e-6})[0]


@pytest.mark.parametrize("text", ["0.00\n0.02\n0.04\n", "0.00 1.0\n0.02\n0.04 2.0\n"])
def test_reader_refuses_a_missing_acceleration_column(tmp_path, text):
    from digitalmodel.seismic import read_ascii_accelerogram

    path = tmp_path / "record.txt"
    path.write_text(text, encoding="utf-8")
    with pytest.raises(ValueError):
        read_ascii_accelerogram(path, units="m_s2")


# Review round 3: a solver that reports pseudo-acceleration (PSA) as absolute
# acceleration (SA) must fail at least one scored case.
def _psa_reported_as_sa(monkeypatch):
    import dataclasses

    from digitalmodel.seismic import spectrum

    real = spectrum.elastic_response_spectrum

    def mutant(*args, **kwargs):
        s = real(*args, **kwargs)
        return dataclasses.replace(s, sa_m_s2=s.psa_m_s2.copy())

    monkeypatch.setattr(spectrum, "elastic_response_spectrum", mutant)


def test_damped_step_fails_when_psa_is_reported_as_sa(monkeypatch):
    """At zeta 0.2, PSA/A 1.5266218 is 2.87 percent below SA/A 1.5717400."""
    case = BY_ID["spectrum-step-20pct-overshoot"]
    assert "SA_over_A" in case["expected"]
    assert run.run_case(case)["passes"]
    _psa_reported_as_sa(monkeypatch)
    rows = {r["output"]: r for r in run.run_case(case)["rows"]}
    assert not rows["SA_over_A"]["passes"]
    assert rows["PSA_over_A"]["passes"]


def test_some_scored_sa_case_fails_when_psa_is_reported_as_sa(monkeypatch):
    sa_cases = [c for c in CASES if not c.get("assumed")
                and {"SA", "SA_over_A"} & set(c["expected"])]
    _psa_reported_as_sa(monkeypatch)
    assert any(not run.run_case(c)["passes"] for c in sa_cases)


def test_damped_step_sa_expectation_is_the_closed_form_peak():
    """Peak of |w^2 u + 2 z w v|/A at t = (pi - 2 asin z)/(w b) is 1 + exp(-z w t)."""
    w, z = 2 * math.pi, 0.2
    b = math.sqrt(1 - z * z)
    t = (math.pi - 2 * math.asin(z)) / (w * b)
    expected = BY_ID["spectrum-step-20pct-overshoot"]["expected"]["SA_over_A"]
    assert expected == pytest.approx(1 + math.exp(-z * w * t), rel=1e-15)


# Review round 4, point 1: under positive ground acceleration the relative
# restoring term w^2 u + 2 z w u' is negative; u'' + ag is its negative.
def test_damped_step_derivation_states_the_relative_equation_sign():
    import numpy as np

    from digitalmodel.seismic.sdof import integrate_sdof

    w, z, dt = 2 * math.pi, 0.2, 0.001
    t = np.arange(5001) * dt
    r = integrate_sdof(t, np.ones(t.size), natural_period_s=1.0, damping_ratio=z)
    restoring = w * w * r.relative_displacement_m + 2 * z * w * r.relative_velocity_m_s
    b = math.sqrt(1 - z*z)
    expected = math.exp(-z*w*.445) * math.cos(w*b*.445 + math.asin(z)) / b - 1
    assert restoring[445] == pytest.approx(expected, rel=1e-7)
    assert r.relative_acceleration_m_s2[445] + 1.0 == pytest.approx(-restoring[445], rel=1e-9)
    text = " ".join(str(v) for v in BY_ID["spectrum-step-20pct-overshoot"]["source"].values())
    text += " " + BY_ID["spectrum-step-20pct-overshoot"]["hand_calculation"]
    assert "-(w^2 u + 2 zeta w u')" in text
    assert "|w^2 u + 2 zeta w u'|" not in text
    assert "from rest, w^2 u + 2 zeta w u' =" not in text


# Review round 4, point 2: --id must name existing cases, or a strict run
# would score 0/0 (or a partial selection) and exit 0.
@pytest.mark.parametrize("ids", [
    ["spectrum-step-20pct-overshoo"],
    ["spectrum-step-undamped-daf2", "spectrum-step-20pct-overshoo"],
])
def test_unknown_case_id_is_refused(ids, capsys):
    argv = ["--strict"] + [a for i in ids for a in ("--id", i)]
    with pytest.raises(SystemExit) as exc:
        run.main(argv)
    assert exc.value.code == 2
    assert "spectrum-step-20pct-overshoo" in capsys.readouterr().err


def test_known_case_id_runs():
    assert run.main(["--strict", "--id", "spectrum-step-20pct-overshoot"]) == 0


# Review round 5, point 1: under a +1 m/s2 step the relative equation has
# -ag on the right, so the stepped displacement is negative; the worked
# example must carry the sign (or write |u_n|).
def test_undamped_step_derivation_states_the_displacement_sign():
    import numpy as np

    from digitalmodel.seismic.sdof import integrate_sdof

    w, h = 2 * math.pi, 0.001
    t = np.arange(5001) * h
    r = integrate_sdof(t, np.ones(t.size), natural_period_s=1.0, damping_ratio=0.0)
    theta = 64 * math.atan(w * h / 64)
    u_st = 1.0 / w**2
    assert r.relative_displacement_m[500] == pytest.approx(
        -u_st * (1 - math.cos(500 * theta)), rel=1e-9)
    assert r.relative_displacement_m[500] == pytest.approx(-0.050660591820, rel=1e-10)
    text = BY_ID["spectrum-step-undamped-daf2"]["hand_calculation"]
    assert "u_n = -u_st (1 - cos(n theta))" in text
    assert "u_n = u_st (1 - cos(n theta))" not in text


# Review round 5, point 2: the trapezoidal rule detunes both the stiffness
# and the damping term; the discrete steady amplitude loses 3.5e-4, not 2e-5.
def test_resonance_error_budget_includes_the_damping_term():
    import numpy as np

    from digitalmodel.seismic.sdof import integrate_sdof

    h, z = 0.01, 0.05
    x = math.pi * h
    r_ratio = math.tan(x) / x
    steady = 1.0 / math.hypot(1 - r_ratio**2, 2 * z * r_ratio)
    assert r_ratio == pytest.approx(1.000329116744, rel=1e-12)
    assert 1 - steady / 10 == pytest.approx(3.50657e-4, rel=1e-5)
    t = np.arange(6001) * h
    res = integrate_sdof(t, np.sin(2 * math.pi * t), natural_period_s=1.0, damping_ratio=z)
    peak = (2 * math.pi) ** 2 * np.nanmax(np.abs(res.relative_displacement_m))
    assert 1 - peak / 10 == pytest.approx(1 - np.sinc(h)**2, rel=1e-4)
    text = BY_ID["spectrum-resonance-5pct"]["hand_calculation"]
    assert "3.51e-4" in text and "3.29e-4" in text
    assert "~ 2e-5" not in text
