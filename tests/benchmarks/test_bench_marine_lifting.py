"""Marine lifting benchmark: every case in benchmarks/marine_lifting/cases.yaml.

Each case runs through the public API (benchmarks/marine_lifting/run.py) and is
compared with a standard, textbook or hand-checked closed-form value. A case
that disagrees is a finding with an open issue; it is marked xfail (strict)
here until the module is fixed, so a fix shows up as XPASS.
"""

from __future__ import annotations

import contextlib
import importlib.util
import io
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "marine_lifting" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_marine_lifting_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()
SCORED = run.scored(CASES)

# Case id -> issue for a known discrepancy (do not change the module here).
# Empty: #6303, #6305 and #6309 were fixed on main by #6514, #6504 and #6512, and #6306, #6307
# and #6308 by #6326, so all 99 scored cases pass.
KNOWN_GAPS: dict[str, str] = {}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"daf-": 8, "tiprao-": 5, "slingcfg-": 5, "splashin-": 3, "splash-": 6,
          "tipxfer-": 4, "deriv-": 1, "tipacc-": 2, "stats-": 4, "harm-": 5, "oper-": 2,
          "persist-": 6, "campaign-": 1, "downtime-": 1, "wetwin-": 6, "fibre-": 5,
          "gonogo-": 3}

# Functions benchmarked elsewhere (benchmarks/marine_operations, mooring, structural);
# this set must not score them again.
SCORED_ELSEWHERE = (
    "lifting_lug", "tug.towline", "tug.bollard_pull", "tug.fendering",
    "marine_operations.towing", "rigging.statics", "sling_equal_strain",
    "splash_zone:slamming_force", "splash_zone:varying_buoyancy_force",
    "crane_tip_significant_motion", "crane_tip_significant_velocity",
    "weather_window_operability", "hs_limit_for_criterion", "weather_window.workflow",
    "orcaflex.weather_window", "jtube_pull_in",
)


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
    if case.get("assumed"):
        assert "not scored" in source["ref"], "say why an assumed case is not scored"


def test_no_case_repeats_another_benchmark():
    for case in CASES:
        for name in SCORED_ELSEWHERE:
            assert name not in case["function"], f"{case['id']} scores {name}, benchmarked elsewhere"


def test_case_count_in_range():
    assert 40 <= len(CASES) <= 100


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_unusual_inputs_are_covered():
    ids = [c["id"] for c in CASES]
    assert sum("int64" in i for i in ids) >= 8
    assert sum("nan" in i for i in ids) >= 10
    assert sum("zero" in i for i in ids) >= 8


def test_known_gaps_name_existing_scored_cases():
    ids = {c["id"] for c in SCORED}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    assumed = len(CASES) - len(SCORED)
    assert f"{passed}/{len(SCORED)} cases pass ({assumed} assumed cases not scored)" in out.getvalue()
    assert passed == len(SCORED) - len(KNOWN_GAPS)


def test_refusal_adapter_does_not_swallow_other_errors():
    with pytest.raises(TypeError):
        run._refusal({"target": "math:sqrt", "args": ["not a number"]})
    assert run._refusal({"target": "math:sqrt", "args": [-1.0]}) == {"refused": True}
    assert run._refusal({"target": "math:sqrt", "args": [4.0]}) == {"refused": False}


def test_wet_tow_refusal_builds_the_tow_outside_the_check():
    """A ValueError while building the tow is a broken case, not a refusal."""
    bad = {"hs_design_m": 4.0, "wind_m_s": 20.0, "route_m": 36000.0, "speed_m_s": 2.0,
           "forecast": [[2.0, 10.0]], "step_h": 1.0, "hs_alpha": 0.8, "wind_alpha": 0.7,
           "contingency_h": 2.0}
    bad["wind_m_s"] = float("nan")  # ConstantDriftCase refuses it while the tow is built
    with pytest.raises(ValueError):
        run._wet_tow_window_refusal(bad)


def test_numeric_strings_are_refused():
    with pytest.raises(ValueError):
        run._no_numeric_strings({"x": "1.0e8"}, "kwargs")
    with pytest.raises(ValueError):
        run._no_numeric_strings(["nan"], "kwargs")


# --- DNV-RP-H103 splash references, recomputed from each case's inputs --------
_RHO, _G, _CS = 1025.0, 9.80665, 5.0
_VCT_FACTOR = 1.8  # characteristic / significant crane-tip speed, H103 4.3.3.10-11 (30 min)


def _num(value):
    return float(value["args"][0]) if isinstance(value, dict) else float(value)


def _h103_reference(inp: dict, tz_ratio: float = 1.4049) -> dict:
    """H103 4.3.4-4.3.6 simplified-method slamming and varying buoyancy for a box."""
    area = inp["length_m"] * inp["width_m"]
    hs, tp = _num(inp["hs_m"]), _num(inp["tp_s"])
    zeta_a = 0.9 * hs
    vw = zeta_a * 2.0 * np.pi * tz_ratio / tp
    vct = _VCT_FACTOR * _num(inp["crane_tip_velocity_m_s"])
    vs = inp.get("lowering_velocity_m_s", 0.25) + np.hypot(vct, vw)
    ref = {"slamming_N": 0.5 * _RHO * _CS * area * vs**2}
    # H103 4.3.6.2: dV = Aw sqrt(zeta_a^2 + eta_ct^2). A case gives no crane-tip period, so eta_ct
    # is known only when the tip is still (eta_ct = 0); with a moving tip dV is not computed.
    if vct == 0.0:
        # Half immersed (the module's assumption): the excursion cannot exceed h/2.
        ref["varying_buoyancy_N"] = _RHO * _G * area * np.minimum(zeta_a, inp["height_m"] / 2.0)
    return ref


def test_splash_references_follow_h103():
    """Every H103 splash expectation uses the characteristic tip speed and a feasible dV."""
    checked = 0
    for case in CASES:
        if case.get("adapter") != "splash_case" or case["source"]["type"] != "standard":
            continue
        ref = _h103_reference(case["inputs"])
        for name, want in ref.items():
            if name in case["expected"]:
                # 1 % covers Tp = 1.4049 Tz against 1.4 Tz, as the case tolerance does.
                assert case["expected"][name] == pytest.approx(want, rel=0.01, abs=1e-9), \
                    f"{case['id']} {name}: expected {case['expected'][name]}, H103 gives {want}"
                checked += 1
    assert checked >= 5


def test_h103_reference_values():
    """Hand values: 1.8 x 0.5 m/s tip speed, and a 4 m box keeps dV = 90 m3."""
    calm = {"length_m": 10.0, "width_m": 5.0, "height_m": 2.0, "hs_m": 0.0, "tp_s": 8.0,
            "crane_tip_velocity_m_s": 0.5, "lowering_velocity_m_s": 0.25}
    assert _h103_reference(calm)["slamming_N"] == pytest.approx(169445.3125, rel=1e-12)
    hs2 = dict(calm, hs_m=2.0)
    assert _h103_reference(hs2)["slamming_N"] == pytest.approx(756895.889, rel=1e-9)
    assert _h103_reference(hs2, 1.4)["slamming_N"] == pytest.approx(752972.370, rel=1e-9)
    still = dict(hs2, crane_tip_velocity_m_s=0.0)
    assert _h103_reference(still)["varying_buoyancy_N"] == pytest.approx(502590.8125, rel=1e-12)
    assert _h103_reference(dict(still, height_m=4.0))["varying_buoyancy_N"] == \
        pytest.approx(904663.4625, rel=1e-12)


def test_h103_reference_leaves_out_dv_for_a_moving_tip():
    """H103 4.3.6.2 adds eta_ct to dV; without a tip period the guard computes no dV."""
    calm = {"length_m": 10.0, "width_m": 5.0, "height_m": 2.0, "hs_m": 0.0, "tp_s": 8.0,
            "crane_tip_velocity_m_s": 0.5, "lowering_velocity_m_s": 0.25}
    assert "varying_buoyancy_N" not in _h103_reference(calm)
    assert "varying_buoyancy_N" not in _h103_reference(
        dict(calm, crane_tip_velocity_m_s={"new": "numpy:int32", "args": [1]}))
    assert _h103_reference(dict(calm, crane_tip_velocity_m_s=0.0))["varying_buoyancy_N"] == 0.0


def test_h103_reference_nan_height_gives_nan_dv():
    """min(0.9 Hs, nan) is 0.9 Hs; a NaN box height must not give the uncapped 904663 N."""
    still = {"length_m": 10.0, "width_m": 5.0, "height_m": float("nan"), "hs_m": 2.0,
             "tp_s": 8.0, "crane_tip_velocity_m_s": 0.0, "lowering_velocity_m_s": 0.25}
    assert np.isnan(_h103_reference(still)["varying_buoyancy_N"])


def test_no_h103_case_scores_dv_with_a_moving_tip():
    """No case gives eta_ct, so a dV scored with vct > 0 would drop the 4.3.6.2 eta_ct term."""
    for case in CASES:
        if case.get("adapter") != "splash_case" or case["source"]["type"] != "standard":
            continue
        if _num(case["inputs"]["crane_tip_velocity_m_s"]) != 0.0:
            assert "varying_buoyancy_N" not in case["expected"], case["id"]


def test_splash_accepts_int32_inputs():
    """numpy.int32 Hs, Tp and tip speed give the same 8007.8125 N as the int64 case."""
    case = next(c for c in CASES if c["id"] == "splash-int64-inputs")
    inputs = {k: ({**v, "new": "numpy:int32"} if isinstance(v, dict) else v)
              for k, v in case["inputs"].items()}
    result = run.ADAPTERS["splash_case"][0](inputs)
    assert result["slamming_N"] == pytest.approx(8007.8125, rel=1e-12)


def test_bool_expectation_needs_a_bool():
    assert run._within(True, True, {})[0]
    assert run._within(np.bool_(True), True, {})[0]
    assert not run._within(1, True, {})[0]
    assert not run._within(1.0, True, {})[0]
    assert not run._within(np.int32(0), False, {})[0]
    assert not run._within(float("nan"), False, {})[0]


def test_numeric_expectation_refuses_a_bool():
    """A flag is not a number: True would otherwise score as 1.0."""
    assert not run._within(True, 1.0, {"rel": 1e-9})[0]
    assert not run._within(np.bool_(True), 1.0, {"rel": 1e-9})[0]
    assert not run._within(np.bool_(False), 0, {"abs": 0.5})[0]
    assert run._within(np.int32(1), 1.0, {"rel": 1e-9})[0]


def test_strict_run_with_no_case_fails():
    assert run.main(["--strict", "--id", "no-such-case"]) == 1
    assert run.main(["--id", "no-such-case"]) == 0


@pytest.mark.parametrize("text", ["", "other: 1\n", "cases: 3\n"])
def test_cases_file_without_a_case_list_is_refused(tmp_path, text):
    path = tmp_path / "cases.yaml"
    path.write_text(text, encoding="utf-8")
    with pytest.raises(ValueError, match="list under 'cases'"):
        run.load_cases(path)


def test_report_writes_to_the_current_stdout():
    buffer = io.StringIO()
    with contextlib.redirect_stdout(buffer):
        run.report(run.run([c for c in CASES if c["id"] == "splash-int64-inputs"]))
    assert "1/1 cases pass" in buffer.getvalue()
