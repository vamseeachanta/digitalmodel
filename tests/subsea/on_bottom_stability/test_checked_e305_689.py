"""Checked E305 run: ledger and recomputed output checks (#689)."""

import copy
import datetime
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.subsea.on_bottom_stability.checked_e305 import (
    BASENAME, checked_e305_from_yaml, e305_assumptions, sanity_check_e305,
)

EXAMPLE = Path(__file__).parents[3] / "examples/workflows/on-bottom-stability-e305/input.yml"


@pytest.fixture(scope="module")
def checked():
    return checked_e305_from_yaml(EXAMPLE)


def _case(result, segment=0, case=0):
    return result["segments"][segment]["cases"][case]


def test_example_passes_every_check_with_hand_values(checked):
    # Per segment: mass x g - buoyancy, plus 6 weight fields rebuilt from the
    # pipe; per case: the phase check plus 17 recomputed values and two qualification checks at each level.
    assert len(checked["sanity_checks"]) == 2 + 2 * (7 + 2 * 20)
    assert all(check["passed"] for check in checked["sanity_checks"])
    # Phase 0: v = 2.0 x 0.5 + 1.0 = 2; drag = 0.5 x 1 x 3 x 1.2 x 4 = 7.2,
    # lift = 0.5 x 1 x 2 x 1.2 x 4 = 4.8; (7.2 + 0.5 x 4.8) / 0.5 x 3 = 57.6.
    case = _case(checked)
    assert math.isclose(case["unfactored_weight_n_m"], 57.6, rel_tol=1e-12)
    assert math.isclose(case["required_weight_n_m"], 72.0, rel_tol=1e-12)


def test_ledger_records_each_left_out_default(checked):
    fields = [r["field"] for r in checked["assumption_ledger"]["records"]]
    assert len(fields) == 8  # 2 segments x 2 cases x (duplicate_current, phase_count)
    assert "synthetic_b/extreme_current/phase_count" in fields
    assert not any(f.endswith("phase_rad") for f in fields)
    assert {r["value"] for r in checked["assumption_ledger"]["records"]} == {False, 720}


def test_fully_specified_table_gives_empty_ledger():
    params = yaml.safe_load(EXAMPLE.read_text())[BASENAME]
    for segment in params["segments"]:
        segment["cases"] = [dict(c, duplicate_current=False, phase_count=720) for c in segment["cases"]]
    assert len(e305_assumptions(params)) == 0


def test_checked_run_writes_no_outputs(tmp_path):
    target = tmp_path / "input.yml"
    target.write_text(EXAMPLE.read_text())
    checked_e305_from_yaml(target)
    assert list(tmp_path.iterdir()) == [target]


@pytest.mark.parametrize("key, factor", [
    ("unfactored_weight_n_m", 1.001), ("required_weight_n_m", 1.001),
    ("available_weight_n_m", 0.999), ("utilization", 1.001),
])
def test_tampered_output_fails_its_check(checked, key, factor):
    result = copy.deepcopy(checked)
    _case(result, 1, 1)[key] *= factor
    failed = [c["check"] for c in sanity_check_e305(result) if not c["passed"]]
    assert failed and all(name.startswith("synthetic_b/extreme_current") for name in failed)


def test_flipped_verdict_and_last_segment_weight_fail(checked):
    result = copy.deepcopy(checked)
    _case(result, 1, 1)["demand_pass"] = False
    result["segments"][-1]["weight"]["buoyancy_n_m"] += 1.0
    failed = {c["check"] for c in sanity_check_e305(result) if not c["passed"]}
    assert "synthetic_b/extreme_current: demand_pass = required within available" in failed
    assert "synthetic_b: submerged weight = mass x g - buoyancy" in failed


def test_required_on_available_counts_as_within(checked):
    result = copy.deepcopy(checked)
    case = _case(result)
    case["available_weight_n_m"] = case["required_weight_n_m"] * (1 - 1e-12)
    verdict = [c for c in sanity_check_e305(result) if "demand_pass" in c["check"]][0]
    assert verdict["expected"] is True and verdict["passed"]


def test_numpy_scalars_accepted(checked):
    result = copy.deepcopy(checked)
    _case(result)["required_weight_n_m"] = np.float32(72.0)
    _case(result)["phase_rad"] = np.int32(0)
    assert all(c["passed"] for c in sanity_check_e305(result))


@pytest.mark.parametrize("value, error", [
    (float("nan"), ValueError), (True, TypeError), (np.bool_(True), TypeError),
    (None, TypeError), ("72", TypeError), (72 + 0j, TypeError),
    (np.timedelta64(1, "s"), TypeError), (datetime.datetime(2026, 1, 1), TypeError),
    (np.ma.masked, TypeError),
])
def test_bad_reported_value_refused(checked, value, error):
    for key in ("required_weight_n_m", "phase_rad"):
        result = copy.deepcopy(checked)
        _case(result)[key] = value
        with pytest.raises(error):
            sanity_check_e305(result)


def test_bad_verdict_and_missing_fields_refused(checked):
    result = copy.deepcopy(checked)
    _case(result)["demand_pass"] = np.bool_(True)
    with pytest.raises(TypeError):
        sanity_check_e305(result)
    for drop in ("weight", "cases", "id"):
        result = copy.deepcopy(checked)
        del result["segments"][0][drop]
        with pytest.raises(ValueError):
            sanity_check_e305(result)
    with pytest.raises(ValueError):
        sanity_check_e305({"segments": []})
    # #7326 after-merge read, point 1: each of these passed every check.
    def no_cases_first(r): r["segments"][0]["cases"] = []
    def no_cases_any(r): [s.__setitem__("cases", []) for s in r["segments"]]
    def one_case_lost(r): r["segments"][1]["cases"].pop()
    def repeated_id(r): r["segments"].append(copy.deepcopy(r["segments"][0]))
    for mutate in (no_cases_first, no_cases_any, one_case_lost, repeated_id):
        result = copy.deepcopy(checked)
        mutate(result)
        with pytest.raises(ValueError):
            sanity_check_e305(result)


def test_searched_phase_and_zero_wave_pass(tmp_path):
    cfg = yaml.safe_load(EXAMPLE.read_text())
    for segment in cfg[BASENAME]["segments"]:
        segment["cases"] = [{k: v for k, v in c.items() if k != "phase_rad"} for c in segment["cases"]]
        segment["cases"][0]["cm"] = 1.5
        segment["cases"][1]["wave_velocity_m_s"] = 0.0
    target = tmp_path / "input.yml"
    target.write_text(yaml.safe_dump(cfg))
    checked = checked_e305_from_yaml(target)
    assert all(c["passed"] for c in checked["sanity_checks"])
    assert len(checked["assumption_ledger"]["records"]) == 12  # phase_rad now defaulted too


def test_duplicate_current(tmp_path):
    config = tmp_path / "input.yml"
    text = EXAMPLE.read_text().replace("current_m_s: 1.0", "current_m_s: 1.0\n          current_m_s: 0.2")
    config.write_text(text)
    with pytest.raises((ValueError, yaml.YAMLError), match="current_m_s"):
        checked_e305_from_yaml(config)


@pytest.mark.parametrize("level", ["result", "case"])
@pytest.mark.parametrize("field,value", [("qualified", True), ("os_f101_status", "PASS")])
def test_unsupported_qualification(checked, level, field, value):
    result = copy.deepcopy(checked)
    target = result if level == "result" else _case(result)
    target[field] = value
    assert any(field in c["check"] and not c["passed"] for c in sanity_check_e305(result))


STORM = """defaults: &base {current_m_s: 1.0}
storm: &storm {<<: *base, current_m_s: 2.0}
"""


def _one_segment(text):
    # Spell out the extreme-current case so its only merge is the one under test.
    head, cases = text.split("    - id: synthetic_b")[0].split("      cases:\n")
    current = cases.split("        - &synthetic_current\n")[0].replace(
        "- &synthetic_wave", "-").replace("extreme_wave", "extreme_current")
    current = current.replace("wave_velocity_m_s: 2.0", "wave_velocity_m_s: 1.0").replace(
        "period_s: 4.0", "period_s: 8.0").replace("current_m_s: 1.0", "current_m_s: 2.0")
    wave = cases.split("        - &synthetic_current\n")[0]
    return head + "      cases:\n" + wave + current


def test_nested_merge_override(tmp_path):
    expanded = _one_segment(EXAMPLE.read_text())
    merged = STORM + expanded.replace("current_m_s: 2.0", "<<: *storm")
    assert expanded.count("current_m_s: 2.0") == 1 and "<<: *storm" in merged
    assert yaml.safe_load(merged)[BASENAME] == yaml.safe_load(expanded)[BASENAME]
    results = []
    for name, text in (("expanded", expanded), ("merged", merged)):
        target = tmp_path / name / "input.yml"
        target.parent.mkdir()
        target.write_text(text)
        results.append(checked_e305_from_yaml(target)["sanity_checks"])
    assert results[0] == results[1] and len(results[1]) == 2 + 7 + 2 * 20
    assert all(check["passed"] for check in results[1])


def test_repeated_alias_still_refuses_duplicate(tmp_path):
    target = tmp_path / "input.yml"
    target.write_text(STORM + "again: {<<: *storm, current_m_s: 3.0, current_m_s: 4.0}\n"
                      + EXAMPLE.read_text())
    with pytest.raises(ValueError, match="current_m_s"):
        checked_e305_from_yaml(target)


def test_current_merge_sequence_and_duplicate_merge_keys(tmp_path):
    cfg = yaml.safe_load(EXAMPLE.read_text())[BASENAME]
    cfg["g"] = 9.81
    cfg["segments"] = cfg["segments"][:1]
    segment = cfg["segments"][0]
    segment["pipe"].update(steel_od_m=0.5, wall_m=0.02, steel_density_kg_m3=7850,
                           concrete_m=0.05, concrete_density_kg_m3=3000,
                           absorption_mass_fraction=0.02, water_density_kg_m3=1025)
    segment["cases"][1].update(R=1, Fw=1, cd=1, cm=1, cl=1, target_safety_factor=1, gamma_st=1)
    aliases = STORM.replace("current_m_s: 1.0", "current_m_s: 0.0")
    text = aliases + yaml.safe_dump({BASENAME: cfg}, sort_keys=False).replace(
        "current_m_s: 2.0", "<<: [*storm, *base]"
    )
    target = tmp_path / "input.yml"
    target.write_text(text)
    checked = checked_e305_from_yaml(target)
    case = _case(checked, case=1)
    # At phase zero the combined velocity is 3 m/s. Unit drag and lift
    # each give 0.5 rho D v^2, and demand is drag / mu + lift.
    assert case["required_weight_n_m"] == pytest.approx(0.5 * 1025 * 0.6 * 3**2 * (1 / 0.5 + 1))
    weight = 9.81 * math.pi / 4 * (7850 * (0.5**2 - 0.46**2)
                                  + 3000 * 1.02 * (0.6**2 - 0.5**2) - 1025 * 0.6**2)
    assert case["available_weight_n_m"] == pytest.approx(weight)
    assert case["demand_pass"] is False
    assert len(checked["sanity_checks"]) == 2 + 7 + 2 * 20
    target.write_text(text.replace("<<: [*storm, *base]", "<<: *base"))
    calm = _case(checked_e305_from_yaml(target), case=1)
    assert calm["required_weight_n_m"] == pytest.approx(case["required_weight_n_m"] / 9)
    assert calm["demand_pass"] is True
    target.write_text(text.replace("<<: [*storm, *base]", "<<: *storm\n      <<: *base"))
    with pytest.raises(ValueError, match="duplicate YAML key '<<'"):
        checked_e305_from_yaml(target)
