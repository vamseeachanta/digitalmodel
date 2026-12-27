"""#7326 after-merge read: the checked E305 run must not pass a broken result.

Point 1 (missing or repeated cases and segments) is tested in
``test_checked_e305_689.py::test_bad_verdict_and_missing_fields_refused``.
Point 2: the phase and the weight block are checked, not trusted.
"""

import copy
import dataclasses
import datetime
import math
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.subsea.on_bottom_stability.checked_e305 import (
    BASENAME, checked_e305_from_yaml, sanity_check_e305,
)
from digitalmodel.subsea.on_bottom_stability.e305_simplified import Case, evaluate_case

EXAMPLE = Path(__file__).parents[3] / "examples/workflows/on-bottom-stability-e305/input.yml"
BAD = [
    (float("nan"), ValueError), (True, TypeError), (np.bool_(True), TypeError),
    ("1.0", TypeError), (1 + 0j, TypeError), (np.timedelta64(1, "s"), TypeError),
    (datetime.datetime(2026, 1, 1), TypeError), (datetime.timedelta(1), TypeError),
    (np.ma.masked, TypeError),
]


@pytest.fixture(scope="module")
def checked():
    return checked_e305_from_yaml(EXAMPLE)


@pytest.fixture(scope="module")
def searched(tmp_path_factory):
    cfg = yaml.safe_load(EXAMPLE.read_text())
    for segment in cfg[BASENAME]["segments"]:
        segment["cases"] = [{k: v for k, v in c.items() if k != "phase_rad"} for c in segment["cases"]]
        segment["cases"][0]["cm"] = 1.5
    target = tmp_path_factory.mktemp("searched") / "input.yml"
    target.write_text(yaml.safe_dump(cfg))
    return checked_e305_from_yaml(target)


def _reevaluate(result, segment, *, phase=None, diameter=None, available=None):
    """Rewrite a segment's cases so every reported value agrees with itself."""
    seg = result["segments"][segment]
    weight = seg["weight"]
    for i, case in enumerate(seg["cases"]):
        inputs = Case(**case["inputs"])
        if phase is not None and i == 0:
            inputs = dataclasses.replace(inputs, phase_rad=phase)
        row = dataclasses.asdict(evaluate_case(
            inputs, diameter_m=diameter or weight["hydrodynamic_diameter_m"],
            rho_water_kg_m3=seg["pipe"]["water_density_kg_m3"],
            available_weight_n_m=available or weight["submerged_weight_n_m"]))
        case.update({k: v for k, v in row.items() if k not in ("citations",)})


def _failed(result):
    return {c["check"] for c in sanity_check_e305(result) if not c["passed"]}


def test_fixed_phase_cannot_move_half_a_cycle(checked):
    result = copy.deepcopy(checked)
    cases = result["segments"][0]["cases"]
    cases.reverse()  # reevaluate the current case at the wrong phase
    phase = math.tau * 10**9
    cases[0]["inputs"]["phase_rad"] = phase
    _reevaluate(result, 0, phase=phase + math.pi)
    # Required = 18 v^2, with v = 2 +/- 0.5 m/s. Available = 25.6 pi N/m.
    assert cases[0]["required_weight_n_m"] == pytest.approx(40.5)
    assert cases[0]["demand_pass"]
    checks = {c["check"]: c for c in sanity_check_e305(result)}
    prefix = "synthetic_a/extreme_current: "
    assert not checks[prefix + "phase = fixed input phase"]["passed"]
    assert checks[prefix + "required = demand x target safety factor"]["expected"] == pytest.approx(112.5)
    assert not checks[prefix + "demand_pass = required within available"]["passed"]


def test_rounded_demand_cannot_mask_missed_peak(checked):
    result = copy.deepcopy(checked)
    case = result["segments"][0]["cases"][0]
    case["inputs"].update(phase_rad=None, Fw=3.3510321691907627)
    _reevaluate(result, 0, phase=0.00005)
    case["unfactored_weight_n_m"] = 64.3398176
    assert case["demand_pass"]
    # At zero phase, required = 24 Fw, just outside the 1e-9 limit.
    peak = 24 * case["inputs"]["Fw"]
    assert peak / (25.6 * math.pi) == pytest.approx(1.0000000016, abs=1e-14)
    failed = _failed(result)
    assert "synthetic_a/extreme_wave: demand = maximum over phase" in failed
    assert "synthetic_a/extreme_wave: demand_pass = required within available" in failed


def test_rounded_available_weight_cannot_flip_verdict(checked):
    result = copy.deepcopy(checked)
    case = result["segments"][0]["cases"][0]
    case["inputs"]["Fw"] = 3.3510321691907627
    # Raising the reported weight within tolerance moves utilisation from
    # 1 + 1.6e-9 to 1 + 0.8e-9. The pipe still supplies only 25.6 pi N/m.
    _reevaluate(result, 0, available=25.6 * math.pi * (1 + 0.8e-9))
    assert case["demand_pass"]
    assert _failed(result) == {"synthetic_a/extreme_wave: demand_pass = required within available"}


def test_demand_at_another_fixed_phase_fails(checked):
    # Input phase 0: v = 2.0 x 0.5 + 1.0 = 2; (7.2 + 0.5 x 4.8) / 0.5 x 3 = 57.6.
    # At pi, v = 1 - 1 = 0, so drag, lift and the demand are zero (cm = 0).
    result = copy.deepcopy(checked)
    _reevaluate(result, 0, phase=math.pi)
    case = result["segments"][0]["cases"][0]
    assert case["unfactored_weight_n_m"] == 0.0 and case["utilization"] == 0.0
    assert case["inputs"]["phase_rad"] == 0.0
    assert _failed(result) == {
        "synthetic_a/extreme_wave: phase = fixed input phase",
        "synthetic_a/extreme_wave: required = demand x target safety factor",
        "synthetic_a/extreme_wave: utilization = required / available",
        "synthetic_a/extreme_wave: safety factor = available / demand",
    }


def test_searched_phase_off_the_maximum_fails(searched):
    assert all(c["passed"] for c in searched["sanity_checks"])
    result = copy.deepcopy(searched)
    case = result["segments"][0]["cases"][0]
    peak = case["unfactored_weight_n_m"]
    _reevaluate(result, 0, phase=case["phase_rad"] + 1.0)
    case["inputs"]["phase_rad"] = None  # the case still asks for the search
    assert case["unfactored_weight_n_m"] < peak
    assert _failed(result) == {
        "synthetic_a/extreme_wave: demand = maximum over phase",
        "synthetic_a/extreme_wave: required = demand x target safety factor",
        "synthetic_a/extreme_wave: utilization = required / available",
        "synthetic_a/extreme_wave: safety factor = available / demand",
    }


def test_halved_diameter_with_matching_demands_fails(checked):
    result = copy.deepcopy(checked)
    weight = result["segments"][1]["weight"]
    weight["hydrodynamic_diameter_m"] *= 0.5
    _reevaluate(result, 1, diameter=weight["hydrodynamic_diameter_m"])
    assert "synthetic_b: hydrodynamic_diameter_m = weight build-up of pipe" in _failed(result)


def test_doubled_mass_with_matching_weights_fails(checked):
    result = copy.deepcopy(checked)
    weight = result["segments"][0]["weight"]
    weight["mass_kg_m"] *= 2
    weight["weight_n_m"] = weight["mass_kg_m"] * weight["g_m_s2"]
    weight["submerged_weight_n_m"] = weight["weight_n_m"] - weight["buoyancy_n_m"]
    _reevaluate(result, 0, available=weight["submerged_weight_n_m"])
    failed = _failed(result)
    assert "synthetic_a: mass_kg_m = weight build-up of pipe" in failed
    assert "synthetic_a: submerged weight = mass x g - buoyancy" not in failed


@pytest.mark.parametrize("key, check", [
    ("safety_factor", "safety factor = available / demand"),
    ("drag_n_m", "drag at reported phase"), ("lift_n_m", "lift at reported phase"),
    ("K", "K = wave velocity x period / diameter"), ("M", "M = current / wave velocity"),
    ("R", "R = input R"), ("Fw", "Fw = input Fw"), ("period_s", "period = input period"),
    ("gamma_st_requested", "gamma_st recorded = input gamma_st"),
])
def test_each_unchecked_field_now_checked(checked, key, check):
    result = copy.deepcopy(checked)
    result["segments"][1]["cases"][1][key] *= 2
    assert _failed(result) == {f"synthetic_b/extreme_current: {check}"}


def test_text_and_flag_fields_checked(checked):
    result = copy.deepcopy(checked)
    case = result["segments"][0]["cases"][1]
    case["reduction_application"] = "wave_and_current"
    case["duplicate_current"] = True
    assert _failed(result) == {
        "synthetic_a/extreme_current: reduction_application = input",
        "synthetic_a/extreme_current: duplicate_current = input",
    }


def test_swapped_roles_and_repeated_role_refused(checked):
    result = copy.deepcopy(checked)
    wave, current = result["segments"][0]["cases"]
    wave["role"], current["role"] = "extreme_current", "extreme_wave"
    with pytest.raises(ValueError, match="differs from its inputs"):
        sanity_check_e305(result)
    result = copy.deepcopy(checked)
    result["segments"][0]["cases"][1] = copy.deepcopy(result["segments"][0]["cases"][0])
    with pytest.raises(ValueError, match="one extreme_wave"):
        sanity_check_e305(result)
    result = copy.deepcopy(checked)
    result["segments"][0]["cases"][0] = 1.0
    with pytest.raises(TypeError):
        sanity_check_e305(result)
    result = copy.deepcopy(checked)
    result["segments"][0]["cases"] = tuple(result["segments"][0]["cases"])
    with pytest.raises(ValueError):
        sanity_check_e305(result)


def _set(result, where, key, value):
    seg = result["segments"][0]
    target = {"case": seg["cases"][0], "inputs": seg["cases"][0]["inputs"], "pipe": seg["pipe"],
              "weight": seg["weight"], "result": result}[where]
    if value is ...:
        del target[key]
    else:
        target[key] = value


FIELDS = [("case", "drag_n_m"), ("case", "safety_factor"), ("case", "M"), ("inputs", "cd"),
          ("pipe", "steel_od_m"), ("weight", "weight_n_m"), ("result", "g")]


@pytest.mark.parametrize("where, key", FIELDS)
@pytest.mark.parametrize("value, error", BAD)
def test_bad_values_refused_in_new_fields(checked, where, key, value, error):
    result = copy.deepcopy(checked)
    _set(result, where, key, value)
    with pytest.raises(error):
        sanity_check_e305(result)


@pytest.mark.parametrize("where, key", FIELDS)
def test_missing_column_refused(checked, where, key):
    result = copy.deepcopy(checked)
    _set(result, where, key, ...)
    with pytest.raises(ValueError, match=f"missing {key}"):
        sanity_check_e305(result)


@pytest.mark.parametrize("where, key", [("case", "drag_n_m"), ("inputs", "cd"),
                                        ("pipe", "steel_od_m"), ("result", "g")])
def test_none_refused_where_a_number_is_required(checked, where, key):
    result = copy.deepcopy(checked)
    _set(result, where, key, None)
    with pytest.raises(TypeError):
        sanity_check_e305(result)


@pytest.mark.parametrize("where,key,value", [
    ("pipe", "field_joint_fraction", Fraction(2**54 + 1, 2**54)),
    ("pipe", "added_mass_kg_m", Decimal("-1e-400")),
    ("inputs", "cm", Decimal("-1e-400")),
])
def test_physical_bounds_before_float_conversion(checked, where, key, value):
    result = copy.deepcopy(checked)
    if key == "field_joint_fraction":
        result["segments"][0]["pipe"].update(
            field_joint_fraction=1, field_joint_m=0.1, field_joint_density_kg_m3=20)
        assert not _failed(result)
    _set(result, where, key, value)
    with pytest.raises(ValueError, match=key):
        sanity_check_e305(result)


def test_numpy_integer_decimal_and_fraction_accepted(checked):
    result = copy.deepcopy(checked)
    _set(result, "inputs", "cd", np.int64(3))
    _set(result, "inputs", "phase_rad", np.int32(0))
    _set(result, "pipe", "steel_od_m", np.int16(1))
    _set(result, "pipe", "wall_m", Fraction(1, 10))
    _set(result, "weight", "g_m_s2", np.uint8(10))
    _set(result, "result", "g", Decimal("10"))
    assert all(c["passed"] for c in sanity_check_e305(result))


def test_unknown_pipe_field_and_bad_flag_refused(checked):
    result = copy.deepcopy(checked)
    _set(result, "pipe", "colour", "red")
    with pytest.raises(ValueError, match="unknown fields"):
        sanity_check_e305(result)
    result = copy.deepcopy(checked)
    _set(result, "case", "duplicate_current", np.bool_(False))
    with pytest.raises(TypeError):
        sanity_check_e305(result)


def test_segment_id_of_wrong_type_is_a_type_error(checked):
    result = copy.deepcopy(checked)
    result["segments"][0]["id"] = 7
    with pytest.raises(TypeError):
        sanity_check_e305(result)


@pytest.mark.parametrize("block", [None, "text", [1, 2]])
def test_block_that_is_not_a_mapping_is_a_type_error(tmp_path, block):
    target = tmp_path / "input.yml"
    target.write_text(yaml.safe_dump({BASENAME: block}))
    with pytest.raises(TypeError, match=f"{BASENAME} must be a mapping"):
        checked_e305_from_yaml(target)
