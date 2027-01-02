"""Checked F109 absolute-stability run: ledger and recomputed checks (#689).

Hand values for the synthetic case (D = 0.5 m, t = 0.02 m, 0.05 m coat of
3000 kg/m3, empty, water 1000 kg/m3, g = 9.81 m/s2):
  mass - displaced = pi/4 x (7850 x 0.0384 + 3000 x 0.11 - 1000 x 0.36)
                   = pi/4 x 271.44 kg/m;  W = 9.81 x that = 2091.353 N/m
  coated D = 0.6 m; q = 0.5 x 1000 x 0.6 x (1.0 + 0.2)^2 = 432 N/m
  F_H = 1.0 x q = 432 N/m, F_L = 0.5 x q = 216 N/m, KC = 10 / 0.6, M = 0.2
  lateral = 1.1 x (432 + 0.6 x 216) / (0.6 x W) = 617.76 / 1254.812 = 0.4923
  vertical = 1.1 x 216 / W = 0.1136
"""

import copy
import datetime
import math

import numpy as np
import pytest
import yaml

from digitalmodel.subsea.on_bottom_stability.checked_f109 import (
    BASENAME, checked_f109_from_yaml, f109_assumptions, sanity_check_f109,
)

SPEC = {
    "pipe": {"D_outer_m": 0.5, "t_wall_m": 0.02, "rho_steel_kg_m3": 7850.0,
             "rho_coat_kg_m3": 3000.0, "t_coat_m": 0.05, "rho_contents_kg_m3": 0.0,
             "rho_w_kg_m3": 1000.0},
    "loads": {"U_extreme_m_s": 1.0, "T_extreme_s": 10.0, "V_extreme_m_s": 0.2,
              "C_H": 1.0, "C_Z": 0.5, "reduction_horizontal": 1.0, "reduction_vertical": 1.0},
    "check": {"mu_soil": 0.6, "gamma_SC": 1.1},
}
W_HAND = 9.81 * math.pi / 4 * 271.44


def _write(tmp_path, spec=SPEC):
    path = tmp_path / "f109.yml"
    path.write_text(yaml.safe_dump({BASENAME: spec}))
    return path


@pytest.fixture
def checked(tmp_path):
    return checked_f109_from_yaml(_write(tmp_path))


def test_hand_values_and_every_check_passes(checked):
    assert math.isclose(checked["W_s_N_m"], W_HAND, rel_tol=1e-12)
    assert math.isclose(checked["hydrodynamic_diameter_m"], 0.6, rel_tol=1e-12)
    assert math.isclose(checked["F_H_N_m"], 432.0, rel_tol=1e-12)
    assert math.isclose(checked["F_L_N_m"], 216.0, rel_tol=1e-12)
    assert math.isclose(checked["KC_extreme"], 10 / 0.6, rel_tol=1e-12)
    assert math.isclose(checked["utilisation"], 617.76 / (0.6 * W_HAND), rel_tol=1e-12)
    assert checked["is_stable"] is True
    assert len(checked["sanity_checks"]) == 12
    assert all(c["passed"] for c in checked["sanity_checks"])


def test_ledger_records_gravity_and_left_out_passive_resistance(checked):
    records = {r["field"]: r["value"] for r in checked["assumption_ledger"]["records"]}
    assert records == {"g_m_s2": 9.81, "check/F_R_N_m": 0.0}
    full = copy.deepcopy(SPEC)
    full["check"]["F_R_N_m"] = 0.0
    assert [r.field for r in f109_assumptions(full)] == ["g_m_s2"]


@pytest.mark.parametrize("key, factor", [
    ("W_s_N_m", 1.001), ("F_H_N_m", 1.001), ("F_L_N_m", 0.999),
    ("KC_extreme", 1.001), ("utilisation", 1.001),
])
def test_tampered_output_fails_its_check(checked, key, factor):
    result = copy.deepcopy(checked)
    result[key] *= factor
    assert any(not c["passed"] for c in sanity_check_f109(result))


def test_flipped_verdict_fails(checked):
    result = dict(checked, is_stable=False)
    failed = [c["check"] for c in sanity_check_f109(result) if not c["passed"]]
    assert failed == ["is_stable = utilisation within 1"]


def test_utilisation_exactly_one_is_stable(tmp_path):
    # gamma chosen so lateral = 1 to rounding: capacity / (F_H + mu F_L).
    spec = copy.deepcopy(SPEC)
    spec["check"]["gamma_SC"] = 0.6 * W_HAND / (432 + 0.6 * 216)
    result = checked_f109_from_yaml(_write(tmp_path, spec))
    assert math.isclose(result["utilisation"], 1.0, rel_tol=1e-9)
    assert result["is_stable"] is True


def test_int32_inputs_accepted(tmp_path):
    spec = copy.deepcopy(SPEC)
    spec["loads"]["T_extreme_s"] = 10
    result = checked_f109_from_yaml(_write(tmp_path, spec))
    assert math.isclose(result["KC_extreme"], 10 / 0.6, rel_tol=1e-12)
    inputs = copy.deepcopy(result)
    inputs["inputs"]["loads"]["T_extreme_s"] = np.int32(10)
    assert all(c["passed"] for c in sanity_check_f109(inputs))


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), float("nan"), None, "1.0", 1 + 0j, np.ma.masked,
    datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1),
])
@pytest.mark.parametrize("group, key", [
    ("pipe", "D_outer_m"), ("loads", "C_Z"), ("check", "mu_soil"), ("check", "F_R_N_m"),
])
def test_bad_scalar_refused_for_every_group(checked, bad, group, key):
    result = copy.deepcopy(checked)
    result["inputs"][group][key] = bad
    with pytest.raises((TypeError, ValueError)):
        sanity_check_f109(result)


@pytest.mark.parametrize("change", [
    lambda s: s["pipe"].pop("t_wall_m"),          # fully missing field
    lambda s: s["loads"].update(C_X=1.0),         # unknown field
    lambda s: s.pop("check"),                     # missing group
    lambda s: s["check"].update(passive_resistance_basis=1),
])
def test_malformed_spec_refused(tmp_path, change):
    spec = copy.deepcopy(SPEC)
    change(spec)
    with pytest.raises((TypeError, ValueError)):
        checked_f109_from_yaml(_write(tmp_path, spec))


def test_missing_block_refused(tmp_path):
    path = tmp_path / "other.yml"
    path.write_text("other: {}\n")
    with pytest.raises(ValueError, match=BASENAME):
        checked_f109_from_yaml(path)


def test_passive_resistance_enters_capacity(tmp_path):
    # lateral = 617.76 / (0.6 W + 100); the ledger then holds gravity only.
    spec = copy.deepcopy(SPEC)
    spec["check"].update(F_R_N_m=100.0, passive_resistance_basis="initial_penetration")
    result = checked_f109_from_yaml(_write(tmp_path, spec))
    assert math.isclose(result["lateral_utilisation"], 617.76 / (0.6 * W_HAND + 100), rel_tol=1e-12)
    assert [r["field"] for r in result["assumption_ledger"]["records"]] == ["g_m_s2"]
