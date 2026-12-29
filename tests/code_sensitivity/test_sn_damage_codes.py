"""code_sensitivity for S-N fatigue: damage of one stress range block and the knee.

Constants are the library's (fatigue.sn_library), air, with the clause each comes
from; the values below are worked by hand from them, not read from the runner.

DNV-RP-C203 (2011) class D, Table 2-1: log a1 = 12.164, m1 = 3 above 1e7 cycles;
  log a2 = 15.606, m2 = 5 below; knee stress 10^((12.164 - 7)/3) = 52.642 MPa;
  thickness reference 25 mm, exponent 0.20.
API RP 2A-WSD (21st ed.) clause 5.5.1 Table 5.5.1-1, curve WJ: log a1 = 12.48, m1 = 3,
  log a2 = 16.13, m2 = 5, knee 1e7 cycles at 10^((12.48 - 7)/3) = 67.091 MPa;
  reference thickness 16 mm, exponent 0.25 (5.5.2).
BS 7608:2014 clause 16.2 Table 18, class D: log a1 = 12.18, m1 = 3; knee 5e7 cycles
  at 10^((12.18 - 7.69897)/3) = 31.166 MPa, log a2 = 15.16735, m2 = 5;
  thickness reference 25 mm, exponent 0.25.

Case A: 50 MPa, 16 mm (no thickness correction below the reference), 1e6 cycles.
  DNV: 50 < 52.642, so the second segment: N = 10^15.606 / 50^5 = 4.0365e15 / 3.125e8
       = 1.29167e7, damage 0.07742. (First slope would give 1.1670e7: the slope change
       is worth 10.7 %.)
  API: 50 < 67.091, second segment: N = 10^16.13 / 50^5 = 1.3490e16 / 3.125e8 = 4.3169e7,
       damage 0.02317.
  BS : 50 > 31.166, first segment: N = 10^12.18 / 50^3 = 1.5136e12 / 1.25e5 = 1.2109e7,
       damage 0.08259.
Case B: 40 MPa, 32 mm, DNV: factor (32/25)^0.20 = 1.05061, corrected 42.024 MPa, below
  the knee: N = 4.0365e15 / 42.024^5 = 4.0365e15 / 1.3101e8 = 3.081e7 (relative 1e-3).
Knee: DNV air 52.642 MPa at 1e7 cycles, slope 5 below; API 67.091 MPa at 1e7; BS 31.166 MPa
  at 5e7. DNV seawater with cathodic protection: log a1 = 11.764, knee at 1e6 cycles,
  10^((11.764 - 6)/3) = 83.432 MPa.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity

DNV, API, BS = "DNV-RP-C203", "API RP 2A-WSD", "BS 7608"
CASE = dict(stress_range_mpa=50.0, thickness_mm=16.0, block_cycles=1e6)


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def test_modules_are_registered_with_three_codes():
    for name in ("sn_fatigue_damage", "sn_fatigue_knee"):
        assert [c.code for c in REGISTRY[name].codes] == [DNV, API, BS]


def test_damage_of_one_block_by_hand():
    res = code_sensitivity("sn_fatigue_damage", CASE, DNV)
    assert row(res, DNV)["value"] == pytest.approx(1e6 * 50 ** 5 / 10 ** 15.606, rel=1e-9)
    assert row(res, DNV)["value"] == pytest.approx(0.07742, abs=5e-6)
    assert row(res, API)["value"] == pytest.approx(0.02317, abs=5e-6)
    assert row(res, BS)["value"] == pytest.approx(0.08259, abs=5e-6)
    assert row(res, DNV)["steps"]["allowable cycles"]["value"] == pytest.approx(1.29167e7, rel=1e-5)
    assert row(res, API)["ratio_to_chosen"] == pytest.approx(0.02317 / 0.07742, rel=1e-3)
    assert res["most_onerous_code"] == BS and res["lowest"]["code"] == API


def test_slope_change_is_a_step_and_the_applied_slope_is_reported():
    res = code_sensitivity("sn_fatigue_damage", CASE, DNV)
    assert row(res, DNV)["steps"]["slope applied"]["value"] == 5.0   # 50 < 52.642 MPa knee
    assert row(res, BS)["steps"]["slope applied"]["value"] == 3.0    # 50 > 31.166 MPa knee
    assert row(res, DNV)["steps"]["knee stress range"]["value"] == pytest.approx(52.642, abs=5e-4)
    assert row(res, BS)["steps"]["knee stress range"]["value"] == pytest.approx(31.166, abs=5e-4)
    assert row(res, API)["main_cause"] is not None


def test_thickness_correction_by_hand():
    res = code_sensitivity("sn_fatigue_damage", dict(stress_range_mpa=40.0, thickness_mm=32.0, block_cycles=1e6), DNV)
    d = row(res, DNV)
    assert d["steps"]["thickness correction factor"]["value"] == pytest.approx(1.05061, abs=5e-6)
    assert d["steps"]["allowable cycles"]["value"] == pytest.approx(3.081e7, rel=1e-3)
    assert d["value"] == pytest.approx(1e6 / 3.081e7, rel=1e-3)
    # API corrects from 16 mm with exponent 0.25: 2^0.25.
    assert row(res, API)["steps"]["thickness correction factor"]["value"] == pytest.approx(2 ** 0.25)


def test_verdict_is_damage_at_most_one():
    over = code_sensitivity("sn_fatigue_damage", {**CASE, "block_cycles": 1.5e7}, DNV)
    # 1.5e7 cycles: DNV 1.161 fails, API 0.347 passes, BS 1.239 fails.
    assert row(over, DNV)["verdict"] is False and row(over, API)["verdict"] is True
    assert row(over, BS)["verdict"] is False and over["verdict_changes"]


def test_damage_is_linear_in_cycles():
    a = row(code_sensitivity("sn_fatigue_damage", CASE, DNV), BS)["value"]
    b = row(code_sensitivity("sn_fatigue_damage", {**CASE, "block_cycles": 3e6}, DNV), BS)["value"]
    assert b == pytest.approx(3 * a, rel=1e-12)


def test_environment_without_a_curve_is_an_unavailable_row():
    res = code_sensitivity("sn_fatigue_damage", {**CASE, "environment": "seawater_cp"}, DNV)
    assert row(res, DNV)["available"] and not row(res, API)["available"] and not row(res, BS)["available"]


def test_knee_by_hand():
    res = code_sensitivity("sn_fatigue_knee", {}, DNV)
    d, a, b = row(res, DNV), row(res, API), row(res, BS)
    assert d["value"] == pytest.approx(10 ** ((12.164 - 7) / 3), rel=1e-9)
    assert a["value"] == pytest.approx(67.091, abs=5e-4)
    assert b["value"] == pytest.approx(31.166, abs=5e-4)
    # Endurance at the knee: the first segment gives the transition count.
    assert d["steps"]["endurance at the knee"]["value"] == pytest.approx(1e7, rel=1e-9)
    assert a["steps"]["endurance at the knee"]["value"] == pytest.approx(1e7, rel=1e-9)
    assert b["steps"]["endurance at the knee"]["value"] == pytest.approx(5e7, rel=1e-9)
    assert d["steps"]["slope below the knee"]["value"] == 5.0
    assert a["ratio_to_chosen"] == pytest.approx(67.091 / 52.642, rel=1e-4)
    assert res["most_onerous_code"] == BS


def test_knee_in_seawater_with_cathodic_protection_moves_to_1e6_cycles():
    res = code_sensitivity("sn_fatigue_knee", {"environment": "seawater_cp"}, DNV)
    d = row(res, DNV)
    assert d["value"] == pytest.approx(10 ** ((11.764 - 6) / 3), rel=1e-9)
    assert d["steps"]["endurance at the knee"]["value"] == pytest.approx(1e6, rel=1e-9)
    assert not row(res, API)["available"]


def test_input_errors():
    with pytest.raises(ValueError, match="missing"):
        code_sensitivity("sn_fatigue_damage", {"stress_range_mpa": 50.0, "thickness_mm": 16.0}, DNV)
    with pytest.raises(ValueError, match="block_cycles"):
        code_sensitivity("sn_fatigue_damage", {**CASE, "block_cycles": -1.0}, DNV)
    with pytest.raises(ValueError, match="environment"):
        code_sensitivity("sn_fatigue_knee", {"environment": "vacuum"}, DNV)
    assert math.isfinite(row(code_sensitivity("sn_fatigue_knee", {}, BS), DNV)["value"])


def test_reported_slope_and_endurance_follow_the_continuous_curve():
    # Table 2-1, D. 52.62 lies between the intersection and the nominal knee.
    d = row(code_sensitivity("sn_fatigue_damage", {**CASE, "stress_range_mpa": 52.62}, DNV), DNV)
    assert d["steps"]["slope applied"]["value"] == 3.0
    assert d["steps"]["allowable cycles"]["value"] == pytest.approx(10**12.164 / 52.62**3)
    # Table 2-1, F1. The second segment governs at the nominal air knee.
    f1 = row(code_sensitivity("sn_fatigue_knee", {"dnv_class": "F1"}, DNV), DNV)
    switch = 10 ** ((14.832 - 11.699) / 2)
    assert f1["steps"]["slope change stress range"]["value"] == pytest.approx(switch)
    assert f1["steps"]["endurance at the slope change"]["value"] == pytest.approx(10**11.699 / switch**3)
    assert f1["steps"]["endurance at the knee"]["value"] == pytest.approx(10**14.832 / f1["value"]**5)


@pytest.mark.parametrize("field", ["stress_range_mpa", "block_cycles"])
def test_damage_rejects_boolean_demand(field):
    with pytest.raises(ValueError, match=field):
        code_sensitivity("sn_fatigue_damage", {**CASE, field: True}, DNV)


@pytest.mark.parametrize("dtype", [np.int32, np.int64, np.float32])
def test_damage_accepts_numpy_scalars_without_losing_precision(dtype):
    inputs = {key: dtype(value) for key, value in CASE.items()}
    result = code_sensitivity("sn_fatigue_damage", inputs, DNV)
    assert row(result, DNV)["value"] == pytest.approx(1e6 * 50**5 / 10**15.606, rel=1e-12)
    assert all(type(result["inputs"][key]) is float for key in CASE)
    assert all(isinstance(value, dtype) for value in inputs.values())


@pytest.mark.parametrize("field", ["dnv_class", "api_class", "bs_class"])
def test_knee_refuses_missing_or_malformed_class(field):
    for bad in (None, np.ma.masked, np.bool_(True), np.nan, "", "D:air"):
        with pytest.raises(ValueError, match=field):
            code_sensitivity("sn_fatigue_knee", {field: bad}, DNV)
