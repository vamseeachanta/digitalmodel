"""Fail-closed guards for custom pipe capacity and material de-rating (#3279).

Findings A79 (MaterialProperties temperature de-rating), A80, A81 and A83
(PipeCapacity load-condition dispatch, evaluated wall and result identity).
"""

from copy import deepcopy
import math

import pytest

from digitalmodel.asset_integrity.common.data import AttributeDict
from digitalmodel.asset_integrity.custom import PipeCapacity as pipe_capacity_module
from digitalmodel.asset_integrity.custom.MaterialProperties import MaterialProperties
from digitalmodel.asset_integrity.custom.PipeCapacity import PipeCapacity
from digitalmodel.well.tubulars.casing import collapse_pressure

PIPE = "Outer_Pipe"


# --------------------------------------------------------------------------
# A79: temperature de-rating must not ignore the design temperature
# --------------------------------------------------------------------------


def test_a79_temperature_above_no_derating_domain_raises():
    data = {"Code": "ASME B31.8", "temperature": 500}
    original = deepcopy(data)
    with pytest.raises(ValueError, match="250"):
        MaterialProperties({}).temperatureDerating(data)
    assert data == original


@pytest.mark.parametrize("temperature", [None, math.nan, math.inf, "82", True])
def test_a79_invalid_temperature_raises(temperature):
    with pytest.raises(ValueError, match="temperature"):
        MaterialProperties({}).temperatureDerating(
            {"Code": "ASME B31.8", "temperature": temperature})


def test_a79_missing_temperature_raises():
    with pytest.raises(ValueError, match="temperature"):
        MaterialProperties({}).temperatureDerating({"Code": "ASME B31.8"})


def test_a79_temperature_inside_no_derating_domain_keeps_unit_factor():
    data = MaterialProperties({}).temperatureDerating(
        {"Code": "ASME B31.8", "temperature": 250})
    assert data["temperature_derating"] == 1


def _condition(temperature):
    return {"Code": [{PIPE: "ASME B31.8"}], "Temperature": temperature}


def test_a79_setup_uses_governing_condition_temperature():
    cfg = {"Design": [_condition({"Ambient": {PIPE: 50},
                                  "Operating": {PIPE: 500},
                                  "Maximum": None})]}
    original = deepcopy(cfg)
    with pytest.raises(ValueError, match="250"):
        MaterialProperties(cfg).set_up_temperature_derating(PIPE)
    assert cfg == original


@pytest.mark.parametrize("temperature", [
    pytest.param(None, id="no-temperature-block"),
    pytest.param({"Ambient": None, "Operating": None, "Maximum": None}, id="all-null"),
    pytest.param({"Operating": {"Inner_Pipe": 82}}, id="other-pipe-only"),
])
def test_a79_setup_without_design_temperature_raises(temperature):
    cfg = {"Design": [_condition(temperature)]}
    original = deepcopy(cfg)
    with pytest.raises(ValueError, match="temperature"):
        MaterialProperties(cfg).set_up_temperature_derating(PIPE)
    assert cfg == original


def test_a79_setup_inside_domain_writes_unit_factor():
    cfg = {"Design": [_condition({"Ambient": {PIPE: 50},
                                  "Operating": {PIPE: 82},
                                  "Maximum": None})]}
    MaterialProperties(cfg).set_up_temperature_derating(PIPE)
    assert cfg["Design"][0]["Material"]["temperature_derating"] == {
        PIPE: {"ASME B31.8": 1}}


# --------------------------------------------------------------------------
# A80: unknown/None load condition or empty check set must not return silently
# --------------------------------------------------------------------------


@pytest.mark.parametrize("load_condition", [None, "bogus"])
def test_a80_unsupported_load_condition_raises(load_condition):
    cfg = {"Design": [{"Code": [{PIPE: "unused"}],
                       "Load Condition": {PIPE: load_condition}}]}
    original = deepcopy(cfg)
    with pytest.raises(ValueError, match="load condition"):
        PipeCapacity(cfg).evaluate_load_conditions(PIPE)
    assert cfg == original


@pytest.mark.parametrize("cfg", [
    pytest.param({"Design": []}, id="empty-design"),
    pytest.param({"Design": [{"Code": [], "Load Condition": {PIPE: "internal_pressure"}}]},
                 id="empty-code"),
])
def test_a80_empty_check_set_raises(cfg):
    with pytest.raises(ValueError, match="no"):
        PipeCapacity(cfg).evaluate_load_conditions(PIPE)


def test_a80_later_bad_condition_refused_before_any_result():
    cfg = {"Design": [
        {"Code": [{PIPE: "unused"}], "Load Condition": {PIPE: "internal_pressure"}},
        {"Code": [{PIPE: "unused"}], "Load Condition": {PIPE: None}},
    ]}
    pc = PipeCapacity(cfg)
    pc.internal_pressure = lambda *args: pytest.fail("evaluated before validation")
    with pytest.raises(ValueError, match="load condition"):
        pc.evaluate_load_conditions(PIPE)


def test_a80_no_pipe_to_evaluate_raises():
    with pytest.raises(ValueError, match="no pipe"):
        PipeCapacity({"Outer_Pipe": None, "Inner_Pipe": None}).evaluate_pipe_wall()


# --------------------------------------------------------------------------
# A81: the evaluated (corrosion-reduced) wall reaches every code helper
# --------------------------------------------------------------------------


def _capacity_cfg(code, load_condition):
    return AttributeDict({
        PIPE: {
            "Geometry": {"Nominal_OD": 12.0, "Nominal_ID": 11.0, "Design_WT": 0.5,
                         "Corrosion_Allowance": 0.4},
            "Material": {"SMYS": 52000.0, "SMUS": 66000.0,
                         "WeldFactor": {"Seamless": 1.0}},
        },
        "Design": [{
            "Load Condition": {PIPE: load_condition},
            "InternalPressure": {PIPE: 1000.0},
            "ExternalPressure": {PIPE: 100.0},
            "Code": [{PIPE: code}],
            "Material": {"temperature_derating": {PIPE: {code: 1.0}}},
        }],
        "DesignFactors": {code: {load_condition: {"Fd": 0.72}}},
    })


def test_a81_cfr_30_part_250_uses_evaluated_wall():
    code = "30 CFR Part 250"
    cfg = _capacity_cfg(code, "internal_pressure")
    _, pressure = PipeCapacity(cfg).internal_pressure_specification_code_based_evaluation(
        0, PIPE, code, 0.1)
    expected = 2 * 0.1 * 52000.0 * 0.72 / 12.0 + 100.0
    assert pressure == pytest.approx(expected)


def test_a81_api_tr_5c3_uses_evaluated_wall():
    code = "API TR 5C3-2018"
    cfg = _capacity_cfg(code, "external_pressure")
    _, pressure = PipeCapacity(cfg).external_pressure_specification_code_based_evaluation(
        0, PIPE, code, 0.1)
    assert pressure == pytest.approx(collapse_pressure(12.0, 0.1, 52000.0)[0])


def test_a81_api_rp_16q_uses_evaluated_wall(monkeypatch):
    seen = []

    class RecordingVonMises:
        def __init__(self, cfg, pipe_flag, load_condition_index):
            pass

        def get_burst_pressure(self, t=None):
            seen.append(t)
            return 1.0

        def get_burst_minimum_thickness(self):
            return 0.2

    monkeypatch.setattr(pipe_capacity_module, "VonMises_Pipe", RecordingVonMises)
    code = "API RP 16Q-2017"
    cfg = _capacity_cfg(code, "internal_pressure")
    PipeCapacity(cfg).internal_pressure_specification_code_based_evaluation(
        0, PIPE, code, 0.1)
    assert seen == [0.1]


def _regime_cfg(code, factors):
    cfg = _capacity_cfg(code, "internal_pressure")
    cfg[PIPE]["Material"].update(SMYS=65000.0, SMUS=77000.0)
    cfg["DesignFactors"][code] = {"internal_pressure": factors,
                                  "D_over_T_Trasition_Ratio": 30}
    return cfg


def test_a81_api_rp_1111_regime_from_assessed_wall():
    # OD 12 in, nominal wall 0.5 in (D/t 24), assessed wall 0.3 in (D/t 40),
    # transition 30, SMYS + SMUS = 142 ksi, Fd 0.72. D/t 40 > 30 selects the
    # thin-wall form: 0.72 x 0.90 x 142000 x 0.3 / (12 - 0.3) = 2359.385 psi.
    # The nominal-wall regime gave the log form: 0.72 x 0.45 x 142000 x
    # ln(12 / 11.4) = 2359.902 psi.
    code = "API RP 1111-2009"
    cfg = _regime_cfg(code, {"Fd": 0.72})
    pressure = PipeCapacity(cfg).evaluate_burst_pressure_API_RP_1111(PIPE, code, 0, 0.3)
    assert pressure == pytest.approx(0.72 * 0.90 * 142000 * 0.3 / 11.7)
    assert pressure == pytest.approx(2359.385, abs=1e-3)


def test_a81_modified_barlow_regime_from_assessed_wall():
    # Allowable hoop stress 65000 x 0.72 x 1.0 x 1.0 = 46800 psi; external
    # pressure 100 psi. Assessed wall 0.3 in (D/t 40 >= 30): thin form
    # 2 x 0.3 x 46800 / 12 + 100 = 2440.0 psi. The nominal-wall regime (D/t 24)
    # gave the thick form 2 x 0.3 x 46800 / 11.7 + 100 = 2500.0 psi.
    code = "ASME B31.4"
    cfg = _regime_cfg(code, 0.72)
    pressure = PipeCapacity(cfg).evaluate_burst_pressure_modified_burlow_equation(
        PIPE, code, 0, 0.3)
    assert pressure == pytest.approx(2440.0)


@pytest.mark.parametrize("thickness", [0.0, -0.1, 6.0, math.nan, math.inf, None, True])
def test_a81_invalid_assessed_wall_is_refused(thickness):
    code = "API RP 1111-2009"
    cfg = _regime_cfg(code, {"Fd": 0.72})
    with pytest.raises(ValueError, match="assessed wall thickness"):
        PipeCapacity(cfg).evaluate_burst_pressure_API_RP_1111(PIPE, code, 0, thickness)


# --------------------------------------------------------------------------
# A83: a later design condition must not overwrite the governing result
# --------------------------------------------------------------------------


def _record(pc, index, minimum_thickness, pressure, thickness=0.5,
            tag="Zero Corrosion Allowance"):
    pc.update_pressure_results(minimum_thickness, PIPE, pressure, "ASME B31.8",
                               thickness, "internal_pressure", custom_tag=tag,
                               load_condition_index=index)


def test_a83_later_condition_keeps_governing_result():
    cfg = {}
    pc = PipeCapacity(cfg)
    _record(pc, 0, 1.0, 1000.0)
    _record(pc, 1, 0.1, 5000.0)
    result = cfg["Result"][PIPE]["internal_pressure"]["ASME B31.8"]
    tag = "Zero Corrosion Allowance"
    assert result["minimum_thickness"][tag] == 1.0
    assert result["Design_WT_Max_Pressure"][tag] == 1000.0
    assert result["thickness"][tag] == 0.5
    per_condition = result["by_design_condition"]
    assert per_condition[0]["minimum_thickness"][tag] == 1.0
    assert per_condition[1]["Design_WT_Max_Pressure"][tag] == 5000.0
    assert result["governing_design_condition"][tag] == {
        "minimum_thickness": 0, "Design_WT_Max_Pressure": 0}


def test_a83_result_requires_design_condition_identity():
    with pytest.raises(TypeError):
        PipeCapacity({}).update_pressure_results(
            1.0, PIPE, 1000.0, "ASME B31.8", 0.5, "internal_pressure",
            custom_tag="Zero Corrosion Allowance")


def test_a83_nan_result_refused():
    pc = PipeCapacity({})
    _record(pc, 0, 1.0, 1000.0)
    with pytest.raises(ValueError, match="finite"):
        _record(pc, 1, math.nan, 5000.0)


def test_a83_mismatched_evaluated_wall_refused():
    pc = PipeCapacity({})
    _record(pc, 0, 1.0, 1000.0, thickness=0.5)
    with pytest.raises(ValueError, match="wall"):
        _record(pc, 1, 0.1, 5000.0, thickness=0.4)


def test_a83_reevaluation_drops_earlier_design_conditions(monkeypatch):
    """A rerun with fewer conditions cannot be governed by a removed one."""
    pressures = {}

    def fake_internal(self, pipe_flag, code, index):
        _record(self, index, 0.1, pressures[index])

    monkeypatch.setattr(PipeCapacity, "internal_pressure", fake_internal)
    condition = {"Code": [{PIPE: "ASME B31.8"}],
                 "Load Condition": {PIPE: "internal_pressure"}}
    cfg = {"Design": [condition, deepcopy(condition)]}
    pc = PipeCapacity(cfg)
    pressures.update({0: 1000.0, 1: 500.0})
    pc.evaluate_load_conditions(PIPE)

    cfg["Design"] = [condition]
    pressures[0] = 1200.0
    pc.evaluate_load_conditions(PIPE)

    result = cfg["Result"][PIPE]["internal_pressure"]["ASME B31.8"]
    tag = "Zero Corrosion Allowance"
    assert set(result["by_design_condition"]) == {0}
    assert result["Design_WT_Max_Pressure"][tag] == 1200.0
    assert result["governing_design_condition"][tag]["Design_WT_Max_Pressure"] == 0


@pytest.mark.parametrize("temperature", [
    pytest.param({"Ambient": {PIPE: 50}, "Operating": {PIPE: None}}, id="operating-none"),
    pytest.param({"Ambient": {PIPE: 50}, "Operating": None}, id="operating-block-none"),
    pytest.param({"Ambient": {PIPE: 50}}, id="ambient-only"),
    pytest.param({"Operating": {PIPE: 82}, "Maximum": {PIPE: None}}, id="maximum-none"),
])
def test_a79_ambient_only_or_null_service_temperature_raises(temperature):
    """Review of #4965: Ambient 50 with Operating None gave factor 1."""
    cfg = {"Design": [_condition(temperature)]}
    original = deepcopy(cfg)
    with pytest.raises(ValueError, match="temperature"):
        MaterialProperties(cfg).set_up_temperature_derating(PIPE)
    assert cfg == original
