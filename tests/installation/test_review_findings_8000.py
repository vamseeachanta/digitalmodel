"""Review findings of the jumper_installation module report (#8000).

F1: a negative water depth gave a negative wire self-weight term, so the
lowering tension fell and the phase could read GO; a zero or negative Hs
reached ``math.sqrt`` or a division by a zero Tp. Each is now refused with
ValueError before any load is formed. Booleans are refused as depth or Hs.
"""

import math
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.installation.jumper_installation import calculations as jc

COMMON = {
    "od_m": 0.25,
    "mass_per_meter": {"total_air_kg_per_m": 100.0},
    "weight_per_meter": {"air_n_per_m": 1000.0, "submerged_n_per_m": 500.0},
}
JUMPER = {"length_m": 20.0}
VESSEL = {
    "crane_main": {"swl_max_te": 100.0, "main_wire_mbl_te": 200.0},
    "motion_characteristics": {"heave_rao": {"peak_amplitude_m_per_m": 0.5}},
}
CONFIG = SimpleNamespace(
    gravity_m_s2=10.0, seawater_density_kg_m3=1000.0, ca_cylinder=1.0,
    cable_unit_weight_sub_n_per_m=50.0, wire_allowable_factor=0.5,
    rigging_mass_kg=0.0, tp_coefficient=4.0, cs_slamming=3.0, cd_cylinder=1.0,
    v_lowering=0.5, daf_splash=1.0, splash_submerged_length_m=10.0,
)


@pytest.mark.parametrize("depth", [-1000.0, math.nan, math.inf, True])
def test_lowering_refuses_impossible_depth(depth):
    with pytest.raises(ValueError):
        jc.calc_phase_4_lowering(JUMPER, COMMON, VESSEL, depth, 1.0, config=CONFIG)


@pytest.mark.parametrize("hs", [0.0, -1.0, math.nan, math.inf, True])
def test_wave_phases_refuse_impossible_hs(hs):
    with pytest.raises(ValueError):
        jc.hs_to_tp(hs, config=CONFIG)
    with pytest.raises(ValueError):
        jc.calc_phase_3_splash(JUMPER, COMMON, VESSEL, hs, config=CONFIG)
    with pytest.raises(ValueError):
        jc.calc_phase_4_lowering(JUMPER, COMMON, VESSEL, 1000.0, hs, config=CONFIG)


def test_valid_depth_and_hs_are_unchanged():
    """Hand values: Tp = 4 s at Hs 1 m; static 500*20 + 50*1000 = 60 kN."""
    assert jc.hs_to_tp(1.0, config=CONFIG) == pytest.approx(4.0, rel=1e-12)
    out = jc.calc_phase_4_lowering(JUMPER, COMMON, VESSEL, 1000.0, 1.0, config=CONFIG)
    assert out["static_tension_kn"] == pytest.approx(60.0, abs=1e-9)
    shallow = jc.calc_phase_4_lowering(JUMPER, COMMON, VESSEL, 0.0, 1.0, config=CONFIG)
    assert shallow["static_tension_kn"] == pytest.approx(10.0, abs=1e-9)


@pytest.fixture
def sweep_settings():
    from pathlib import Path
    import yaml

    path = Path("src/digitalmodel/base_configs/modules/jumper_installation/jumper_installation.yml")
    settings = yaml.safe_load(path.read_text(encoding="utf-8"))["jumper_installation"]
    settings["constants"]["daf_liftoff"] = 1.5
    settings["vessels"]["selected"] = ["V"]
    settings["jumpers"]["lengths_m"] = [40]
    settings["sweep"] = {"depths_m": [1000], "hs_m": [2]}
    return settings


PIPE = dict(COMMON, od_m=.2, i_steel_m4=.00005, youngs_modulus_pa=200e9, smys_pa=350e6,
            weight_per_meter={"air_n_per_m": 980.665, "submerged_n_per_m": 700})
SPAN = dict(id="A", name="A", length_m=40, configuration={"horizontal_span_m": 30})
SHIP = dict(VESSEL, name="V", id="V", crane_main={"swl_max_te": 13.5, "main_wire_mbl_te": 25})


def test_sweep_rigging():
    result = jc.calc_phase_4_lowering(SPAN, PIPE, SHIP, 3000, 2)
    # Submerged steel mass = 5000 (1 - 1025/7850) kg.
    assert result["max_tension_te"] == pytest.approx(23.15, abs=.01)
    assert result["utilisation"] > 1


def test_lowering_rejects_negative_rigging_before_wire_check(sweep_settings):
    from digitalmodel.installation.jumper_installation.workflow import _workflow_config

    sweep_settings["constants"]["rigging_mass_kg"] = 0
    config = _workflow_config(sweep_settings)
    ship = dict(SHIP, crane_main=dict(SHIP["crane_main"], main_wire_mbl_te=21))
    out = jc.calc_phase_4_lowering(SPAN, PIPE, ship, 3000, 2, config=config)
    # Pipe and wire alone give 700 * 40 + 50 * 3000 N, MBL factor 0.85.
    assert out["static_tension_kn"] == 178
    assert out["allowable_te"] == 17.85
    assert out["max_tension_te"] == 18.48
    assert out["status"] == "FAIL"
    config.rigging_mass_kg = -1500
    with pytest.raises(ValueError, match="rigging_mass_kg"):
        jc.calc_phase_4_lowering(SPAN, PIPE, ship, 3000, 2, config=config)


def test_rigging_accepts_numpy_integer_at_both_entry_points(sweep_settings):
    from digitalmodel.installation.jumper_installation.workflow import _workflow_config

    sweep_settings["constants"]["rigging_mass_kg"] = np.int32(0)
    config = _workflow_config(sweep_settings)
    assert config.rigging_mass_kg == 0
    config.rigging_mass_kg = np.int32(0)
    out = jc.calc_phase_4_lowering(SPAN, PIPE, SHIP, 3000, 2, config)
    assert out["static_tension_kn"] == (700 * 40 + 50 * 3000) / 1000


@pytest.mark.parametrize("mass", [
    np.timedelta64(1, "ns"), np.datetime64("2026-01-01", "ns"), np.complex128(3 + 4j),
    np.bool_(True), True, np.ma.masked, math.nan, None, "invalid",
])
def test_invalid_rigging_is_named_before_conversion(sweep_settings, mass):
    from digitalmodel.installation.jumper_installation.workflow import _workflow_config

    config = _workflow_config(sweep_settings)
    sweep_settings["constants"]["rigging_mass_kg"] = config.rigging_mass_kg = mass
    with pytest.raises(ValueError, match="rigging_mass_kg"):
        _workflow_config(sweep_settings)
    with pytest.raises(ValueError, match="rigging_mass_kg"):
        jc.calc_phase_4_lowering(SPAN, PIPE, SHIP, 3000, 2, config)


def test_sweep_refuses_fully_missing_wave_heights(sweep_settings):
    from digitalmodel.installation.jumper_installation.workflow import _workflow_config

    sweep_settings["sweep"]["hs_m"] = np.ma.masked_all(2)
    with pytest.raises(ValueError, match="hs_m"):
        _workflow_config(sweep_settings)


def test_lowering_rejects_non_real_wire_strength():
    ship = dict(SHIP, crane_main={"main_wire_mbl_te": np.bool_(True)})
    with pytest.raises(ValueError, match="main_wire_mbl_te"):
        jc.calc_phase_4_lowering(SPAN, PIPE, ship, 3000, 2)


def test_sweep_duplicate_selection(sweep_settings):
    from digitalmodel.installation.jumper_installation.workflow import _workflow_config

    other = dict(SPAN, id="B", configuration={"horizontal_span_m": 20})
    with pytest.raises(ValueError, match="ambiguous"):
        jc.run_parametric_sweep([SHIP], PIPE, [SPAN, other], _workflow_config(sweep_settings))


def test_sweep_unrounded_summary(sweep_settings, tmp_path):
    from digitalmodel.installation.jumper_installation import workflow

    sweep_settings["constants"]["rigging_mass_kg"] = 5000.3
    config = workflow._workflow_config(sweep_settings)
    results, _ = jc.run_parametric_sweep([SHIP], PIPE, [SPAN], config)
    summary = workflow._summary(results, [workflow._case_row(results[0])], tmp_path, tmp_path, config)
    assert summary["max_utilisation"] == pytest.approx(9000.3 * 1.5 / 13500)
    assert summary["screening_status"] == "fail"


@pytest.mark.parametrize("section,key,value", [
    ("constants", "rigging_mass_kg", -1500),
    ("constants", "wire_allowable_factor", 1.5),
    ("constants", "daf_splash", 0),
    ("lift_span_model", "lift_span_m", True),
    ("tiein_span_model", "include_self_weight", "false"),
])
def test_sweep_config(sweep_settings, section, key, value):
    from digitalmodel.installation.jumper_installation.workflow import _workflow_config

    sweep_settings[section][key] = value
    with pytest.raises(ValueError):
        _workflow_config(sweep_settings)


@pytest.mark.parametrize("swl", [-10, 0])
def test_sweep_invalid_capacity(sweep_settings, swl):
    from digitalmodel.installation.jumper_installation import workflow

    config = workflow._workflow_config(sweep_settings)
    vessel = dict(SHIP, crane_main=dict(SHIP["crane_main"], swl_max_te=swl))
    with pytest.raises(ValueError, match="SWL"):
        jc.calc_phase_1_liftoff(SPAN, PIPE, vessel, config)
    results, _ = jc.run_parametric_sweep([vessel], PIPE, [SPAN], config)
    with pytest.raises(ValueError, match="SWL"):
        workflow._case_row(results[0])


def test_splash_requires_physical_inputs_before_adding_rigging():
    import numpy as np

    # At rest only the 2 t jumper and the wave slamming term load the hook.
    settings = dict(vars(CONFIG), v_lowering=np.int32(0))
    result = jc.calc_phase_3_splash(JUMPER, COMMON, VESSEL, np.int32(1), SimpleNamespace(**settings))
    slam = 0.5 * 1000 * 3 * 0.25 * 10 * (math.pi / 4)**2
    assert result["utilisation"] == pytest.approx((2000 * 10 + slam) / (10 * 1000 * 100))

    for bad in (True, np.bool_(True), np.ma.masked, math.nan, math.inf, None,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad"):
        for field in ("gravity_m_s2", "seawater_density_kg_m3", "cs_slamming",
                      "cd_cylinder", "v_lowering", "daf_splash", "rigging_mass_kg",
                      "splash_submerged_length_m", "tp_coefficient"):
            config = SimpleNamespace(**{**settings, field: bad})
            with pytest.raises((TypeError, ValueError), match=field):
                jc.calc_phase_3_splash(JUMPER, COMMON, VESSEL, 1, config)
        with pytest.raises((TypeError, ValueError), match="od_m"):
            jc.calc_phase_3_splash(JUMPER, dict(COMMON, od_m=bad), VESSEL, 1, CONFIG)
        with pytest.raises((TypeError, ValueError), match="length_m"):
            jc.calc_phase_3_splash(dict(length_m=bad), COMMON, VESSEL, 1, CONFIG)
    for mass in (0, -1, None, math.nan):
        common = dict(COMMON, mass_per_meter={"total_air_kg_per_m": mass})
        with pytest.raises((TypeError, ValueError), match="total_air_kg_per_m"):
            jc.calc_phase_3_splash(JUMPER, common, VESSEL, 1, CONFIG)
