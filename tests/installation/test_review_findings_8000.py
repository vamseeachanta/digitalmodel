"""Review findings of the jumper_installation module report (#8000).

F1: a negative water depth gave a negative wire self-weight term, so the
lowering tension fell and the phase could read GO; a zero or negative Hs
reached ``math.sqrt`` or a division by a zero Tp. Each is now refused with
ValueError before any load is formed. Booleans are refused as depth or Hs.
"""

import math
from types import SimpleNamespace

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
