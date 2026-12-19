"""Lift dynamic factor: stated by the caller or DNVGL-ST-N001 (2016) Table 16-1 (#5200).

Offshore, 3 t to 100 t: 1 + 0.25 sqrt(100 / SHL), SHL the static hook load in t.
"""

from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml

import digitalmodel
from digitalmodel.installation.installation_pamphlet.calculations import assess_lifts
from digitalmodel.installation.jumper_installation import calculations as jumper
from digitalmodel.lifting_lug.code_checks import lift_dynamic_factor
from digitalmodel.marine_ops.installation import go_no_go, jumper_lift, vessel_suitability
from digitalmodel.marine_ops.installation.vessel_suitability import LiftRequirement, assess_vessel

# 900 kg/m of pipe, 50 m long, plus 5 t of rigging: a 50 t static hook load.
JUMPER = {"length_m": 50.0, "configuration": {"horizontal_span_m": 40.0}}
COMMON = {
    "mass_per_meter": {"total_air_kg_per_m": 900.0},
    "weight_per_meter": {"air_n_per_m": 8825.985},
    "od_m": 0.5,
    "i_steel_m4": 1.0e-3,
    "smys_pa": 450e6,
}
VESSEL = {"crane_main": {"swl_max_te": 100.0}}


def config(**lift):
    values = dict(
        gravity_m_s2=9.80665, rigging_mass_kg=5000.0, bending_allowable=0.6,
        lift_span_fraction=0.5, lift_span_m=None, lift_moment_coeff=8.0,
    )
    return SimpleNamespace(**values, **lift)


@pytest.mark.parametrize(
    "load_t, location, factor",
    [
        (50.0, "offshore", 1.3536),  # 1 + 0.25 x sqrt(2)
        (10.0, "offshore", 1.7906),  # 1 + 0.25 x sqrt(10)
        (50.0, "inshore", 1.1407),  # 1.07 + 0.05 x sqrt(2)
        (50.0, "onshore", 1.10),
        (250.0, "offshore", 1.25),
    ],
)
def test_table_16_1(load_t, location, factor):
    value, basis = lift_dynamic_factor(load_t, None, location)
    assert value == pytest.approx(factor, abs=1e-4)
    assert basis == f"DNVGL-ST-N001 (2016) Table 16-1, {location}, lift in air"


def test_no_factor_is_assumed():
    with pytest.raises(ValueError, match="no factor is assumed"):
        lift_dynamic_factor(50.0)
    with pytest.raises(ValueError, match="no factor is assumed"):
        lift_dynamic_factor(50.0, 1.3, "offshore")
    with pytest.raises(ValueError, match="at least 1.0"):
        lift_dynamic_factor(50.0, 0.9)
    assert lift_dynamic_factor(50.0, 1.2) == (1.2, "given by the caller")


def test_jumper_hook_load_at_50_t_offshore():
    # 50 t x 1.35355 = 67.68 t on a 100 t crane. The old 1.10 gave 55.0 t, 1.23 times less.
    result = jumper.calc_phase_1_liftoff(JUMPER, COMMON, VESSEL, config(lift_location="offshore"))
    assert result["mass_total_kg"] == 50000.0
    assert result["hook_load_te"] == pytest.approx(67.68, abs=0.005)
    assert result["utilisation"] == pytest.approx(0.6768, abs=1e-4)
    assert result["daf_basis"].startswith("DNVGL-ST-N001 (2016) Table 16-1, offshore")


def test_jumper_bending_uses_the_same_factor():
    # w = 8825.985 x 1.35355 = 11,946.4 N/m; span 20 m: M = w x 400 / 8 = 597.32 kN m.
    # sigma = 597.32e3 x 0.25 / 1e-3 = 149.33 MPa on 270 MPa = 0.5531.
    result = jumper.calc_phase_2_inair_bending(JUMPER, COMMON, config(lift_location="offshore"))
    assert result["bending_moment_knm"] == pytest.approx(597.32, abs=0.02)
    assert result["utilisation"] == pytest.approx(0.5531, abs=1e-4)


def test_jumper_without_a_factor_is_refused():
    for missing in (None, config()):
        with pytest.raises(ValueError, match="no factor is assumed"):
            jumper.calc_phase_1_liftoff(JUMPER, COMMON, VESSEL, missing)
    vessel, common_jumper = {"name": "V"}, {**JUMPER, "name": "J"}
    with pytest.raises(ValueError, match="no factor is assumed"):
        jumper.run_parametric_sweep([vessel], COMMON, [common_jumper])


def test_base_configs_do_not_supply_a_favourable_factor():
    base = Path(digitalmodel.__file__).parent / "base_configs" / "modules"
    read = lambda name: yaml.safe_load((base / name / f"{name}.yml").read_text(encoding="utf-8"))[name]
    constants = read("jumper_installation")["constants"]
    assert "daf_liftoff" not in constants and "lift_location" not in constants
    pamphlet = read("installation_pamphlet")
    assert "daf" not in pamphlet and pamphlet["lift_location"] == "offshore"


def test_pamphlet_lift_rows_by_location_or_stated_factor(monkeypatch):
    # 50 t offshore: 50 x 1.35355 = 67.7 t; 250 t: 250 x 1.25 = 312.5 t.
    monkeypatch.setattr(vessel_suitability, "assess_named", lambda name, req: None)
    items = [{"item": "A", "mass_air_te": 50.0}, {"item": "B", "mass_air_te": 250.0}]
    rows = assess_lifts({"name": "V"}, items, 40.0, lift_location="offshore")
    assert [row["hook_load_te"] for row in rows] == [67.7, 312.5]
    assert [row["daf"] for row in rows] == [1.354, 1.25]
    stated = assess_lifts({"name": "V"}, items, 40.0, daf=1.3)
    assert [row["hook_load_te"] for row in stated] == [65.0, 325.0]
    with pytest.raises(ValueError, match="no factor is assumed"):
        assess_lifts({"name": "V"}, items, 40.0)


def test_lift_requirement_needs_a_factor_or_a_location():
    with pytest.raises(ValueError, match="no factor is assumed"):
        LiftRequirement(weight_te=50.0, radius_m=30.0)
    offshore = LiftRequirement(weight_te=50.0, radius_m=30.0, lift_location="offshore")
    assert offshore.daf == pytest.approx(1.35355, abs=1e-5)
    assert "Table 16-1" in offshore.daf_basis

    # A 66 t crane carries 50 t x 1.30 = 65 t, not 50 t x 1.354 = 67.7 t.
    class Curve:
        radii_m = __import__("numpy").array([20.0, 40.0])

        @staticmethod
        def capacity_at_radius(_radius):
            return 66.0

    info = {"crane_curve": Curve(), "source": "worldenergydata"}
    stated = LiftRequirement(weight_te=50.0, radius_m=30.0, daf=1.30)
    assert assess_vessel("V", info, stated).defensible
    assert not assess_vessel("V", info, offshore).defensible


def test_go_no_go_does_not_fill_in_the_factor():
    results = jumper_lift.run_jumper_analysis(jumper_lift.JumperConfig())
    with pytest.raises(ValueError, match="dynamic factor is not given"):
        go_no_go.evaluate_go_no_go("job", results, conditions={"hs_m": 0.5})
    stated = jumper_lift.run_jumper_analysis(jumper_lift.KNOWN_JUMPER_CONFIGS["gom_tieback_mf_plet"])
    assert go_no_go.evaluate_go_no_go("job", stated, conditions={"hs_m": 0.5}).criteria
