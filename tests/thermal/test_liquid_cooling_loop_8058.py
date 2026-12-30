"""Direct-to-chip liquid cooling loop screen (#8058): value-asserting cases."""

from __future__ import annotations

import datetime
import math

import numpy as np

import pytest

from digitalmodel.thermal.liquid_cooling_loop import (
    WATER_SOURCE,
    ashrae_liquid_class,
    liquid_cooling_loop_screen,
    water_properties,
)

G = 9.80665


def _colebrook(re: float, rel: float) -> float:
    """Independent Colebrook-White solve (fixed-point on 1/sqrt(f)), laminar 64/Re below 2300."""
    if re < 2300.0:
        return 64.0 / re
    x = 8.0
    for _ in range(200):
        x = -2.0 * math.log10(rel / 3.7 + 2.51 * x / re)
    return 1.0 / x**2


def _segment_dp(q_m3_s, length, d, rough, k, rho, mu):
    v = q_m3_s / (math.pi * d * d / 4.0)
    f = _colebrook(rho * v * d / mu, rough / d)
    return (f * length / d + k) * rho * v * v / 2.0


ONE_BRANCH = [[{"length_m": 12.0, "diameter_m": 0.0254, "roughness_m": 1.5e-6}]]


def test_water_rows_are_the_nist_values():
    p = water_properties(35.0)
    assert p["density_kg_m3"] == pytest.approx(994.033)
    assert p["cp_j_kgk"] == pytest.approx(4179.26)
    assert p["dynamic_viscosity_pa_s"] == pytest.approx(0.000719126)
    mid = water_properties(35.5)  # linear between the 35 and 36 degC rows
    assert mid["density_kg_m3"] == pytest.approx((994.033 + 993.685) / 2)
    with pytest.raises(ValueError):
        water_properties(61.0)
    assert "NIST" in WATER_SOURCE


def test_single_branch_matches_energy_balance_and_darcy_weisbach():
    r = liquid_cooling_loop_screen(
        it_load_kw=100.0, coolant="water", supply_temp_c=30.0, target_dt_c=10.0,
        branch_segments=ONE_BRANCH, k_factors=[4.0],
    )
    rho, cp, mu = 994.033, 4179.26, 0.000719126  # NIST row at the 35 degC mean
    m = 100e3 / (cp * 10.0)
    q = m / rho
    assert r["flow"]["mass_flow_kg_s"] == pytest.approx(m, rel=1e-9)
    assert r["flow"]["total_lpm"] == pytest.approx(q * 60000.0, rel=1e-9)
    assert r["flow"]["total_gpm"] == pytest.approx(q / 3.785411784e-3 * 60.0, rel=1e-9)
    dp = _segment_dp(q, 12.0, 0.0254, 1.5e-6, 4.0, rho, mu)
    assert r["hydraulics"]["loop_pressure_drop_kpa"] == pytest.approx(dp / 1000.0, rel=1e-6)
    assert r["temperatures"]["return_temp_c"] == pytest.approx(40.0)
    assert r["review"] == []
    assert "screening" in r["notice"].lower()


def test_two_branch_split_sums_to_total_and_shares_the_pressure_drop():
    branches = [
        [{"length_m": 10.0, "diameter_m": 0.02, "roughness_m": 1.5e-6}],
        [{"length_m": 6.0, "diameter_m": 0.02, "roughness_m": 1.5e-6},
         {"length_m": 4.0, "diameter_m": 0.015, "roughness_m": 1.5e-6}],
    ]
    r = liquid_cooling_loop_screen(
        it_load_kw=80.0, coolant="water", supply_temp_c=25.0, target_dt_c=10.0,
        branch_segments=branches, k_factors=[3.0, [1.5, 2.0]],
    )
    b = r["hydraulics"]["branches"]
    assert sum(x["flow_lpm"] for x in b) == pytest.approx(r["flow"]["total_lpm"], rel=1e-9)
    rho, mu = water_properties(30.0)["density_kg_m3"], water_properties(30.0)["dynamic_viscosity_pa_s"]
    dps = []
    for spec, ks, x in zip(branches, [[3.0], [1.5, 2.0]], b):
        q = x["flow_lpm"] / 60000.0
        dps.append(sum(_segment_dp(q, s["length_m"], s["diameter_m"], s["roughness_m"], k, rho, mu)
                       for s, k in zip(spec, ks)))
    assert dps[0] == pytest.approx(dps[1], rel=1e-3)
    assert r["hydraulics"]["loop_pressure_drop_kpa"] == pytest.approx(dps[0] / 1000.0, rel=1e-3)
    assert b[0]["flow_fraction"] > b[1]["flow_fraction"]  # the narrower branch takes less


def test_pump_operating_point_lies_on_both_curves():
    base = dict(it_load_kw=100.0, coolant="water", supply_temp_c=30.0, target_dt_c=10.0,
                branch_segments=ONE_BRANCH, k_factors=[4.0])
    need = liquid_cooling_loop_screen(**base)
    dp_need = need["hydraulics"]["loop_pressure_drop_kpa"]
    curve = [(0.0, 3.0 * dp_need), (400.0, 0.0)]
    r = liquid_cooling_loop_screen(**base, pump_curve=curve)
    op = r["pump"]
    assert op["pressure_kpa"] == pytest.approx(3.0 * dp_need * (1 - op["flow_lpm"] / 400.0), rel=1e-6)
    sys = liquid_cooling_loop_screen(**{**base, "it_load_kw": 100.0 * op["flow_lpm"] / need["flow"]["total_lpm"]})
    assert sys["hydraulics"]["loop_pressure_drop_kpa"] == pytest.approx(op["pressure_kpa"], rel=1e-6)
    assert op["meets_required_flow"] is True
    assert op["flow_margin_pct"] > 0


def test_ashrae_class_by_upper_supply_limit():
    assert ashrae_liquid_class(17.0) == "W17"
    assert ashrae_liquid_class(32.0) == "W32"
    assert ashrae_liquid_class(32.1) == "W40"
    assert ashrae_liquid_class(45.0) == "W45"
    assert ashrae_liquid_class(46.0) == "W+"


@pytest.mark.parametrize("coolant, cp", [
    # Mean 37.5 degC. Interpolate NIST water at 0.101325 MPa between 37 and 38 degC.
    (" WaTeR ", (4179.24 + 4179.28) / 2),
    # CoolProp v7.2.0 MPG.json specific_heat at 310.65 K, mass fractions 0.25 and 0.50.
    ("pg25", 3962.667913),
    ("pg50", 3597.389668),
])
def test_builtin_coolant_screen(coolant, cp):
    # Facility water determines the class independently of the 15 to 60 degC loop.
    for facility, expected in [(1, "not established"), (2, "W17")]:
        result = liquid_cooling_loop_screen(
            1, coolant, 15, 45, ONE_BRANCH, [0], facility_supply_temp_c=facility,
        )
        assert result["ashrae"]["class"] == expected
        assert result["coolant"]["name"] == coolant.strip().lower()
        assert result["coolant"]["evaluated_at_c"] == 37.5
        assert result["temperatures"]["return_temp_c"] == 60
        assert result["flow"]["mass_flow_kg_s"] == pytest.approx(1000 / (cp * 45), rel=1e-9)

    # Both means are in range. Only one endpoint is outside in each case.
    for supply, rise in [(14.99, 45), (15, 45.01)]:
        with pytest.raises(ValueError, match="15.*60"):
            liquid_cooling_loop_screen(1, coolant, supply, rise, ONE_BRANCH, [0])


def test_stated_coolant_outside_water_range():
    stated = {"density_kg_m3": 1020, "cp_j_kgk": 3900, "dynamic_viscosity_pa_s": 0.0015,
              "source": "synthetic coolant"}
    result = liquid_cooling_loop_screen(1, stated, 10, 55, ONE_BRANCH, [0])
    assert result["coolant"]["source"] == stated["source"]
    assert result["flow"]["mass_flow_kg_s"] == pytest.approx(1000 / (3900 * 55))


def test_junction_headroom_and_approach():
    r = liquid_cooling_loop_screen(
        it_load_kw=100.0, coolant="water", supply_temp_c=30.0, target_dt_c=10.0,
        branch_segments=ONE_BRANCH, k_factors=[4.0], coldplate_thermal_resistance_c_per_w=0.03,
        chip_power_w=1000.0, junction_limit_c=85.0, facility_supply_temp_c=27.0,
    )
    t = r["temperatures"]
    assert t["junction_temp_c"] == pytest.approx(40.0 + 0.03 * 1000.0)
    assert t["junction_headroom_k"] == pytest.approx(85.0 - 70.0)
    assert t["approach_temp_k"] == pytest.approx(3.0)
    assert r["ashrae"]["class"] == "W27"
    assert r["ashrae"]["temperature_basis"] == "facility_supply_temp_c"


def test_unstated_items_are_not_established():
    r = liquid_cooling_loop_screen(
        it_load_kw=50.0, coolant="water", supply_temp_c=30.0, target_dt_c=8.0,
        branch_segments=ONE_BRANCH, k_factors=[2.0],
    )
    assert r["pump"] is None
    assert r["temperatures"]["junction_temp_c"] is None
    assert r["temperatures"]["approach_temp_k"] is None
    joined = " ".join(r["not_established"])
    assert "pump" in joined and "junction" in joined and "approach" in joined


def test_unspecified_glycol_is_refused_but_stated_properties_are_used():
    with pytest.raises(ValueError, match="not established"):
        liquid_cooling_loop_screen(
            it_load_kw=50.0, coolant="glycol", supply_temp_c=30.0, target_dt_c=8.0,
            branch_segments=ONE_BRANCH, k_factors=[2.0],
        )
    stated = {"density_kg_m3": 1020.0, "cp_j_kgk": 3900.0, "dynamic_viscosity_pa_s": 0.0015,
              "source": "caller datasheet"}
    r = liquid_cooling_loop_screen(
        it_load_kw=50.0, coolant=stated, supply_temp_c=30.0, target_dt_c=8.0,
        branch_segments=ONE_BRANCH, k_factors=[2.0],
    )
    assert r["flow"]["mass_flow_kg_s"] == pytest.approx(50e3 / (3900.0 * 8.0))
    assert r["coolant"]["source"] == "caller datasheet"


@pytest.mark.parametrize("bad", [
    dict(it_load_kw=0.0), dict(target_dt_c=-1.0), dict(supply_temp_c=float("nan")),
    dict(branch_segments=[]), dict(k_factors=[1.0, 2.0]), dict(k_factors=[-1.0]),
    dict(branch_segments=[[{"length_m": 1.0, "diameter_m": 0.0, "roughness_m": 0.0}]]),
    dict(it_load_kw=True),
])
def test_bad_inputs_are_refused(bad):
    base = dict(it_load_kw=50.0, coolant="water", supply_temp_c=30.0, target_dt_c=8.0,
                branch_segments=ONE_BRANCH, k_factors=[2.0])
    with pytest.raises(ValueError):
        liquid_cooling_loop_screen(**{**base, **bad})


# Branch 0 lands on the Re 2300 laminar/turbulent friction jump: 2.11 kW, 30 degC + 10 K,
# two smooth 25 mm branches of 10 m and 20 m, K = 0 (review of the Deckhand port).
JUMP = dict(it_load_kw=2.11, coolant="water", supply_temp_c=30.0, target_dt_c=10.0,
            branch_segments=[[{"length_m": 10.0, "diameter_m": 0.025, "roughness_m": 0.0}],
                             [{"length_m": 20.0, "diameter_m": 0.025, "roughness_m": 0.0}]],
            k_factors=[0.0, 0.0])


def test_equal_drops_at_re_2300_establish_the_split():
    args = dict(JUMP, it_load_kw=2.7145141070001135, branch_segments=[JUMP["branch_segments"][0]] * 2)
    r = liquid_cooling_loop_screen(**args)
    h = r["hydraulics"]
    # 35 degC water, Re = 2300 and smooth-pipe Colebrook f = 0.047283314.
    v = 2300 * 0.000719126 / (994.033 * 0.025)
    dp = 0.047283314 * (10 / 0.025) * 994.033 * v**2 / 2000
    for branch in h["branches"]:
        assert branch["flow_lpm"] == pytest.approx(1.9602576844)
        assert branch["pressure_drop_kpa"] == pytest.approx(dp)
    assert h["split_established"] is True
    assert h["loop_pressure_drop_kpa"] == pytest.approx(dp)
    assert h["split_max_residual_kpa"] == 0
    assert any("transitional" in flag for flag in r["flags"])


def test_parallel_mixed_return_cannot_establish_chip_headroom():
    branch = [{"length_m": 1, "diameter_m": 0.006, "roughness_m": 0}]
    r = liquid_cooling_loop_screen(
        it_load_kw=1.5, coolant="water", supply_temp_c=30, target_dt_c=10,
        branch_segments=[branch, branch], k_factors=[1, 1],
        chip_power_w=1000, coldplate_thermal_resistance_c_per_w=0.03, junction_limit_c=72,
    )
    # Equal flow gives 75 W/K per branch. The chip alone implies 73.33 degC
    # at that branch outlet (30 + 1000/75 + 0.03 * 1000), above the limit.
    t = r["temperatures"]
    assert t["return_temp_c"] == 40
    assert t["junction_temp_c"] is None
    assert t["junction_headroom_k"] is None
    assert any("branch heat loads" in item for item in r["not_established"])
    assert any("junction" in flag for flag in r["flags"])


def test_split_on_the_friction_jump_is_not_established():
    r = liquid_cooling_loop_screen(**JUMP)
    h = r["hydraulics"]
    assert h["split_established"] is False
    assert h["loop_pressure_drop_kpa"] is None
    drops = [b["pressure_drop_kpa"] for b in h["branches"]]
    assert h["split_max_residual_kpa"] == pytest.approx(max(drops) - min(drops), rel=1e-9)
    assert h["split_max_residual_kpa"] > 0.01  # 0.0416 against 0.0272 kPa
    rho, mu = 994.033, 0.000719126  # NIST row at the 35 degC mean
    for spec, b in zip(JUMP["branch_segments"], h["branches"]):
        q = b["flow_lpm"] / 60000.0
        assert b["pressure_drop_kpa"] == pytest.approx(
            _segment_dp(q, spec[0]["length_m"], 0.025, 0.0, 0.0, rho, mu) / 1000.0, rel=1e-6)
    # branch 1 laminar: Hagen-Poiseuille 32 mu L V / D^2
    v1 = h["branches"][1]["flow_lpm"] / 60000.0 / (math.pi * 0.025**2 / 4)
    assert drops[1] == pytest.approx(32 * mu * 20.0 * v1 / 0.025**2 / 1000.0, rel=1e-9)
    assert any("parallel split" in x for x in r["not_established"])
    assert any("parallel split" in x for x in r["flags"])
    assert sum(b["flow_lpm"] for b in h["branches"]) == pytest.approx(r["flow"]["total_lpm"], rel=1e-9)


@pytest.mark.parametrize("load_kw", [1.0, 2.0, 8.0, 80.0])
def test_split_off_the_jump_is_established(load_kw):
    # 1 and 2 kW: both branches laminar (Re 1130, 2259); 8 and 80 kW: both Re > 4000.
    r = liquid_cooling_loop_screen(**{**JUMP, "it_load_kw": load_kw})
    h = r["hydraulics"]
    res = [s["reynolds"] for b in h["branches"] for s in b["segments"]]
    assert all(x < 2300.0 for x in res) or all(x >= 4000.0 for x in res)
    assert h["split_established"] is True
    drops = [b["pressure_drop_kpa"] for b in h["branches"]]
    assert all(d == pytest.approx(h["loop_pressure_drop_kpa"], rel=1e-6) for d in drops)
    assert h["split_max_residual_kpa"] <= 1e-6 * h["loop_pressure_drop_kpa"]
    assert not any("parallel split" in x for x in r["not_established"])


def test_single_branch_split_is_established():
    h = liquid_cooling_loop_screen(it_load_kw=100.0, coolant="water", supply_temp_c=30.0,
                                   target_dt_c=10.0, branch_segments=ONE_BRANCH,
                                   k_factors=[4.0])["hydraulics"]
    assert h["split_established"] is True
    assert h["split_max_residual_kpa"] == 0.0


def test_numpy_scalars_and_zero_d_arrays_are_accepted():
    base = dict(it_load_kw=50.0, coolant="water", supply_temp_c=30.0, target_dt_c=8.0,
                branch_segments=ONE_BRANCH, k_factors=[2.0])
    ref = liquid_cooling_loop_screen(**base)
    r = liquid_cooling_loop_screen(**{**base, "it_load_kw": np.int32(50),
                                      "target_dt_c": np.array(8.0), "k_factors": [np.float32(2.0)]})
    assert r["flow"]["total_lpm"] == pytest.approx(ref["flow"]["total_lpm"], rel=1e-12)


@pytest.mark.parametrize("value", [np.bool_(True), np.ma.masked, None, float("nan"), float("inf"),
                                   1j, datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1),
                                   "50"])
@pytest.mark.parametrize("field", ["it_load_kw", "supply_temp_c", "target_dt_c", "k_factors",
                                   "coldplate_thermal_resistance_c_per_w", "chip_power_w",
                                   "junction_limit_c", "facility_supply_temp_c"])
def test_unusual_values_are_refused_for_every_input(field, value):
    if value is None and field not in ("it_load_kw", "supply_temp_c", "target_dt_c", "k_factors"):
        pytest.skip("None is the documented 'not given' default of an optional input")
    base = dict(it_load_kw=50.0, coolant="water", supply_temp_c=30.0, target_dt_c=8.0,
                branch_segments=ONE_BRANCH, k_factors=[2.0], coldplate_thermal_resistance_c_per_w=0.03,
                chip_power_w=500.0, junction_limit_c=85.0, facility_supply_temp_c=25.0)
    with pytest.raises(ValueError):
        liquid_cooling_loop_screen(**{**base, field: [value] if field == "k_factors" else value})


def test_residual_exactly_on_the_tolerance_counts_as_established(monkeypatch):
    import digitalmodel.thermal.liquid_cooling_loop as mod

    h = liquid_cooling_loop_screen(**JUMP)["hydraulics"]
    dp_kpa = min(b["pressure_drop_kpa"] for b in h["branches"])  # the shared drop found
    monkeypatch.setattr(mod, "SPLIT_REL_TOL", h["split_max_residual_kpa"] / dp_kpa)
    assert liquid_cooling_loop_screen(**JUMP)["hydraulics"]["split_established"] is True
    monkeypatch.setattr(mod, "SPLIT_REL_TOL", 0.999 * h["split_max_residual_kpa"] / dp_kpa)
    assert liquid_cooling_loop_screen(**JUMP)["hydraulics"]["split_established"] is False
