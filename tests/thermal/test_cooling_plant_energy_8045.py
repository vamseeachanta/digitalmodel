"""Annual cooling-plant energy and water screen (#8045).

Every expected value below is a hand check written out from the formulas in
``digitalmodel.thermal.cooling_plant_energy``; the latent heats are the NIST
WebBook SRD 69 saturation rows for water (vapour minus liquid enthalpy).
The weather bins are a synthetic hand-check set, not a site record.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.thermal.cooling_plant_energy import (
    cooling_plant_annual_energy,
    latent_heat_kj_per_kg,
    weather_from_epw,
    wet_bulb_stull_c,
)

BASE = dict(
    it_load_kw=1000.0,
    rated_cop=6.0,
    rated_chw_supply_c=18.0,
    rated_condenser_entering_c=30.0,
    chw_supply_c=18.0,
    chw_return_c=28.0,
    evaporator_approach_k=2.0,
    condensing_approach_k=2.0,
    min_condenser_entering_c=20.0,
    auxiliary_kw_per_kw=0.05,
    installed_mechanical_capacity_kw=1200.0,
)
TOWER = dict(
    tower_approach_k=4.0,
    tower_range_k=5.0,
    cycles_of_concentration=4.0,
    drift_fraction=0.0001,
)
# (dry bulb degC, wet bulb degC, hours)
BINS = [(35.0, 24.0, 1000.0), (5.0, 2.0, 2000.0), (22.0, 14.0, 1000.0)]


def _hfg(t_c: float) -> float:
    rows = {25.0: 2546.51 - 104.829, 30.0: 2555.55 - 125.734}
    return rows[25.0] + (t_c - 25.0) / 5.0 * (rows[30.0] - rows[25.0])


def test_water_side_economizer_energy_hand_check():
    r = cooling_plant_annual_energy(
        BINS, plant="water_cooled_economizer", economizer_approach_k=2.0, **BASE, **TOWER
    )
    # Bin A: CW 28 degC, Tc 30 degC, Te 16 degC: COP = 6 x 16/14; no free cooling.
    # Bin B: free-cooling water 8 degC <= 18 degC supply: full free cooling.
    # Bin C: free-cooling water 20 degC: fraction (28-20)/10 = 0.8; CW floor 20 degC,
    #        Tc 22 degC: COP = 6 x 16/6 = 16, chiller load 200 kW -> 12.5 kW.
    chiller_mwh = 1000.0 / (6.0 * 16.0 / 14.0) * 1000.0 / 1000.0 + 12.5 * 1000.0 / 1000.0
    aux_mwh = 0.05 * 1000.0 * 4000.0 / 1000.0
    assert r["chiller_energy_mwh"] == pytest.approx(chiller_mwh, rel=1e-9)
    assert r["auxiliary_energy_mwh"] == pytest.approx(aux_mwh, rel=1e-9)
    assert r["cooling_energy_mwh"] == pytest.approx(358.3333333, rel=1e-8)
    assert r["it_energy_mwh"] == pytest.approx(4000.0)
    assert r["partial_pue_cooling"] == pytest.approx(1.0 + 358.3333333 / 4000.0, rel=1e-8)
    assert r["free_cooling_hours"] == pytest.approx(2000.0)
    assert r["partial_free_cooling_hours"] == pytest.approx(1000.0)
    assert r["peak_mechanical_load_kw"] == pytest.approx(1000.0)
    assert r["capacity_ok"] is True
    assert r["capacity_margin_kw"] == pytest.approx(200.0)
    assert any("4000" in w for w in r["warnings"])  # not a full year of hours


def test_tower_water_single_bin_hand_check():
    r = cooling_plant_annual_energy(
        [(35.0, 24.0, 1000.0)], plant="water_cooled", **BASE, **TOWER
    )
    w_chiller = 1000.0 / (6.0 * 16.0 / 14.0)  # 145.833 kW
    q_rej = 1000.0 + w_chiller  # kW
    evap_kg = q_rej * 3600.0 * 1000.0 / _hfg(28.0)  # tower water 24 + 4 = 28 degC
    circ_kg = q_rej * 3600.0 * 1000.0 / (4.18008 * 5.0)
    drift_kg = 0.0001 * circ_kg
    blow_kg = evap_kg / 3.0 - drift_kg
    makeup_kg = evap_kg + drift_kg + blow_kg
    assert r["evaporation_m3"] == pytest.approx(evap_kg / 998.162, rel=1e-6)
    assert r["drift_m3"] == pytest.approx(drift_kg / 998.162, rel=1e-6)
    assert r["blowdown_m3"] == pytest.approx(blow_kg / 998.162, rel=1e-6)
    assert r["water_m3"] == pytest.approx(makeup_kg / 998.162, rel=1e-6)
    # WUE: litres of site water per kWh of IT energy (1 000 000 kWh here).
    assert r["wue_l_per_kwh"] == pytest.approx(makeup_kg / 998.162 * 1000.0 / 1.0e6, rel=1e-6)
    assert r["water_m3"] == pytest.approx(2263.29, rel=1e-5)


def test_air_cooled_uses_dry_bulb_and_no_water():
    r = cooling_plant_annual_energy([(35.0, 24.0, 10.0)], plant="air_cooled", **BASE)
    # Tc = 35 + 2 = 37 degC, rated Tc = 32 degC: COP = 6 x (289.15/21)/(289.15/16) = 6 x 16/21.
    assert r["chiller_energy_mwh"] == pytest.approx(1000.0 / (6.0 * 16.0 / 21.0) * 10.0 / 1000.0)
    assert r["water_m3"] == 0.0
    assert r["wue_l_per_kwh"] == 0.0
    assert r["free_cooling_hours"] == 0.0


def test_dry_cooler_economizer_uses_dry_bulb():
    r = cooling_plant_annual_energy(
        [(10.0, 9.0, 1.0)], plant="air_cooled_economizer", economizer_approach_k=6.0, **BASE
    )
    assert r["free_cooling_hours"] == 1.0  # 10 + 6 = 16 degC <= 18 degC supply
    assert r["chiller_energy_mwh"] == 0.0


def test_capacity_short_is_flagged():
    kw = dict(BASE, installed_mechanical_capacity_kw=900.0)
    r = cooling_plant_annual_energy([(35.0, 24.0, 1.0)], plant="water_cooled", **kw, **TOWER)
    assert r["capacity_ok"] is False
    assert r["capacity_margin_kw"] == pytest.approx(-100.0)


def test_latent_heat_nist_rows():
    assert latent_heat_kj_per_kg(30.0) == pytest.approx(2429.816, abs=1e-3)
    assert latent_heat_kj_per_kg(27.5) == pytest.approx((2441.681 + 2429.816) / 2.0, abs=1e-3)


def test_stull_wet_bulb_published_example():
    # Stull (2011), J. Appl. Meteor. Climatol. 50, 2267: 20 degC, 50 % RH -> 13.7 degC.
    assert wet_bulb_stull_c(20.0, 50.0) == pytest.approx(13.7, abs=0.01)


def test_epw_reader_two_rows():
    header = "\n".join(f"HEADER{i}" for i in range(8))
    rows = [
        "1999,1,1,1,60,flags,20.0,10.0,50,101325",
        "1999,1,1,2,60,flags,30.0,15.0,40,101325",
    ]
    out = weather_from_epw(header + "\n" + "\n".join(rows) + "\n")
    assert len(out) == 2
    assert out[0][0] == 20.0 and out[0][2] == 1.0
    assert out[0][1] == pytest.approx(13.7, abs=0.01)
    assert out[1][1] == pytest.approx(wet_bulb_stull_c(30.0, 40.0))


@pytest.mark.parametrize(
    "bad",
    [
        dict(plant="geothermal"),
        dict(it_load_kw=True),
        dict(it_load_kw=float("nan")),
        dict(chw_return_c=17.0),
        dict(rated_cop=0.0),
        dict(plant="water_cooled_economizer"),  # economizer approach missing
        dict(cycles_of_concentration=1.0),
    ],
)
def test_bad_inputs_refused(bad):
    kw = dict(BASE, plant="water_cooled", **TOWER)
    kw.update(bad)
    with pytest.raises((TypeError, ValueError)):
        cooling_plant_annual_energy(BINS, **kw)


def test_water_cooled_without_tower_inputs_refused():
    with pytest.raises(ValueError, match="tower"):
        cooling_plant_annual_energy(BINS, plant="water_cooled", **BASE)


def test_result_is_json_shaped():
    import json

    r = cooling_plant_annual_energy(BINS, plant="water_cooled", **BASE, **TOWER)
    json.dumps(r)
    assert r["method_references"]
    assert math.isfinite(r["partial_pue_cooling"])


def test_epw_wet_bulb_never_above_dry_bulb():
    # Stull fit gives -19.65 degC at -20 degC, 20 % RH and 45.01 degC at 45 degC,
    # 99 % RH; a wet bulb cannot exceed the dry bulb, so the reader caps it there.
    header = "\n".join(f"HEADER{i}" for i in range(8))
    rows = ["1999,1,1,1,60,f,-20.0,-30.0,20,101325", "1999,1,1,2,60,f,45.0,44.0,99,101325"]
    out = weather_from_epw(header + "\n" + "\n".join(rows) + "\n")
    assert [wb for _, wb, _ in out] == [-20.0, 45.0]
    r = cooling_plant_annual_energy(out, plant="air_cooled", **BASE)
    assert r["hours"] == 2.0
