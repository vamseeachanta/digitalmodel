"""Value-asserting tests for the cooling plant annual energy and water screen (#8045).

Every expected value is re-derived in the test from the closed-form relations
named in the module docstring, with the inputs written out. The weather bins
are synthetic, hand-checkable cases, not site data.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.power.datacenter import cooling_plant_annual
from digitalmodel.power.datacenter.cooling_plant_annual import (
    PLANTS,
    bin_hourly_weather,
    compare_cooling_plants,
    cooling_plant_annual_energy,
)

K0 = 273.15

# Synthetic inputs (assumed, for the hand check only).
BASE = dict(
    it_load_kw=1000.0,
    chw_supply_c=15.0,
    chw_return_c=25.0,
    evaporator_approach_k=5.0,
    air_cooled_condenser_approach_k=15.0,
    water_cooled_condenser_approach_k=2.0,
    tower_approach_k=4.0,
    condenser_water_range_k=5.0,
    economizer_approach_k=2.0,
    minimum_lift_k=15.0,
    carnot_efficiency=0.5,
    chw_pump_kw_per_kw=0.02,
    heat_rejection_kw_per_kw=0.03,
    installed_cooling_capacity_kw=1200.0,
    cycles_of_concentration=4.0,
    drift_fraction=0.0005,
    latent_heat_kj_per_kg=2450.0,
    water_specific_heat_kj_per_kgk=4.18,
    water_density_kg_per_m3=1000.0,
)

HOT = [{"hours": 1000.0, "dry_bulb_c": 30.0, "wet_bulb_c": 20.0}]


def run(plant, bins, **over):
    kw = dict(BASE)
    kw.update(over)
    return cooling_plant_annual_energy(weather_bins=bins, plant=plant, **kw)


def test_air_cooled_single_bin_matches_hand_calculation():
    r = run("air_cooled", HOT)
    t_evap = 15.0 - 5.0 + K0
    lift = (30.0 + 15.0) - (15.0 - 5.0)  # 35 K
    cop = 0.5 * t_evap / lift
    w = 1000.0 / cop
    q_rej = 1000.0 + w
    aux = 0.02 * 1000.0 + 0.03 * q_rej
    assert r["compressor_energy_mwh"] == pytest.approx(w * 1000.0 / 1000.0, rel=1e-12)
    assert r["annual_cooling_energy_mwh"] == pytest.approx((w + aux) * 1.0, rel=1e-12)
    assert r["annual_it_energy_mwh"] == pytest.approx(1000.0)
    assert r["partial_pue_cooling"] == pytest.approx(
        (1000.0 + w + aux) / 1000.0, rel=1e-12
    )
    # Air-cooled chillers without an evaporative stage use no site water.
    assert r["annual_water_m3"] == 0.0
    assert r["wue_l_per_kwh"] == 0.0
    assert r["full_free_cooling_hours"] == 0.0
    assert r["peak"]["cop"] == pytest.approx(cop, rel=1e-12)


def test_water_cooled_single_bin_energy_and_tower_water():
    r = run("water_cooled", HOT)
    t_cond = (
        20.0 + 4.0 + 5.0 + 2.0
    )  # wet bulb + tower approach + range + condenser approach
    lift = t_cond - 10.0
    cop = 0.5 * (10.0 + K0) / lift
    w = 1000.0 / cop
    q_rej = 1000.0 + w
    evap_kg = q_rej * 3600.0 / 2450.0 * 1000.0
    circ_kg = q_rej * 3600.0 / (4.18 * 5.0) * 1000.0
    drift_kg = 0.0005 * circ_kg
    blow_kg = evap_kg / (4.0 - 1.0) - drift_kg
    make_up_m3 = (evap_kg + drift_kg + blow_kg) / 1000.0
    assert r["evaporation_m3"] == pytest.approx(evap_kg / 1000.0, rel=1e-12)
    assert r["drift_m3"] == pytest.approx(drift_kg / 1000.0, rel=1e-12)
    assert r["blowdown_m3"] == pytest.approx(blow_kg / 1000.0, rel=1e-12)
    assert r["annual_water_m3"] == pytest.approx(make_up_m3, rel=1e-12)
    # Make-up = E C / (C - 1), independent of drift.
    assert r["annual_water_m3"] == pytest.approx(
        evap_kg / 1000.0 * 4.0 / 3.0, rel=1e-12
    )
    assert r["wue_l_per_kwh"] == pytest.approx(make_up_m3 * 1000.0 / 1.0e6, rel=1e-12)


def test_minimum_lift_floor_bounds_cop_in_cold_weather():
    cold = [{"hours": 100.0, "dry_bulb_c": -20.0, "wet_bulb_c": -21.0}]
    r = run("air_cooled", cold)
    cop = 0.5 * (10.0 + K0) / 15.0
    assert r["peak"]["cop"] == pytest.approx(cop, rel=1e-12)


def test_waterside_economizer_full_and_partial_free_cooling():
    bins = [
        {
            "hours": 3000.0,
            "dry_bulb_c": 5.0,
            "wet_bulb_c": 2.0,
        },  # 2+4+2 = 8 C <= 15 C supply: full
        {
            "hours": 2000.0,
            "dry_bulb_c": 18.0,
            "wet_bulb_c": 15.0,
        },  # 21 C: (25-21)/10 = 0.4 free
        {
            "hours": 3760.0,
            "dry_bulb_c": 30.0,
            "wet_bulb_c": 20.0,
        },  # 26 C >= 25 C return: none
    ]
    r = run("water_cooled_economizer", bins)
    assert r["full_free_cooling_hours"] == 3000.0
    assert r["partial_free_cooling_hours"] == 2000.0
    assert r["total_hours"] == 8760.0

    def cop_wc(wb):
        lift = max(wb + 4.0 + 5.0 + 2.0 - 10.0, 15.0)
        return 0.5 * (10.0 + K0) / lift

    w_partial = 0.6 * 1000.0 / cop_wc(15.0)
    w_none = 1000.0 / cop_wc(20.0)
    comp_mwh = (w_partial * 2000.0 + w_none * 3760.0) / 1000.0
    assert r["compressor_energy_mwh"] == pytest.approx(comp_mwh, rel=1e-12)
    aux_mwh = (
        3000.0 * (20.0 + 0.03 * 1000.0)
        + 2000.0 * (20.0 + 0.03 * (1000.0 + w_partial))
        + 3760.0 * (20.0 + 0.03 * (1000.0 + w_none))
    ) / 1000.0
    assert r["annual_cooling_energy_mwh"] == pytest.approx(
        comp_mwh + aux_mwh, rel=1e-12
    )


def test_dry_cooler_economizer_uses_dry_bulb_and_no_water():
    bins = [
        {"hours": 500.0, "dry_bulb_c": 10.0, "wet_bulb_c": 5.0}
    ]  # 10+2 = 12 C <= 15 C
    r = run("air_cooled_economizer", bins)
    assert r["full_free_cooling_hours"] == 500.0
    assert r["compressor_energy_mwh"] == 0.0
    assert r["annual_water_m3"] == 0.0
    assert r["annual_cooling_energy_mwh"] == pytest.approx(
        500.0 * (20.0 + 30.0) / 1000.0
    )


def test_capacity_check_and_peak_bin():
    bins = HOT + [{"hours": 10.0, "dry_bulb_c": 40.0, "wet_bulb_c": 26.0}]
    r = run("air_cooled", bins, installed_cooling_capacity_kw=900.0)
    assert r["capacity_check"]["required_kw"] == 1000.0
    assert r["capacity_check"]["margin_kw"] == pytest.approx(-100.0)
    assert r["capacity_check"]["passes"] is False
    assert r["peak"]["dry_bulb_c"] == 40.0
    assert any("capacity" in w for w in r["warnings"])


def test_economizer_ranks_below_mechanical_plant_in_energy():
    bins = [
        {"hours": 4380.0, "dry_bulb_c": 5.0, "wet_bulb_c": 2.0},
        {"hours": 4380.0, "dry_bulb_c": 30.0, "wet_bulb_c": 20.0},
    ]
    out = compare_cooling_plants(weather_bins=bins, **BASE)
    assert set(out) == set(PLANTS)
    e = {p: out[p]["annual_cooling_energy_mwh"] for p in PLANTS}
    assert e["water_cooled_economizer"] < e["water_cooled"] < e["air_cooled"]
    assert e["air_cooled_economizer"] < e["air_cooled"]
    assert out["air_cooled"]["annual_water_m3"] == 0.0
    assert out["water_cooled"]["annual_water_m3"] > 0.0


def test_binning_hourly_weather_keeps_hours_and_mean_wet_bulb():
    db = [0.4, 0.9, 1.6, 2.2, 2.4]
    wb = [-1.0, 0.0, 1.0, 1.5, 2.3]
    bins = bin_hourly_weather(db, wb, bin_width_k=2.0)
    assert sum(b["hours"] for b in bins) == 5.0
    first = bins[0]
    assert first["dry_bulb_c"] == pytest.approx((0.4 + 0.9 + 1.6) / 3.0)
    assert first["hours"] == 3.0
    assert first["wet_bulb_c"] == pytest.approx(0.0)
    assert bins[1]["wet_bulb_c"] == pytest.approx(1.9)


@pytest.mark.parametrize(
    "over, match",
    [
        ({"chw_return_c": 15.0}, "chw_return_c"),
        ({"cycles_of_concentration": 1.0}, "cycles_of_concentration"),
        ({"carnot_efficiency": 1.2}, "carnot_efficiency"),
        ({"it_load_kw": math.nan}, "it_load_kw"),
        ({"plant": "absorption"}, "plant"),
    ],
)
def test_rejects_invalid_inputs(over, match):
    plant = over.pop("plant", "water_cooled")
    with pytest.raises(ValueError, match=match):
        run(plant, HOT, **over)


def test_rejects_wet_bulb_above_dry_bulb_and_too_many_hours():
    with pytest.raises(ValueError, match="wet_bulb_c"):
        run("water_cooled", [{"hours": 1.0, "dry_bulb_c": 10.0, "wet_bulb_c": 11.0}])
    with pytest.raises(ValueError, match="hours"):
        run("water_cooled", [{"hours": 9000.0, "dry_bulb_c": 10.0, "wet_bulb_c": 5.0}])


def test_partial_year_warns_and_reports_not_established():
    r = run("water_cooled", HOT)
    assert any("8760" in w for w in r["warnings"])
    assert any("90.4" in n for n in r["not_established"])
    assert r["method_references"]


def test_binned_weather_keeps_wet_bulb_at_or_below_dry_bulb():
    # A humid record near the top of its bin: the bin mid-point (1.0 C) would
    # sit below the wet bulb (1.8 C); the bin reports the mean dry bulb instead.
    bins = bin_hourly_weather([1.9], [1.8], bin_width_k=2.0)
    assert bins == [{"hours": 1.0, "dry_bulb_c": 1.9, "wet_bulb_c": 1.8}]
    r = run("water_cooled", bins)
    assert r["total_hours"] == 1.0


def test_zero_hour_bins_do_not_set_the_peak():
    bins = HOT + [{"hours": 0.0, "dry_bulb_c": 45.0, "wet_bulb_c": 28.0}]
    r = run("air_cooled", bins)
    assert r["peak"]["dry_bulb_c"] == 30.0
    assert r["peak"] == run("air_cooled", HOT)["peak"]


def test_decimal_bin_edges_keep_water_economizer_loads_separate():
    bins = bin_hourly_weather([18.1, 18.2], [8, 18], 0.1)
    r = run("water_cooled_economizer", bins)
    # Wet bulbs give 100% and 10% free cooling. The remaining 900 kW
    # uses COP = 141.575 / 19 with 3% extra heat rejection power.
    expected_kwh = 2 * 50 + 1.03 * 900 * 19 / 141.575
    assert 1000 * r["annual_cooling_energy_mwh"] == pytest.approx(expected_kwh)
    assert [b["hours"] for b in bins] == [1, 1]


@pytest.mark.parametrize("dry, approach, full", [(13.3, 1.8, 100), (22.7, 2.4, 0)])
def test_economizer_decimal_cutoffs(dry, approach, full):
    bins = [{"hours": 100, "dry_bulb_c": dry, "wet_bulb_c": 10}]
    r = run(
        "air_cooled_economizer",
        bins,
        chw_supply_c=15.1,
        chw_return_c=25.1,
        economizer_approach_k=approach,
    )
    assert r["partial_free_cooling_hours"] == 0
    assert r["full_free_cooling_hours"] == full
    assert r["peak"]["economizer_fraction"] == full / 100


@pytest.mark.parametrize("dry, approach, full", [(13.3, 1.7, 3), (22.9, 2.1, 0)])
def test_mean_temperature_at_economizer_cutoffs(dry, approach, full):
    # Only the 20 C hour lies between supply and return after approach.
    bins = bin_hourly_weather([20] + [dry] * 3, [10] * 4, 2)
    r = run("air_cooled_economizer", bins, economizer_approach_k=approach)
    assert r["partial_free_cooling_hours"] == 1
    assert r["full_free_cooling_hours"] == full


def test_tower_evaporation_assumes_zero_sensible_heat():
    r = run("water_cooled", [{"hours": 1, "dry_bulb_c": 40, "wet_bulb_c": 20}])
    # Hot air can add sensible heat to the 24-29 C tower water.
    rate = r["evaporation_m3"] * 1000 / 3600
    assert rate == pytest.approx(1148.33 / 2450, rel=1e-5)
    for text in (cooling_plant_annual.__doc__, " ".join(r["warnings"])):
        assert "zero sensible heat transfer" in text
        assert "upper bound" not in text
