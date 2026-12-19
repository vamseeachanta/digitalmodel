"""Each tool against independent values, and what each tool refuses."""

from __future__ import annotations

import math

import pytest


def _result(call, name, arguments):
    ((is_error, payload),) = call((name, arguments))
    assert not is_error, payload
    return payload


def _refusal(call, name, arguments):
    ((is_error, payload),) = call((name, arguments))
    assert is_error, payload
    assert payload.startswith("Input refused. ")
    return payload


# --- 1. S-N fatigue life -----------------------------------------------------


def test_fatigue_matches_hand_calculation(call, valid_calls):
    """Class F in air, Table 2-1: log10 a = 11.855, m = 3, 90 MPa, 1e4 cycles/year."""
    payload = _result(call, "sn_fatigue_life", valid_calls["sn_fatigue_life"])
    allowable = 10**11.855 / 90.0**3
    result = payload["result"]
    assert result["bins"][0]["allowable_cycles"] == pytest.approx(allowable, rel=1e-9)
    assert result["miner_damage_over_design_life"] == pytest.approx(
        25 * 1e4 / allowable, rel=1e-9
    )
    assert result["fatigue_life_years"] == pytest.approx(allowable / 1e4, rel=1e-9)
    assert result["pass_fail"] == "PASS"
    assert result["sn_curve"]["log10_a1"] == 11.855
    assert result["sn_curve"]["slope_change_cycles"] == 1e7
    assert "DNV-RP-C203 (2011) Table 2-1 (S-N curve)" in payload["method"]["references"]


def test_fatigue_uses_2011_class_c_thickness_basis(call, valid_calls):
    arguments = valid_calls["sn_fatigue_life"] | {
        "detail_class": "C",
        "thickness_mm": 100,
        "design_life_years": 1,
        "stress_histogram": [{"stress_range_mpa": 100, "cycles": 2_500_000}],
    }
    payload = _result(call, "sn_fatigue_life", arguments)
    result = payload["result"]
    assert result["miner_damage_over_design_life"] == pytest.approx(1.194, abs=0.0005)
    assert result["pass_fail"] == "FAIL"
    assert result["sn_curve"]["thickness_exponent_k"] == 0.15
    curve, thickness = payload["method"]["references"]
    assert "DNV-RP-C203 (2011) Table 2-1" in curve
    assert "DNV-RP-C203 (2011) Eq. (2.4.3)" in thickness


def test_fatigue_refuses_governing_b1_cap(call, valid_calls):
    arguments = valid_calls["sn_fatigue_life"] | {
        "detail_class": "C",
        "design_life_years": 1,
        "stress_histogram": [{"stress_range_mpa": 500, "cycles": 25_000}],
    }
    assert "B1" in _refusal(call, "sn_fatigue_life", arguments)


def test_fatigue_refuses_b1_cap_between_1e5_and_class_c_crossover(call, valid_calls):
    """Class C in air crosses B1 at 335 MPa, about 1.04e5 cycles."""
    arguments = valid_calls["sn_fatigue_life"] | {
        "detail_class": "C",
        "design_life_years": 1,
        "stress_histogram": [{"stress_range_mpa": 338.0, "cycles": 1_000}],
    }
    assert 10 ** (15.117 - 4 * math.log10(338.0)) >= 1e5
    assert "B1" in _refusal(call, "sn_fatigue_life", arguments)
    arguments["stress_histogram"] = [{"stress_range_mpa": 334.0, "cycles": 1_000}]
    _result(call, "sn_fatigue_life", arguments)


def test_fatigue_empty_bin_does_not_trigger_low_cycle_check(call, valid_calls):
    arguments = valid_calls["sn_fatigue_life"]
    baseline = _result(call, "sn_fatigue_life", arguments)
    arguments["stress_histogram"].append({"stress_range_mpa": 500, "cycles": 0})
    payload = _result(call, "sn_fatigue_life", arguments)
    for key in ("miner_damage_over_design_life", "fatigue_life_years", "pass_fail"):
        assert payload["result"][key] == baseline["result"][key]
    assert payload["warnings"] == baseline["warnings"]


def test_fatigue_thickness_seawater_and_damage_limit(call, valid_calls):
    """40 mm class F with CP: S (40/25)^0.25, log10 a = 11.455; damage limit 0.1."""
    arguments = valid_calls["sn_fatigue_life"] | {
        "environment": "seawater_cp",
        "thickness_mm": 40.0,
        "allowable_damage": 0.1,
    }
    result = _result(call, "sn_fatigue_life", arguments)["result"]
    allowable = 10**11.455 / (90.0 * (40 / 25) ** 0.25) ** 3
    damage = 25 * 1e4 / allowable
    assert result["miner_damage_over_design_life"] == pytest.approx(damage, rel=1e-9)
    assert result["fatigue_life_years"] == pytest.approx(25 * 0.1 / damage, rel=1e-9)
    assert result["pass_fail"] == "FAIL"


def test_fatigue_free_corrosion_reports_a_single_slope(call, valid_calls):
    arguments = valid_calls["sn_fatigue_life"] | {"environment": "free_corrosion"}
    payload = _result(call, "sn_fatigue_life", arguments)
    curve = payload["result"]["sn_curve"]
    assert (curve["m1"], curve["log10_a1"], curve["m2"]) == (3.0, 11.378, None)
    assert payload["result"]["bins"][0]["allowable_cycles"] == pytest.approx(
        10**11.378 / 90.0**3, rel=1e-9
    )


def test_fatigue_low_cycle_is_refused_or_flagged(call, valid_calls):
    arguments = valid_calls["sn_fatigue_life"]
    # Class F in air: N = 10^11.855 / S^3 is 5.7e3 at 500 MPa and 2.65e4 at 300 MPa.
    arguments["stress_histogram"] = [{"stress_range_mpa": 500.0, "cycles": 1}]
    assert "low-cycle" in _refusal(call, "sn_fatigue_life", arguments)
    arguments["stress_histogram"] = [{"stress_range_mpa": 300.0, "cycles": 1}]
    (warning,) = _result(call, "sn_fatigue_life", arguments)["warnings"]
    assert "low-cycle cap" in warning


@pytest.mark.parametrize(
    "change",
    [
        {"detail_class": "T"},
        {"environment": "sour"},
        {"thickness_mm": 201},
        {"thickness_mm": "25"},
        {"allowable_damage": 1.5},
        {"design_life_years": True},
        {"stress_histogram": []},
        {"stress_histogram": [{"stress_range_mpa": 90, "cycles": 0}]},
        {"stress_histogram": [{"stress_range_mpa": -1, "cycles": 10}]},
        {"stress_histogram": [{"stress_range_mpa": 50, "cycles": 1}] * 201},
    ],
)
def test_fatigue_refuses(call, valid_calls, change):
    _refusal(call, "sn_fatigue_life", valid_calls["sn_fatigue_life"] | change)


# --- 2. Weather window -------------------------------------------------------


def test_weather_window_counts_by_hand(call, valid_calls):
    """Limit 1.5 m, 3 h steps: windows of 6 h and 12 h; 6 of 8 points are calm.

    Only the 12 h window is long enough for the 12 h operation, so 4 of 8 points
    are workable.
    """
    arguments = valid_calls["weather_window"]
    result = _result(call, "weather_window", arguments)["result"]
    assert result["pass_fail"] == "PASS"
    assert result["record_hours"] == 24
    assert result["workability_pct"] == 50
    assert result["calm_hours_pct"] == 75
    assert result["number_of_windows"] == 2
    assert result["number_of_windows_long_enough"] == 1
    assert result["longest_window_hours"] == 12
    assert result["mean_window_hours"] == 9


def test_weather_window_does_not_cite_lifting_and_lowering_guidelines(call, valid_calls):
    payload = _result(call, "weather_window", valid_calls["weather_window"])
    references = payload["method"]["references"]
    assert references
    assert not any("0027/ND" in reference for reference in references)


def test_weather_window_fails_on_duration_and_on_workability(call, valid_calls):
    arguments = valid_calls["weather_window"]
    too_long = arguments | {"required_duration_hours": 12.5}
    too_rare = arguments | {"required_workability_pct": 80}
    result = _result(call, "weather_window", too_long)["result"]
    assert (result["pass_fail"], result["operation_fits_a_window"]) == ("FAIL", False)
    result = _result(call, "weather_window", too_rare)["result"]
    assert (result["pass_fail"], result["operation_fits_a_window"]) == ("FAIL", True)


def test_weather_window_takes_300_points_and_refuses_301(call, valid_calls):
    arguments = valid_calls["weather_window"]
    arguments["hs_series_m"] = [1.0] * 300
    result = _result(call, "weather_window", arguments)["result"]
    assert result["longest_window_hours"] == 900
    arguments["hs_series_m"] = [1.0] * 301
    assert "at most 300" in _refusal(call, "weather_window", arguments)


@pytest.mark.parametrize(
    "change",
    [
        {"hs_series_m": [1.0, -0.1]},
        {"hs_series_m": [1.0, None]},
        {"hs_series_m": [1.0, math.nan]},
        {"hs_series_m": [1.0, 31.0]},
        {"time_step_hours": 0.25},
        {"hs_limit_m": 0},
        {"required_duration_hours": 25},
    ],
)
def test_weather_window_refuses(call, valid_calls, change):
    _refusal(call, "weather_window", valid_calls["weather_window"] | change)


# --- 3. Cathodic protection anode design -------------------------------------


def test_anode_design_reproduces_the_repository_hand_case(call, valid_calls):
    """8000 m2 bare, 100/200/130 mA/m2, 25 years, 200 kg anodes.

    Same case as ``test_full_b401_loop_reproduces_review_a2`` in
    tests/cathodic_protection/test_anode_sizing.py.
    """
    name = "cathodic_protection_anode_design"
    result = _result(call, name, valid_calls[name])["result"]
    assert result["current_demand_a"] == {"initial": 1600, "mean": 800, "final": 1040}
    mass = 800 * 25 * 8760 / (0.9 * 2000)
    assert result["required_total_net_anode_mass_kg"] == pytest.approx(mass, abs=0.01)
    resistance = 0.30 / (2 * math.pi * 2.0) * (math.log(4 * 2.0 / 0.1076) - 1)
    assert result["one_anode"]["initial_resistance_ohm"] == pytest.approx(
        resistance, abs=1e-6
    )
    # Final: DNV-RP-B401 (2010) 7.9.4, L_f = 0.9 L, cylinder of the remaining alloy.
    final_length = 0.9 * 2.0
    final_radius = math.sqrt(0.1 * 200 / (math.pi * final_length * 2750))
    final_resistance = 0.30 / (2 * math.pi * final_length) * (
        math.log(4 * final_length / final_radius) - 1
    )
    assert math.ceil(1040 * final_resistance / 0.25) == 475
    assert result["number_of_anodes_by_case"] == {
        "mass": 487,
        "initial_current": 506,
        "final_current": 475,
    }
    assert (result["number_of_anodes"], result["governing_case"]) == (506, "initial")


def _flange() -> dict:
    return {
        "component": "flange",
        "b401_edition": "2021",
        "surface_area_m2": 6.0,
        "initial_current_density_ma_m2": 200,
        "mean_current_density_ma_m2": 100,
        "final_current_density_ma_m2": 130,
        "initial_coating_breakdown_factor": 0.02,
        "mean_coating_breakdown_factor": 0.2,
        "final_coating_breakdown_factor": 0.4,
        "design_life_years": 20,
        "seawater_resistivity_ohm_m": 0.25,
        "anode_type": "flush_mount",
        "anode_net_mass_kg": 10,
        "anode_length_m": 0.5,
        "anode_width_m": 0.1,
        "anode_thickness_m": 0.1,
        "anode_utilisation_factor": 0.85,
    }


def test_stand_off_final_current_uses_the_shortened_depleted_cylinder(call, valid_calls):
    """DNV-RP-B401 (2010) 7.9.4: L_f = 0.9 L, cylinder of the remaining alloy."""
    name = "cathodic_protection_anode_design"
    args = valid_calls[name] | {"final_current_density_ma_m2": 200}
    result = _result(call, name, args)["result"]
    assert result["current_demand_a"]["final"] == 1600
    final_length = 0.9 * 2.0
    remaining_radius = math.sqrt(0.1 * 200 / (math.pi * final_length * 2750))
    resistance = 0.30 / (2 * math.pi * final_length) * (
        math.log(4 * final_length / remaining_radius) - 1
    )
    assert result["one_anode"]["final_resistance_ohm"] == pytest.approx(resistance, abs=1e-6)
    assert math.ceil(1600 * resistance / 0.25) == 731
    assert (result["number_of_anodes"], result["governing_case"]) == (731, "final")


def test_stand_off_clearance_refuses_unimplemented_proximity_correction(call, valid_calls):
    name = "cathodic_protection_anode_design"
    args = dict(valid_calls[name])
    _result(call, name, args)
    assert "proximity correction" in _refusal(
        call, name, args | {"stand_off_clearance_m": 0.20}
    )
    del args["stand_off_clearance_m"]
    assert "clearance" in _refusal(call, name, args)
    assert "clearance" in _refusal(call, name, args | {"stand_off_clearance_m": 0.14})


def test_short_flush_final_area_is_the_initial_footprint(call):
    """DNV-RP-B401 (2010) 7.9.6: a short flush anode keeps its L x W footprint."""
    args = _flange() | {"b401_edition": "2010", "anode_length_m": 0.2, "anode_width_m": 0.2}
    payload = _result(call, "cathodic_protection_anode_design", args)
    result = payload["result"]
    assert result["one_anode"]["initial_resistance_ohm"] == pytest.approx(
        0.315 * 0.25 / math.sqrt(0.12), abs=1e-6
    )
    final_area = args["anode_length_m"] * args["anode_width_m"]
    assert result["one_anode"]["final_resistance_ohm"] == pytest.approx(
        0.315 * 0.25 / math.sqrt(final_area), abs=1e-6
    )
    assert any("7.9.6" in note for note in payload["assumptions"])


def test_short_flush_utilisation_requires_a_qualified_override(call):
    name = "cathodic_protection_anode_design"
    args = _flange() | {
        "b401_edition": "2010", "surface_area_m2": 30, "design_life_years": 10,
        "anode_length_m": 0.2, "anode_width_m": 0.2,
        "initial_coating_breakdown_factor": 1, "mean_coating_breakdown_factor": 1,
        "final_coating_breakdown_factor": 1,
    }
    del args["anode_utilisation_factor"]
    for inputs in (args, args | {"anode_utilisation_factor": 0.9}):
        result = _result(call, name, inputs)["result"]
        assert result["number_of_anodes_by_case"]["mass"] == 17
    qualified = args | {
        "anode_utilisation_factor": 0.9,
        "anode_utilisation_basis": "qualification reference Q-1",
    }
    result = _result(call, name, qualified)["result"]
    assert result["number_of_anodes_by_case"]["mass"] == 15


@pytest.mark.parametrize("factor", [0.5, 0.8, 0.9])
def test_utilisation_without_basis_preserves_final_governing_count(call, valid_calls, factor):
    """An unsupported override cannot reduce the final-current governing count."""
    name = "cathodic_protection_anode_design"
    args = valid_calls[name] | {"final_current_density_ma_m2": 200}
    args.pop("anode_utilisation_factor")
    table = _result(call, name, args)
    override = _result(call, name, args | {"anode_utilisation_factor": factor})
    assert (table["result"]["number_of_anodes"], table["result"]["governing_case"]) == (731, "final")
    assert override["result"] == table["result"]
    if factor == table["result"]["anode_utilisation_factor"]:
        assert override["warnings"] == []
    else:
        assert any("no override basis was supplied" in warning for warning in override["warnings"])


def test_qualified_lower_utilisation_changes_mass_and_depleted_geometry(call, valid_calls):
    """A stated basis permits the override for both mass and final resistance."""
    name = "cathodic_protection_anode_design"
    args = valid_calls[name] | {"final_current_density_ma_m2": 200}
    table = _result(call, name, args)
    lower = _result(call, name, args | {
        "anode_utilisation_factor": 0.80,
        "anode_utilisation_basis": "qualification reference Q-1",
    })
    assert lower["result"]["anode_utilisation_factor"] == 0.80
    assert lower["result"]["required_total_net_anode_mass_kg"] == pytest.approx(
        table["result"]["required_total_net_anode_mass_kg"] * 0.90 / 0.80, abs=0.01
    )
    final_length = 0.9 * 2.0  # DNV-RP-B401 (2010) 7.9.4
    remaining_radius = math.sqrt(0.2 * 200 / (math.pi * final_length * 2750))
    resistance = 0.30 / (2 * math.pi * final_length) * (
        math.log(4 * final_length / remaining_radius) - 1
    )
    assert lower["result"]["one_anode"]["final_resistance_ohm"] == pytest.approx(resistance, abs=1e-6)
    assert lower["result"]["number_of_anodes_by_case"]["final_current"] == math.ceil(1600 * resistance / 0.25)
    assert not any("no override basis was supplied" in warning for warning in lower["warnings"])


def test_anode_schema_explains_override_basis_and_proximity_refusal():
    from digitalmodel.deckhand_server.models import AnodeDesignInput

    fields = AnodeDesignInput.model_json_schema()["properties"]
    assert "ignored" in fields["anode_utilisation_factor"]["description"]
    assert "anode_utilisation_basis" in fields["anode_utilisation_factor"]["description"]
    assert "refused" in fields["stand_off_clearance_m"]["description"]
    assert "proximity correction" in fields["stand_off_clearance_m"]["description"]
    citation = fields["stand_off_clearance_m"]["description"]
    assert "Cathodic protection design" in citation
    assert "Anode resistance" in citation
    for reference in (
        "DNV-RP-B401 (2005, with 2008 amendments), Table 10-7",
        "DNV-RP-B401 (October 2010, amended April 2011), Table 10-7",
        "DNVGL-RP-B401 (June 2017), Table A-7",
        "DNV-RP-B401 (May 2021), Table 8-7",
    ):
        assert reference in citation


def test_anode_design_for_a_flange(call):
    """Mass: 6 x 0.1 x 0.2 = 0.12 A for 20 years at 2000 Ah/kg and 0.85."""
    payload = _result(call, "cathodic_protection_anode_design", _flange())
    result = payload["result"]
    assert result["current_demand_a"]["mean"] == pytest.approx(0.12)
    assert result["current_demand_a"]["final"] == pytest.approx(0.312)
    mass = 0.12 * 20 * 8760 / (0.85 * 2000)
    assert result["required_total_net_anode_mass_kg"] == pytest.approx(mass, abs=0.005)
    assert result["number_of_anodes_by_case"]["mass"] == math.ceil(mass / 10)
    # Long flush-mounted anode (L >= 4 w): R = rho / (2 S), S the mean of L and w.
    assert result["one_anode"]["initial_resistance_ohm"] == pytest.approx(
        0.25 / (2 * 0.3), abs=1e-6
    )
    assert result["standard"] == "DNV-RP-B401 (May 2021)"
    # Final: DNV-RP-B401 (2010) 7.9.5, L_f = 0.9 L, semi-cylinder of the remaining
    # 1.5 kg, width 2 r_f.
    final_length = 0.9 * 0.5
    final_width = 2 * math.sqrt(2 * 1.5 / (math.pi * final_length * 2750))
    assert result["one_anode"]["final_resistance_ohm"] == pytest.approx(
        0.25 / (final_length + final_width), abs=1e-6
    )
    flange_notes = [a for a in payload["assumptions"] if a.startswith("Flange:")]
    assert len(flange_notes) == 3
    assert any("seal capacity of the flange are not checked" in a for a in flange_notes)


@pytest.mark.parametrize(
    ("change", "reason"),
    [
        ({"b401_edition": "2011"}, "b401_edition"),
        ({"surface_area_m2": 0}, "surface_area_m2"),
        ({"mean_coating_breakdown_factor": 0.5}, "must not fall"),
        ({"anode_type": "bracelet"}, "anode_type"),
        ({"anode_type": "stand_off"}, "needs anode_equivalent_radius_m"),
        ({"anode_width_m": None}, "needs anode_width_m"),
        ({"anode_net_mass_kg": 20}, "more aluminium alloy"),
        ({"anode_utilisation_factor": 0.95}, "anode_utilisation_factor"),
    ],
)
def test_anode_design_refuses(call, change, reason):
    answer = _refusal(call, "cathodic_protection_anode_design", _flange() | change)
    assert reason in answer


def test_stand_off_anode_heavier_than_its_radius_allows_is_refused(call, valid_calls):
    name = "cathodic_protection_anode_design"
    arguments = valid_calls[name] | {"anode_equivalent_radius_m": 0.08}
    assert "more aluminium alloy" in _refusal(call, name, arguments)


# --- 4. Decline and EUR ------------------------------------------------------

DAYS_PER_MONTH = 365.25 / 12


def _history(rate_on_day, first_year=2020, months=36):
    """Rates on the first day of each month for a known decline."""
    from datetime import date

    start = date(first_year, 1, 1)
    days = [
        (date(first_year + m // 12, m % 12 + 1, 1) - start).days for m in range(months)
    ]
    return [rate_on_day(day) for day in days]


def test_exponential_decline_recovers_known_parameters(call, valid_calls):
    """q = 1000 exp(-0.3 t): parameters, limit month and geometric-series EUR."""
    rates = _history(lambda day: 1000 * math.exp(-0.3 * day / 365.25))
    arguments = valid_calls["decline_and_eur"] | {"monthly_oil_rate_bopd": rates}
    result = _result(call, "decline_and_eur", arguments)["result"]
    assert result["initial_rate_qi_bopd"] == pytest.approx(1000, rel=1e-9)
    assert result["nominal_decline_di_per_year"] == pytest.approx(0.3, rel=1e-9)
    assert (result["b_exponent"], result["r_squared"]) == (0, pytest.approx(1))

    # Last month above 50 bbl/day: t = ln(1000/50)/0.3 years after the first month.
    last = math.floor(math.log(1000 / 50) / 0.3 * 12)
    n_forecast = last - 35
    assert result["economic_limit_reached"] is True
    assert result["months_to_economic_limit"] == n_forecast
    ratio = math.exp(-0.3 / 12)
    remaining = (
        1000 * ratio**36 * (1 - ratio**n_forecast) / (1 - ratio) * DAYS_PER_MONTH
    )
    assert result["remaining_bbl"] == pytest.approx(remaining, rel=1e-9)
    assert result["eur_bbl"] == pytest.approx(
        result["produced_in_history_bbl"] + remaining, rel=1e-9
    )
    assert result["forecast"][-1]["forecast_month"] == n_forecast
    assert result["forecast"][-1]["cumulative_forecast_oil_bbl"] == pytest.approx(
        remaining
    )


def test_history_volume_uses_calendar_days(call, valid_calls):
    """Jan to Jun 2020 (leap year): 31, 29, 31, 30, 31 and 30 days."""
    rates = [600.0, 500.0, 400.0, 300.0, 200.0, 100.0]
    arguments = valid_calls["decline_and_eur"] | {"monthly_oil_rate_bopd": rates}
    result = _result(call, "decline_and_eur", arguments)["result"]
    volume = 600 * 31 + 500 * 29 + 400 * 31 + 300 * 30 + 200 * 31 + 100 * 30
    assert result["produced_in_history_bbl"] == pytest.approx(volume)


def test_harmonic_decline_has_no_invented_r_squared(call, valid_calls):
    """The library hard-codes 0.8 for harmonic fits; the tool must not pass it on."""
    rates = _history(lambda day: 800 / (1 + 0.5 * day / 365.25))
    arguments = valid_calls["decline_and_eur"] | {
        "monthly_oil_rate_bopd": rates,
        "model": "harmonic",
        "max_forecast_months": 24,
    }
    payload = _result(call, "decline_and_eur", arguments)
    result = payload["result"]
    assert result["initial_rate_qi_bopd"] == pytest.approx(800, rel=1e-9)
    assert result["nominal_decline_di_per_year"] == pytest.approx(0.5, rel=1e-9)
    assert result["b_exponent"] == 1
    assert result["r_squared"] is None
    assert result["economic_limit_reached"] is False
    assert result["months_to_economic_limit"] is None
    assert "not the recovery at the economic limit" in payload["warnings"][0]
    rate = 800 / (1 + 0.5 * (35 + 24) / 12)
    assert result["forecast"][-1]["oil_rate_bopd"] == pytest.approx(rate, rel=1e-9)


def test_shut_in_months_are_flagged_and_do_not_bend_the_fit(call, valid_calls):
    rates = _history(lambda day: 1000 * math.exp(-0.3 * day / 365.25))
    rates[10] = 0.0
    arguments = valid_calls["decline_and_eur"] | {"monthly_oil_rate_bopd": rates}
    payload = _result(call, "decline_and_eur", arguments)
    assert payload["result"]["nominal_decline_di_per_year"] == pytest.approx(0.3)
    assert payload["warnings"] == ["Months with a zero rate were left out of the fit."]


def test_decline_already_below_the_limit_has_nothing_remaining(call, valid_calls):
    arguments = valid_calls["decline_and_eur"] | {"economic_limit_bopd": 900}
    result = _result(call, "decline_and_eur", arguments)["result"]
    assert (result["remaining_bbl"], result["forecast"]) == (0, [])
    assert result["months_to_economic_limit"] == 0


@pytest.mark.parametrize(
    ("change", "reason"),
    [
        ({"model": "hyperbolic"}, "model"),
        ({"first_month": "2020-13"}, "first_month"),
        ({"monthly_oil_rate_bopd": [10.0] * 5}, "at least 6"),
        ({"monthly_oil_rate_bopd": [10.0] * 12}, "constant"),
        ({"monthly_oil_rate_bopd": [9.0, 0, 0, 0, 0, 0, 8.0]}, "at least 6 months"),
        ({"monthly_oil_rate_bopd": [1.0, 2, 3, 4, 5, 6]}, "does not decline"),
        ({"economic_limit_bopd": 0}, "economic_limit_bopd"),
        ({"max_forecast_months": 601}, "max_forecast_months"),
    ],
)
def test_decline_refuses(call, valid_calls, change, reason):
    arguments = valid_calls["decline_and_eur"] | change
    assert reason in _refusal(call, "decline_and_eur", arguments)


def test_rising_harmonic_fit_is_refused(call, valid_calls):
    arguments = valid_calls["decline_and_eur"] | {
        "model": "harmonic",
        "monthly_oil_rate_bopd": [1.0, 1.5, 2, 5, 50, 600],
    }
    _refusal(call, "decline_and_eur", arguments)


# --- 5. BSEE production lookup -----------------------------------------------


def test_bsee_lookup_matches_the_published_slice(call, valid_calls):
    """Field GC478 in 2024, summed from worldenergydata's pinned OGOR-A extract.

    examples/workflows/bsee-production-summary/ogora2024_GC478.csv (35 rows).
    """
    payload = _result(
        call, "bsee_production_lookup", valid_calls["bsee_production_lookup"]
    )
    rows = {row["year"]: row for row in payload["result"]["annual_production"]}
    assert rows[2024] == {
        "year": 2024,
        "oil_bbl": 10_010_908,
        "gas_mcf": 6_516_887,
        "water_bbl": 693_499,
        "months_covered": 12,
    }
    total = payload["result"]["total"]
    assert total["oil_bbl"] == rows[2023]["oil_bbl"] + rows[2024]["oil_bbl"]
    source = payload["result"]["source"]
    assert source["publisher"].startswith("Bureau of Safety")
    assert [entry["year"] for entry in source["files"]] == [2023, 2024]
    assert source["files"][1]["source_url"].endswith("/ogora2024delimit.zip")
    assert source["files"][1]["retrieved_utc"].startswith("2026-11-25T")


def test_bsee_lookup_by_lease_and_years_without_production(call):
    arguments = {
        "lookup_by": "lease",
        "code": "G35662",
        "first_year": 2005,
        "last_year": 2024,
    }
    result = _result(call, "bsee_production_lookup", arguments)["result"]
    rows = result["annual_production"]
    assert [row["year"] for row in rows] == list(range(2005, 2025))
    assert rows[0]["oil_bbl"] == 0
    assert rows[-1]["oil_bbl"] == 10_010_908


def test_bsee_lookup_refuses_missing_archive_year(call, valid_calls, monkeypatch):
    from digitalmodel.deckhand_server.bsee import load_table

    monkeypatch.delitem(load_table().sources, 2024)
    arguments = valid_calls["bsee_production_lookup"] | {"last_year": 2025}
    reason = _refusal(call, "bsee_production_lookup", arguments)
    assert "missing archive coverage for 2024" in reason


def test_bsee_lookup_flags_a_part_year(call, valid_calls):
    arguments = valid_calls["bsee_production_lookup"] | {"last_year": 2026}
    (warning,) = _result(call, "bsee_production_lookup", arguments)["warnings"]
    assert warning == "2026 is a part year: 9 months are on file."


@pytest.mark.parametrize(
    ("change", "reason"),
    [
        ({"code": "ZZ999"}, "no production is on file"),
        ({"lookup_by": "lease"}, "no production is on file"),
        ({"code": "../../etc/passwd"}, "code"),
        ({"code": "gc478"}, "code"),
        ({"first_year": 1999}, "covers 2005 to 2026"),
        ({"last_year": 2027}, "covers 2005 to 2026"),
        ({"first_year": 2025}, "must not be after"),
        ({"first_year": 2023.5}, "first_year"),
    ],
)
def test_bsee_lookup_refuses(call, valid_calls, change, reason):
    arguments = valid_calls["bsee_production_lookup"] | change
    assert reason in _refusal(call, "bsee_production_lookup", arguments)


def test_altered_or_missing_bsee_table_stops_the_load(tmp_path, monkeypatch):
    """There is no synthetic fallback."""
    from digitalmodel.deckhand_server import bsee

    load = bsee.load_table.__wrapped__
    for name in ("bsee_annual_production.json", "bsee_annual_production.csv"):
        (tmp_path / name).write_bytes((bsee._DATA / name).read_bytes())
    monkeypatch.setattr(bsee, "_DATA", tmp_path)
    assert load().by_field
    with (tmp_path / "bsee_annual_production.csv").open("a", encoding="ascii") as table:
        table.write("G35662,GC478,2024,1,1,1\n")
    with pytest.raises(bsee.BseeDataError, match="sha256"):
        load()
    (tmp_path / "bsee_annual_production.csv").unlink()
    with pytest.raises(bsee.BseeDataError, match="not in this installation"):
        load()
