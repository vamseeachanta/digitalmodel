"""Hand checks for the synthetic three-leg jackup in jackup-wet-tow.md."""

import math
from dataclasses import replace
from datetime import datetime

import pytest

from digitalmodel.data_systems.drift_trajectory import ConstantDriftCase
from digitalmodel.tug.bollard_pull import WindPart
from digitalmodel.tug.jackup_wet_tow import (
    Line,
    Tug,
    WetTow,
    compare_wet_tow,
    drift_to_hazard,
    line_check,
)


FLOW = ConstantDriftCase(
    longitude_deg=0,
    latitude_deg=0,
    release_time=datetime(2026, 1, 1),
    duration_s=600,
    time_step_s=60,
    current_east_m_s=0.5,
    current_north_m_s=0,
    wind_east_m_s=15,
    wind_north_m_s=0,
    wind_drift_factor=0.02,
)
TOW = WetTow(
    wind_parts=(WindPart(600, 1, 1),) + (WindPart(200, 1, 1),) * 3,
    bow_area_m2=200,
    drag_coefficient=1,
    beam_m=48,
    hs_m=2,
    reflection_coefficient=0.75,
    flow=FLOW,
    wave_east_m_s=0.2,
    wave_north_m_s=0,
    hazard_distance_m=1800,
    route_m=36_000,
    speed_m_s=1,
)
MAIN = Line(mbl_t=300, dynamic_factor=1.2, length_m=400, weight_n_m=200, ea_kn=100_000)
SPARE = replace(MAIN, dynamic_factor=1.25)
SINGLE = Tug(
    bp_t=100,
    transit_efficiency=0.7,
    hold_efficiency=0.8,
    main=MAIN,
    emergency=SPARE,
    response_min=40,
)
PAIR = replace(
    SINGLE,
    bp_t=55,
    response_min=3,
    main=replace(MAIN, mbl_t=180),
    emergency=replace(SPARE, mbl_t=180),
)


def assess(**changes):
    inputs = dict(
        tow=TOW,
        single=SINGLE,
        pair=PAIR,
        forecast=[(1.6, 12)] * 7,
        step_h=2,
        hs_alpha=0.8,
        wind_alpha=0.8,
        contingency_h=2,
        intact_verified_kn=70,
        damaged_verified_kn=50,
    )
    return compare_wet_tow(**(inputs | changes))


def test_transit_adds_ground_speed_to_both_flows_and_hold_does_not():
    # 0.5 * rho * area gives 0.7332 (air at 1.222 kg/m3), 102.5 (water) in kN/(m/s)^2.
    # 1.025 * 48 * (2 * 0.75)^2 / 8 = 13.8375 tf wave drift.
    result = assess()
    transit = (0.7332 * 16**2 + 102.5 * 1.5**2) / 9.80665 + 13.8375
    hold = (0.7332 * 15**2 + 102.5 * 0.5**2) / 9.80665 + 13.8375
    for option, rating in [(result.single, 100), (result.pair, 110)]:
        assert option.transit.required_bp_t == pytest.approx(transit / 0.7)
        assert option.hold.required_bp_t == pytest.approx(hold / 0.8)
        assert option.transit_margin_t == pytest.approx(rating - transit / 0.7)
        assert option.hold_margin_t == pytest.approx(rating - hold / 0.8)


def test_loss_of_one_line_changes_the_choice_despite_spare_transit_pull():
    result = assess()
    # 0.5 + 0.02 * 15 + 0.2 = 1 m/s. At 60 m/min the hazard is 30 min away.
    assert result.drift.speed_m_s == pytest.approx(1)
    assert result.drift.bearing_deg == pytest.approx(90)
    assert result.drift.hazard_min == pytest.approx(30)
    one, two = result.single, result.pair
    assert not one.survivor_can_hold
    assert two.survivor_can_hold
    assert one.remaining_pull_t == 0
    assert one.time_margin_min == pytest.approx(-10)
    assert one.clearance_m == pytest.approx(-600)
    assert two.remaining_pull_t == pytest.approx(44)
    assert two.recovery_margin_t == pytest.approx(
        44 - (164.97 + 25.625) / 9.80665 - 13.8375
    )
    assert two.time_margin_min == pytest.approx(27)
    assert two.clearance_m == pytest.approx(1620)
    assert result.window.longest_h == 14
    assert result.window.margin_h == 2
    assert result.window.first_start_h == 0
    assert result.decision == "two tugs"


def test_track_sums_vectors_before_taking_speed():
    # Current east, wind north and opposing wave drift give (-0.3, 0.4).
    flow = replace(FLOW, wind_east_m_s=0, wind_north_m_s=20)
    drift = drift_to_hazard(
        flow, wave_east_m_s=-0.8, wave_north_m_s=0, hazard_distance_m=600
    )
    assert drift.speed_m_s == pytest.approx(0.5)
    assert drift.hazard_min == pytest.approx(20)
    assert drift.bearing_deg == pytest.approx(360 - math.degrees(math.atan(3 / 4)))


def test_no_drift_has_no_bearing_or_finite_arrival():
    result = assess(tow=replace(TOW, wave_east_m_s=-0.8))
    assert result.drift.bearing_deg is None
    assert result.drift.hazard_min == math.inf
    assert result.single.clearance_m == 1800
    assert result.decision == "one tug"


@pytest.mark.parametrize(("minutes", "choice"), [(29, "one tug"), (30, "two tugs")])
def test_pickup_must_precede_contact(minutes, choice):
    assert assess(single=replace(SINGLE, response_min=minutes)).decision == choice


def test_response_on_time_but_one_survivor_cannot_hold():
    result = assess(pair=replace(PAIR, hold_efficiency=0.5))
    assert result.pair.hold_margin_t > 0
    assert result.pair.remaining_pull_t == pytest.approx(27.5)
    assert not result.pair.survivor_can_hold
    assert result.pair.recovery_margin_t < 0
    assert result.decision == "neither"


def test_insufficient_transit_even_when_survivor_can_hold():
    result = assess(pair=replace(PAIR, transit_efficiency=0.5))
    assert result.pair.recovery_margin_t > 0
    assert result.pair.transit_margin_t < 0
    assert result.decision == "neither"


def test_survivor_too_late_despite_enough_pull():
    result = assess(pair=replace(PAIR, response_min=31))
    assert result.pair.survivor_can_hold
    assert result.pair.time_margin_min == pytest.approx(-1)
    assert result.decision == "neither"


def test_earlier_start_is_the_first_that_covers_the_whole_passage():
    fair = [(1.5, 10)] * 6
    result = assess(forecast=fair + [(2, 10)] + fair * 2)
    assert result.window.first_start_h == 0
    assert result.window.longest_h == 24
    assert result.window.margin_h == 12


def test_line_rating_and_stiffness():
    # 100 m at 200 N/m, H = 10 kN. Half the weight equals H.
    # Span = 100 asinh(1), end load = 10 sqrt(2) kN.
    # d(span)/dH = 10 [ln(1+sqrt(2)) - 1/sqrt(2)] m/kN.
    line = replace(MAIN, length_m=100, ea_kn=1000)
    check = line_check(line, bp_t=10 / 9.80665)
    compliance = 10 * (math.log(1 + math.sqrt(2)) - 1 / math.sqrt(2))
    assert check.elastic_kn_m == pytest.approx(10)
    assert check.catenary_kn_m == pytest.approx(1 / compliance)
    assert check.combined_kn_m == pytest.approx(1 / (compliance + 0.1))
    # K = 2.5 below 200 kN. Reference load = 1.2 * 10 kN.
    assert check.load.required_mbl_t == pytest.approx(30 / 9.80665)
    assert check.available_factor == pytest.approx(300 * 9.80665 / 12)


def test_emergency_pickup_uses_its_own_amplification_and_break_load():
    # At 100 tf, K = 2.625 - 980.665/1600. 245 tf clears 120 K but fails 125 K.
    quick = replace(SINGLE, response_min=10, emergency=replace(SPARE, mbl_t=245))
    result = assess(single=quick)
    assert result.single.emergency.load.required_mbl_t == pytest.approx(
        125 * (2.625 - 980.665 / 1600)
    )
    assert result.single.main.load.adequate
    assert not result.single.emergency.load.adequate
    assert result.decision == "two tugs"


def test_each_tug_needs_a_main_line_at_its_own_rating():
    result = assess(pair=replace(PAIR, main=replace(MAIN, mbl_t=150)))
    # 55 tf per tug, 66 tf design load, K = 2.625 - 539.36575 / 1600.
    assert result.pair.main.load.required_mbl_t == pytest.approx(
        66 * (2.625 - 539.36575 / 1600)
    )
    assert not result.pair.survivor_can_hold
    assert result.decision == "neither"


@pytest.mark.parametrize("gap", [(1.61, 12), (1.6, 12.1), (math.nan, 0), (0, -1)])
def test_forecast_requires_unbroken_wind_and_wave_cover(gap):
    fair = [(1.6, 12)] * 3
    result = assess(forecast=fair + [gap] + fair)
    assert result.window.longest_h == 6
    assert result.window.margin_h == -6
    assert result.window.first_start_h is None
    assert result.decision == "neither"


def test_weather_boundary_includes_contingency_and_allows_a_later_start():
    result = assess(hs_alpha=0.75, forecast=[(1.6, 12)] + [(1.5, 12)] * 6)
    assert result.window.hs_limit_m == 1.5
    assert result.window.wind_limit_m_s == 12
    assert result.window.tow_h == 10
    assert result.window.first_start_h == 2
    assert result.window.margin_h == 0
    assert result.decision == "two tugs"


@pytest.mark.parametrize(
    "limits", [{"intact_verified_kn": 69}, {"damaged_verified_kn": 49}]
)
def test_external_stability_basis_is_required(limits):
    assert assess(**limits).decision == "neither"
    assert assess(damaged_verified_kn=None).decision == "not established"


@pytest.mark.parametrize(
    "bad",
    [
        {"hs_alpha": 0},
        {"wind_alpha": 1.01},
        {"step_h": math.inf},
        {"tow": replace(TOW, speed_m_s=0)},
        {"tow": replace(TOW, hazard_distance_m=-1)},
        {"tow": replace(TOW, wave_north_m_s=math.nan)},
        {"contingency_h": -1},
        {"single": replace(SINGLE, response_min=math.nan)},
        {"pair": replace(PAIR, bp_t=0)},
        {"pair": replace(PAIR, hold_efficiency=1.1)},
        {"intact_verified_kn": math.inf},
        {"pair": replace(PAIR, main=replace(MAIN, ea_kn=0))},
        {"tow": replace(TOW, wind_parts=())},
    ],
)
def test_invalid_input(bad):
    with pytest.raises(ValueError):
        assess(**bad)


def test_boolean_wind_cannot_complete_twelve_hour_window():
    with pytest.raises(ValueError, match="wind"):
        assess(forecast=[(1.6, 12)] * 5 + [(1.6, False)])


@pytest.mark.parametrize("part", [WindPart(0, 1, 1), WindPart(100, 0, 1)])
def test_jackup_needs_effective_wind_area(part):
    with pytest.raises(ValueError, match="wind"):
        assess(tow=replace(TOW, wind_parts=(part,)), pair=replace(PAIR, bp_t=40))
