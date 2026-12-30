"""Checks of the hang-off and loss-of-position screens, and of the generic inputs."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.drilling_riser.operations_events import (
    G,
    DriftTrack,
    DriftVessel,
    HungRiser,
    Weather,
    environmental_force_n,
    simulate_drift,
    watch_circles,
)
from digitalmodel.drilling_riser.operations_generic import (
    generic_criteria,
    generic_hung_riser,
    generic_minimum_tension,
    generic_model,
    generic_string,
    generic_vessel,
    load_generic,
    scenario_weather,
)

HUNG = HungRiser(3000.0, 7.4e9, 820.0, 560.0, 2.7e5, 1.1e6)
CALM = Weather(0.0, 0.0, 0.0)


def test_axial_period_satisfies_its_frequency_equation():
    x = 2 * math.pi / HUNG.natural_period_s() * 3000.0 / math.sqrt(7.4e9 / 820.0)
    assert x * math.tan(x) == pytest.approx(820.0 * 3000.0 / 2.7e5, rel=1e-6)
    light_end = HungRiser(3000.0, 7.4e9, 820.0, 560.0, 1.0, 1.1e6)
    assert light_end.natural_period_s() == pytest.approx(4 * 3000.0 / math.sqrt(7.4e9 / 820.0), rel=1e-3)


def test_slow_heave_moves_the_riser_as_a_rigid_body():
    period = 200.0
    inertia = (2 * math.pi / period) ** 2 * (820.0 * 3000.0 + 2.7e5)
    assert HUNG.tension_per_metre_heave(period)[0] == pytest.approx(inertia, rel=2e-3)


def test_tension_swing_peaks_at_the_axial_period():
    periods = np.arange(2.5, 12.0, 0.05)
    peak = periods[np.argmax([HUNG.tension_per_metre_heave(p)[0] for p in periods])]
    assert peak == pytest.approx(HUNG.natural_period_s(), rel=0.05)


def test_heave_limit_is_zero_margin_at_the_worst_point():
    limit, cause = HUNG.heave_limit_m(8.0, 8.9e6)
    static = HUNG.static_top_tension_n - 560.0 * np.linspace(0, 3000.0, 201)
    assert cause == "compression"
    assert (static - limit * HUNG.tension_per_metre_heave(8.0)).min() == pytest.approx(0.0, abs=1.0)
    assert HUNG.heave_limit_m(8.0, 2.9e6)[1] == "top_rating"
    assert HUNG.heave_limit_m(8.0, 1.0e6) == (0.0, "top_rating")


def vessel(**kw):
    values = dict(displacement_kg=1.0e8, added_mass_ratio=0.9, wind_area_m2=0.0,
                  wind_coefficient=1.0, current_area_m2=2760.0, current_coefficient=0.7,
                  exposed_length_m=230.0, wave_drift_coefficient=1.0)
    return DriftVessel(**{**values, **kw})


def test_wave_drift_is_bounded_by_full_reflection():
    force = environmental_force_n(vessel(), Weather(0.0, 0.0, 4.0))
    assert force == pytest.approx(1025.0 * G * 16.0 / 16.0 * 230.0)
    with pytest.raises(ValueError):
        vessel(wave_drift_coefficient=1.5)


def test_constant_force_drift_matches_closed_form():
    v = vessel(current_area_m2=0.0, wave_drift_coefficient=0.0)
    track = simulate_drift(v, CALM, duration_s=100.0, fault_thrust_n=1.9e6)
    assert track.offset_m[-1] == pytest.approx(0.5 * 0.01 * 100.0**2)
    assert track.time_to(12.5) == pytest.approx(50.0, abs=0.01)
    assert track.time_to(1e4) is None


def test_drift_speed_approaches_the_current_speed():
    track = simulate_drift(vessel(), Weather(0.0, 1.0, 0.0), duration_s=20000.0, step_s=2.0)
    assert 0.9 < track.speed_m_s[-1] < 1.0


def test_drive_off_thrust_stops():
    v = vessel(current_area_m2=0.0, wave_drift_coefficient=0.0)
    track = simulate_drift(v, CALM, duration_s=100.0, fault_thrust_n=1.9e6, fault_duration_s=50.0)
    assert track.speed_m_s[-1] == pytest.approx(0.5, abs=0.01)


def test_watch_circles_step_back_in_time():
    v = vessel(current_area_m2=0.0, wave_drift_coefficient=0.0)
    track = simulate_drift(v, CALM, duration_s=300.0, fault_thrust_n=1.9e6)  # x = 0.005 t^2
    circles = watch_circles(track, 200.0, disconnect_sequence_s=60.0, preparation_s=40.0)
    assert circles.status == "ok"
    assert (circles.disconnect_time_s, circles.red_time_s) == pytest.approx((200.0, 140.0), abs=0.01)
    assert circles.red_offset_m == pytest.approx(98.0, abs=0.05)
    assert circles.yellow_offset_m == pytest.approx(50.0, abs=0.05)
    assert watch_circles(track, 1.0, disconnect_sequence_s=60, preparation_s=0).status == "not_enough_time"
    assert watch_circles(track, 1e5, disconnect_sequence_s=60, preparation_s=0).status == "limit_not_reached"


def test_reverse_watch_circles_match_forward_radii():
    hull = generic_vessel(load_generic(), "bow_on")
    forward = simulate_drift(hull, CALM, duration_s=120, fault_thrust_n=3e6)
    reverse = simulate_drift(hull, CALM, duration_s=120, fault_thrust_n=-3e6)
    timing = dict(disconnect_sequence_s=np.int32(60), preparation_s=np.int32(20))
    circles = watch_circles(reverse, np.int32(100), **timing)
    assert circles.status == "ok"
    # Calm water with quadratic drag k gives |x| = M/k log cosh(t sqrt(Fk)/M).
    # For this hull M = 108000000 kg and k = 78206.625 kg/m.
    assert circles.disconnect_time_s == pytest.approx(85.880507, abs=1e-6)
    assert (circles.red_offset_m, circles.yellow_offset_m) == pytest.approx(
        (9.281972, 0.480227), abs=1e-6
    )
    assert circles == watch_circles(forward, 100, **timing)
    for radius, time in ((circles.red_offset_m, circles.red_time_s),
                         (circles.yellow_offset_m, circles.yellow_time_s)):
        assert reverse.offset_at(time) == pytest.approx(-radius)
        assert reverse.time_to(radius) == pytest.approx(time)


def test_reverse_watch_circles_with_constant_acceleration():
    # x = -0.005 t² m reaches -200 m at 200 s. Step back to 140 s and 100 s.
    hull = vessel(current_area_m2=0.0, wave_drift_coefficient=0.0)
    track = simulate_drift(hull, CALM, duration_s=300, fault_thrust_n=-1.9e6)
    circles = watch_circles(track, 200, disconnect_sequence_s=60, preparation_s=40)
    assert (circles.red_offset_m, circles.yellow_offset_m) == pytest.approx((98, 50))


def test_drift_model_brackets_a_public_event():
    """BSEE Standards Workshop, 8 May 2015, emergency disconnect case study, example 2.

    Thrusters were lost at 06:56 and the 136 ft red circle was reached at 06:59, in
    1.6 kt of current and 23 kt of wind. Clock times are to the minute, so the drift
    took 2 to 4 minutes. Hull data and Hs are assumed, hence a bracket, not a match.
    """
    cfg, knot = load_generic(), 0.514444
    weather = Weather(23 * knot, 1.6 * knot, 1.0)
    times = [simulate_drift(generic_vessel(cfg, h), weather).time_to(136 * 0.3048)
             for h in ("beam_on", "bow_on")]
    assert times[0] < 180.0 < times[1]
    assert 120.0 <= times[0] <= 240.0


@pytest.mark.parametrize("depth", [1500.0, 3000.0])
def test_generic_inputs_give_a_usable_riser(depth):
    cfg = load_generic()
    riser = generic_model(cfg, depth, "background")
    assert riser.top_tension_n >= generic_minimum_tension(cfg, generic_string(cfg, depth)).vertical_minimum_n
    sweep = np.linspace(-0.12, 0.12, 121) * depth
    windows = {n: riser.offset_window(0.5, c, sweep) for n, c in generic_criteria(cfg).items()}
    assert windows["drilling"].high_m < windows["connected"].high_m < windows["survival"].high_m
    assert windows["drilling"].high_limit == "lower_flex_joint"


def test_deeper_riser_hangs_closer_to_wave_periods():
    cfg = load_generic()
    short, long = (generic_hung_riser(cfg, d) for d in (1500.0, 3000.0))
    assert short.natural_period_s() < long.natural_period_s() < 6.0
    assert long.heave_limit_m(8.0, 8.9e6)[0] < short.heave_limit_m(8.0, 8.9e6)[0]


def test_scenarios_in_the_generic_file_run():
    cfg = load_generic()
    for row in cfg["station_loss"]["scenarios"].values():
        force = environmental_force_n(generic_vessel(cfg, row["heading"]), scenario_weather(row))
        assert 0 < force < 5.0e6


def test_intervening_reverse_crossing():
    cfg = load_generic()
    row = cfg["station_loss"]["scenarios"]["loop_current"]
    track = simulate_drift(generic_vessel(cfg, "beam_on"), scenario_weather(row),
                           duration_s=180, step_s=10, fault_thrust_n=-5e6, fault_duration_s=70)
    # Independent integration of the two constant-thrust phases gives a 25.0973 m
    # excursion at 95.163 s. Both adjacent ten-second samples are inside 25 m.
    circles = watch_circles(track, 25, disconnect_sequence_s=60, preparation_s=30)
    assert circles.disconnect_time_s == pytest.approx(91.560, abs=0.01)
    assert track.offset_at(circles.disconnect_time_s) == pytest.approx(-25)
    assert track.offset_at(95.164) == pytest.approx(-25.0973, abs=0.001)
    assert track.time_to(25.1) is None


def test_intervening_tangent_contact():
    # x(t) = -4t(1-t) m touches -1 m only at t = 0.5 s.
    track = DriftTrack(np.array([0, 1]), np.array([0, 0]), np.array([-4, 4]))
    assert track.time_to(1) == pytest.approx(0.5)
    assert track.time_to(0.75) == pytest.approx(0.25)
    assert track.time_to(1.01) is None


def test_watch_circles_after_offset_update():
    cfg = load_generic()
    row = cfg["station_loss"]["scenarios"]["fair_weather"]
    track = simulate_drift(generic_vessel(cfg, row["heading"]), scenario_weather(row),
                           duration_s=100)
    timing = dict(disconnect_sequence_s=np.int32(60), preparation_s=np.int32(30))
    assert watch_circles(track, np.int32(10), **timing).status == "limit_not_reached"
    track.offset_m[:] += 9
    circles = watch_circles(track, np.int32(10), **timing)
    assert circles.status == "not_enough_time"
    # Independent DOP853 integration from 9 m reaches 10 m before the 60 s sequence.
    assert circles.disconnect_time_s == pytest.approx(44.824881, abs=1e-6)
    assert track.offset_at(circles.disconnect_time_s) == pytest.approx(10)


def test_offset_at_uses_current_speeds_and_times():
    track = DriftTrack(np.array([0, 2], dtype=np.int32), np.zeros(2), np.zeros(2))
    assert track.offset_at(np.int32(1)) == 0
    # End speeds -2 and +2 give x(t) = -2t(1 - t/T) between zero offsets.
    track.speed_m_s[:] = [-2, 2]
    assert track.offset_at(1) == pytest.approx(-1)
    track.time_s[-1] = 4
    assert track.offset_at(1) == pytest.approx(-1.5)


INVALID_DRIFT_VALUES = (
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None, timedelta(seconds=1),
    np.timedelta64(1, "s"), datetime(2023, 1, 1), np.datetime64("2023-01-01"),
    1 + 2j, "1", "bad",
)


@pytest.mark.parametrize("field", ["time_s", "offset_m", "speed_m_s"])
def test_drift_queries_recheck_samples_before_returning(field):
    for invalid in INVALID_DRIFT_VALUES:
        track = DriftTrack(*(np.array([0, 1], dtype=object) for _ in range(3)))
        assert track.time_to(2) is None
        getattr(track, field)[1] = invalid
        with pytest.raises(ValueError, match=field):
            track.time_to(0)  # Even an initial contact needs a valid track.
        with pytest.raises(ValueError, match=field):
            track.offset_at(0)
        with pytest.raises(ValueError, match=field):
            watch_circles(track, 2, disconnect_sequence_s=1, preparation_s=0)


def test_drift_queries_refuse_invalid_scalars():
    track = DriftTrack(np.array([0, 1]), np.array([0, 1]), np.ones(2))
    for invalid in INVALID_DRIFT_VALUES:
        with pytest.raises((TypeError, ValueError), match="time_s"):
            track.offset_at(invalid)
        with pytest.raises((TypeError, ValueError), match="offset_m"):
            track.time_to(invalid)
        for field in ("disconnect_offset_m", "disconnect_sequence_s", "preparation_s"):
            args = dict(disconnect_offset_m=1, disconnect_sequence_s=1, preparation_s=0)
            args[field] = invalid
            with pytest.raises((TypeError, ValueError), match=field):
                watch_circles(track, **args)
