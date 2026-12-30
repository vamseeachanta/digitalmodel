"""Matched push readings are assumed. Only the current load has a published comparator."""

import json
import math

import numpy as np
import pytest

from digitalmodel.tug import ufc_beam_coefficients as ufc
from digitalmodel.tug.push_alongside import tug_push_alongside
from digitalmodel.tug.push_capacity import push_capacity_at_condition

CASE = dict(
    propulsion="asd", bollard_pull_tf=50, static_push_tf=45,
    speed_m_s=1.5, calm_push_at_speed_tf=36,
    significant_wave_height_m=1, wave_push_at_speed_tf=27,
    unfactored_station_push_tf=20, tugs_available=1,
)


def screen(**changes):
    return push_capacity_at_condition(**{**CASE, **changes})


def test_assumed_asd_readings_do_not_establish_a_pass():
    # Assumed 50 tf BP, then 45, 36 and 27 tf sustained normal push.
    r = screen()
    assert r["static_push_fraction"] == pytest.approx(0.90)
    assert r["speed_retention"] == pytest.approx(0.80)
    assert r["wave_retention"] == pytest.approx(0.75)
    assert r["push_fraction_of_bollard_pull"] == pytest.approx(0.54)
    # ROM 3.1-99 §5.7.3 a), p. 163 (assumed): 20 x 1.25 = 25 tf.
    assert r["holding_load_factor"] == 1.25
    assert r["required_tf"] == 25
    assert r["minimum_push_fraction"] == 0.5
    assert r["available_tf"] == 27
    assert r["margin_tf"] == 2
    assert r["status"] == "not established"
    assert "assumed" in str(r["assumptions"])
    assert "5.7.3" in str(r["references"])
    assert "5.05" in str(r["gaps"])


def test_conventional_wave_loss_changes_decision():
    # Same assumed BP and demand. Calm 32 tf exceeds 25 tf, waves leave 24 tf.
    r = screen(propulsion="conventional", static_push_tf=40,
               calm_push_at_speed_tf=32, wave_push_at_speed_tf=24)
    assert r["static_push_fraction"] == 0.8
    assert r["speed_retention"] == 0.8
    assert r["wave_retention"] == 0.75
    assert r["push_fraction_of_bollard_pull"] == 0.48
    assert r["margin_tf"] == -1
    assert r["status"] == "fail"


def test_shallow_water_current_to_station_capacity():
    # UFC 4-159-03 (12 March 2020), Fig. 4-11, Eq. 4-9/10 and Table 4-6.
    # FFG-7, T/d = 0.96 (d/T = 1.042, in the unresolved ROM range).
    # Assumed zero yaw and symmetric stations isolate the published force.
    chi = ufc.ship_parameter_chi(waterline_length_m=124.36, beam_m=11.58,
                                 draft_m=4.389, midship_coefficient=0.78,
                                 displaced_volume_m3=3555.7)
    loads = tug_push_alongside(
        ship_length_m=124.36, wind_speed_m_s=0, wind_lateral_area_m2=0,
        wind_lateral_coefficient=0, wind_yaw_moment_coefficient=0,
        current_speed_m_s=1.5, current_lateral_area_m2=124.36 * 4.389,
        current_lateral_coefficient=ufc.transverse_current_coefficient(0.96, chi=chi),
        current_yaw_moment_coefficient=0, water_density_kg_per_m3=1026,
        tug_forward_position_m=40, tug_aft_position_m=-40, tug_bollard_pull_tf=50,
        push_fraction_of_bollard_pull=screen()["push_fraction_of_bollard_pull"],
    )
    assert loads["current_force_kn"] == pytest.approx(1899, rel=0.005)
    # Hand check from the published force: 1899 / 2 / 9.80665 x 1.25 = 121.03 tf.
    # Four tugs give 108 tf, enough only before the holding factor.
    for station in loads["positions"].values():
        assert station["tugs_needed"] == 4
        r = screen(unfactored_station_push_tf=station["push_required_tf"], tugs_available=4)
        assert r["required_tf"] == pytest.approx(121.03, rel=0.005)
        assert r["minimum_push_fraction"] == pytest.approx(0.60515, rel=0.005)
        assert r["margin_tf"] == pytest.approx(-13.085, abs=0.001)
        assert r["status"] == "fail"


def test_no_speed_or_waves_and_complete_loss():
    still = screen(speed_m_s=0, significant_wave_height_m=0,
                   calm_push_at_speed_tf=45, wave_push_at_speed_tf=45)
    assert still["speed_retention"] == still["wave_retention"] == 1
    lost = screen(calm_push_at_speed_tf=0, wave_push_at_speed_tf=0)
    assert lost["speed_retention"] == 0
    assert lost["wave_retention"] is None
    assert lost["push_fraction_of_bollard_pull"] == 0
    assert lost["status"] == "fail"
    json.dumps(lost, allow_nan=False)


def test_no_tugs_or_inadequate_rating_cannot_pass():
    none = screen(tugs_available=0)
    assert none["minimum_push_fraction"] is None
    assert none["status"] == "fail"
    assert screen(unfactored_station_push_tf=48)["minimum_push_fraction"] == 1.2
    assert screen(wave_push_at_speed_tf=math.nextafter(25, 0))["status"] == "fail"
    assert screen(wave_push_at_speed_tf=25)["status"] == "not established"


@pytest.mark.parametrize("name", list(CASE))
@pytest.mark.parametrize("bad", [None, math.nan, math.inf, True, np.bool_(False), "1", -1])
def test_bad_inputs(name, bad):
    with pytest.raises(ValueError, match=name):
        screen(**{name: bad})


@pytest.mark.parametrize("changes", [
    dict(bollard_pull_tf=0), dict(static_push_tf=0), dict(static_push_tf=51),
    dict(calm_push_at_speed_tf=46), dict(wave_push_at_speed_tf=37),
    dict(speed_m_s=0), dict(significant_wave_height_m=0),
    dict(tugs_available=1.5), dict(propulsion="tractor_vsp"),
    dict(unfactored_station_push_tf=1.7e308), dict(tugs_available=10**400),
    dict(bollard_pull_tf=1e308, static_push_tf=1e308, tugs_available=2),
    dict(bollard_pull_tf=1e308, wave_push_at_speed_tf=5e-324),
])
def test_out_of_domain_or_inconsistent_readings(changes):
    with pytest.raises(ValueError):
        screen(**changes)
