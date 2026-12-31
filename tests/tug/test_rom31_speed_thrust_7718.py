"""ROM 3.1-99 Figure 5.05: ahead thrust against tug speed by propulsion system (#7718).

Source: Puertos del Estado, ROM 3.1-99 (Spanish edition, free PDF from
puertos.es, sha256 77a5d964...8d88), Figure 5.05, p. 154. The ahead thrust
interpretation is assumed pending publisher verification. The values
below are the digitised readings in percent of the figure's 100 % thrust
mark, written out here; they do not import the code under test.
"""

import math

import pytest

from digitalmodel.tug.rom31_speed_thrust import (
    PROPELLERS,
    ahead_thrust_at_speed,
)


def test_zero_speed_reads_the_figure_start_values():
    starts = {"fixed_pitch": 99.7, "controllable_pitch": 107.3, "fixed_pitch_nozzle": 116.9,
              "controllable_pitch_nozzle": 125.1, "schottel": 89.8, "voith_schneider": 82.2}
    assert set(PROPELLERS) == set(starts)
    for prop, pct in starts.items():
        r = ahead_thrust_at_speed(propeller=prop, speed_fraction=0.0)
        assert r["status"] == "digitised"
        assert r["thrust_percent"] == pytest.approx(pct, abs=1e-9)
        assert r["fraction_of_own_bollard_pull"] == pytest.approx(1.0, abs=1e-12)


def test_separate_curves_interpolate_between_stations():
    # fixed pitch 30 % -> 89.4, 35 % -> 87.2; at 32.5 % the mean
    r = ahead_thrust_at_speed(propeller="fixed_pitch", speed_fraction=0.325)
    assert r["thrust_percent"] == pytest.approx(88.3, abs=1e-9)
    assert r["fraction_of_own_bollard_pull"] == pytest.approx(88.3 / 99.7, abs=1e-12)
    assert r["uncertainty_percent"] == pytest.approx(1.0)
    # Voith-Schneider has no reading at 35 % (dash gap): 30 % 75.7 to 40 % 72.5
    r = ahead_thrust_at_speed(propeller="voith_schneider", speed_fraction=0.35)
    assert r["thrust_percent"] == pytest.approx(74.1, abs=1e-9)


def test_order_of_propellers_at_low_speed_follows_the_figure():
    order = ["controllable_pitch_nozzle", "fixed_pitch_nozzle", "controllable_pitch",
             "fixed_pitch", "schottel", "voith_schneider"]
    vals = [ahead_thrust_at_speed(propeller=p, speed_fraction=0.2)["thrust_percent"] for p in order]
    assert vals == sorted(vals, reverse=True)


def test_bunched_range_gives_a_band_and_no_curve_value():
    r = ahead_thrust_at_speed(propeller="schottel", speed_fraction=0.70)
    assert r["status"] == "band"
    assert r["thrust_percent"] is None
    assert r["fraction_of_own_bollard_pull"] is None
    assert r["band_percent"] == pytest.approx((52.2, 68.7), abs=1e-9)
    assert any("not resolved" in g for g in r["gaps"])


def test_common_curve_above_ninety_percent_speed():
    r = ahead_thrust_at_speed(propeller="fixed_pitch", speed_fraction=0.95)
    assert r["status"] == "common"
    assert r["thrust_percent"] == pytest.approx(19.2, abs=1e-9)
    assert r["fraction_of_own_bollard_pull"] == pytest.approx(19.2 / 99.7, abs=1e-12)
    r = ahead_thrust_at_speed(propeller="voith_schneider", speed_fraction=1.0)
    assert r["thrust_percent"] == pytest.approx(0.0, abs=1e-12)


def test_thrust_in_tonnes_from_the_tugs_own_bollard_pull():
    r = ahead_thrust_at_speed(propeller="fixed_pitch_nozzle", speed_fraction=0.5,
                              bollard_pull_t=60.0)
    assert r["thrust_t"] == pytest.approx(60.0 * 84.3 / 116.9, rel=1e-12)
    band = ahead_thrust_at_speed(propeller="fixed_pitch_nozzle", speed_fraction=0.8,
                                 bollard_pull_t=60.0)
    assert band["thrust_t"] is None


def test_gaps_name_the_limits_of_the_figure():
    r = ahead_thrust_at_speed(propeller="schottel", speed_fraction=0.1)
    text = " ".join(r["gaps"])
    assert "2000 CV" in text
    assert "push" in text and "not established" in text
    assert "reference speed" in text
    assert "assumed" in r["references"][0]
    assert "Figure 5.05" in r["references"][0] and "p. 154" in r["references"][0]


@pytest.mark.parametrize("bad", [-0.01, 1.01, math.nan, math.inf, True, "0.5", None])
def test_speed_fraction_rejected(bad):
    with pytest.raises(ValueError):
        ahead_thrust_at_speed(propeller="fixed_pitch", speed_fraction=bad)


@pytest.mark.parametrize("bad", [0.0, -5.0, math.nan, True])
def test_bollard_pull_rejected(bad):
    with pytest.raises(ValueError):
        ahead_thrust_at_speed(propeller="fixed_pitch", speed_fraction=0.2, bollard_pull_t=bad)


def test_unknown_propeller_rejected():
    with pytest.raises(ValueError):
        ahead_thrust_at_speed(propeller="azimuth", speed_fraction=0.2)


def test_station_fractions_return_the_station_not_the_band():
    # 0.55 * 100 is 55.00000000000001 in floating point; the 55 % station is
    # the last separate reading (fixed pitch 74.0, Voith-Schneider 63.9).
    r = ahead_thrust_at_speed(propeller="fixed_pitch", speed_fraction=0.55)
    assert r["status"] == "digitised"
    assert r["thrust_percent"] == pytest.approx(74.0, abs=1e-9)
    assert r["speed_percent"] == 55.0
    r = ahead_thrust_at_speed(propeller="voith_schneider", speed_fraction=0.55)
    assert r["thrust_percent"] == pytest.approx(63.9, abs=1e-9)
    # just above 55 % is still the band
    assert ahead_thrust_at_speed(propeller="fixed_pitch",
                                 speed_fraction=0.5501)["status"] == "band"
    # 0.9 and 0.29 also carry float residue (90.00000000000001, 28.999999999999996)
    r = ahead_thrust_at_speed(propeller="fixed_pitch", speed_fraction=0.9)
    assert r["status"] == "common" and r["speed_percent"] == 90.0
    assert ahead_thrust_at_speed(propeller="fixed_pitch",
                                 speed_fraction=0.29)["speed_percent"] == 29.0
