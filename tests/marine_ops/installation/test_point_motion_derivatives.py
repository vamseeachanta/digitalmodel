"""Heave velocity and acceleration at a point on the vessel (#3829).

Hand checks are written out in each docstring. Axes: x forward, y port,
z up, right-hand rotations in radians (Journee and Massie 2001, Eqs.
8.52-8.54, as in ``crane_tip_motion._point_motion``).
"""
from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.crane_tip_motion import (
    crane_tip_raos,
    crane_tip_significant_acceleration,
    point_derivative_raos,
    point_motion_statistics,
    response_statistics,
)
from digitalmodel.marine_ops.installation.models import CraneTipConfig, Vessel


def test_derivative_raos_single_frequency_hand_case():
    """Heave RAO 0.5 m/m at w = 0.6 rad/s.

    velocity RAO     = w * 0.5   = 0.6 * 0.5  = 0.30 m/s per m, phase +90 deg
    acceleration RAO = w^2 * 0.5 = 0.36 * 0.5 = 0.18 m/s^2 per m, phase 180 deg
    (velocity = i w X, acceleration = -w^2 X for X e^(i w t)).
    """
    vel, acc = point_derivative_raos(np.array([0.5 + 0j]), np.array([0.6]))
    assert abs(vel[0]) == pytest.approx(0.30, rel=1e-12)
    assert abs(acc[0]) == pytest.approx(0.18, rel=1e-12)
    assert np.degrees(np.angle(vel[0])) == pytest.approx(90.0)
    assert abs(np.degrees(np.angle(acc[0]))) == pytest.approx(180.0)


def _one_frequency_vessel(heave, roll_deg, pitch_deg, roll_phase, pitch_phase):
    one = np.ones((1, 1))
    zero = np.zeros((1, 1))
    data = {
        "surge": {"amplitude": zero, "phase": zero},
        "sway": {"amplitude": zero, "phase": zero},
        "heave": {"amplitude": heave * one, "phase": zero},
        "roll": {"amplitude": roll_deg * one, "phase": roll_phase * one},
        "pitch": {"amplitude": pitch_deg * one, "phase": pitch_phase * one},
        "yaw": {"amplitude": zero, "phase": zero},
    }
    return Vessel(name="synthetic", rao_frequencies=np.array([0.6]),
                  rao_headings=np.array([135.0]), rao_data=data,
                  crane_tip=CraneTipConfig(0.0, 0.0, 0.0))


def test_rigid_body_transfer_with_phase_and_derivatives():
    """Stern point x = -60 m, y = 10 m, z = 0; w = 0.6 rad/s (synthetic).

    heave 0.5 m/m at 0 deg; roll 1.0 deg/m at +90 deg; pitch 0.5 deg/m at -90 deg.
    roll  = 0.0174533 i rad/m ; pitch = -0.0087266 i rad/m
    heave_pt = heave + y*roll - x*pitch
             = 0.5 + 10*(0.0174533 i) + 60*(-0.0087266 i)
             = 0.5 + 0.174533 i - 0.523599 i = 0.5 - 0.349066 i m/m
    |heave_pt| = sqrt(0.25 + 0.121847) = 0.609793 m/m, phase = atan2(-0.349066, 0.5) = -34.920 deg
    velocity RAO     = 0.6  * 0.609793 = 0.365876 m/s per m
    acceleration RAO = 0.36 * 0.609793 = 0.219525 m/s^2 per m
    (This repository's sign is heave + y*roll - x*pitch for x forward, y port,
    pitch positive bow down; with y starboard and pitch bow up it reads
    heave - y*roll + x*pitch, the same physics.)
    """
    vessel = _one_frequency_vessel(0.5, 1.0, 0.5, 90.0, -90.0)
    out = crane_tip_raos(vessel, CraneTipConfig(-60.0, 10.0, 0.0), derivatives=True)
    heave = out["heave"]
    assert heave["amplitude"][0, 0] == pytest.approx(0.609793, rel=1e-6)
    assert heave["phase"][0, 0] == pytest.approx(-34.920, abs=1e-3)
    assert heave["velocity_amplitude"][0, 0] == pytest.approx(0.365876, rel=1e-5)
    assert heave["acceleration_amplitude"][0, 0] == pytest.approx(0.219525, rel=1e-5)
    assert heave["velocity_phase"][0, 0] == pytest.approx(-34.920 + 90.0, abs=1e-3)


def test_derivatives_absent_by_default():
    vessel = _one_frequency_vessel(0.5, 1.0, 0.5, 90.0, -90.0)
    assert set(crane_tip_raos(vessel)["heave"]) == {"amplitude", "phase"}


@pytest.fixture
def box_case():
    """Box wave spectrum S = 1 m^2 s/rad on 0.5-0.7 rad/s, RAO 0.5 m/m.

    m_k = 0.25 * (0.7^(k+1) - 0.5^(k+1)) / (k+1):
    m0 = 0.0500000, m2 = 0.0181667, m4 = 0.0068410, m6 = 0.0026622 (units m^2 s^-k).
    """
    omega = np.linspace(0.5, 0.7, 20001)
    return omega, np.full_like(omega, 0.5), np.ones_like(omega)


def test_response_statistics_box_spectrum_hand_case(box_case):
    """Significant single amplitude = 2 sqrt(m), MPM = sigma sqrt(2 ln N), N = T / Tz.

    displacement: sig = 2 sqrt(0.05) = 0.447214 m; Tz = 2 pi sqrt(m0/m2) = 10.4238 s;
      N = 10800 / 10.4238 = 1036.09; MPM = 0.223607 * sqrt(2 ln 1036.09) = 0.833259 m
    velocity (moments m2, m4, m6): sig = 2 sqrt(0.0181667) = 0.269568 m/s;
      Tz = 2 pi sqrt(m2/m4) = 10.2390 s; N = 1054.79; MPM = 0.502911 m/s
    acceleration (moments m4, m6, m8): sig = 2 sqrt(0.006841) = 0.165421 m/s^2;
      Tz = 2 pi sqrt(m4/m6) = 10.0721 s; N = 1072.27; MPM = 0.308977 m/s^2
    """
    omega, rao, s_wave = box_case
    out = response_statistics(rao, omega, s_wave, duration_s=10800.0)
    assert out["moments"]["m0"] == pytest.approx(0.05, rel=1e-6)
    assert out["moments"]["m2"] == pytest.approx(0.0181667, rel=1e-5)
    assert out["moments"]["m4"] == pytest.approx(0.006841, rel=1e-5)
    d, v, a = out["displacement"], out["velocity"], out["acceleration"]
    assert d["significant"] == pytest.approx(0.447214, rel=1e-5)
    assert d["tz_s"] == pytest.approx(10.4238, rel=1e-5)
    assert d["mpm"] == pytest.approx(0.833259, rel=1e-5)
    assert v["significant"] == pytest.approx(0.269568, rel=1e-5)
    assert v["mpm"] == pytest.approx(0.502911, rel=1e-5)
    assert a["significant"] == pytest.approx(0.165421, rel=1e-5)
    assert a["tz_s"] == pytest.approx(10.0721, rel=1e-5)
    assert a["mpm"] == pytest.approx(0.308977, rel=1e-5)


def test_jonswap_statistics_match_significant_helpers():
    """point_motion_statistics uses the same JONSWAP and moments as the existing helpers."""
    omega = np.linspace(0.2, 2.0, 1801)
    rao = 1.0 / np.sqrt((1 - (omega / 0.6) ** 2) ** 2 + (0.4 * omega / 0.6) ** 2)
    out = point_motion_statistics(rao, 2.0, 9.0, omega)
    sig_a = crane_tip_significant_acceleration(rao, 2.0, 9.0, omega)
    assert out["acceleration"]["significant"] == pytest.approx(sig_a, rel=1e-12)
    assert out["acceleration"]["significant"] == pytest.approx(
        2 * np.sqrt(out["moments"]["m4"]), rel=1e-12)
    assert out["displacement"]["mpm"] > out["displacement"]["significant"]


def test_zero_response_gives_zero_statistics(box_case):
    """A point with no response (e.g. pitch in exact beam seas) reports 0, not an error."""
    omega, _, s_wave = box_case
    out = response_statistics(np.zeros_like(omega), omega, s_wave)
    for name in ("displacement", "velocity", "acceleration"):
        assert out[name]["significant"] == 0.0
        assert out[name]["mpm"] == 0.0


def test_response_statistics_rejects_bad_duration(box_case):
    omega, rao, s_wave = box_case
    with pytest.raises(ValueError):
        response_statistics(rao, omega, s_wave, duration_s=0.0)
