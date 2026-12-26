"""Review finding F15 of the drilling-riser drift-off screen (#7102).

F15: ``drift_off_screen`` returned status ``drift_off`` with a negative
``lead_time_margin_s``. The status tested ``t_limit - t_eds`` while the margin
subtracts ``t_now_s`` as well, so with t_now_s = 100 s, t_eds = 60 s and a
141.421 s time to limit the screen reported -18.579 s of margin and still
``drift_off``. The result docstring defines ``escalate`` as a non-positive EDS
window; the status now follows the reported margin.

Synthetic inputs only: watch circle 100 m (injected), acceleration
0.01 m/s^2 (force injected over a 1.0e6 kg placeholder mass).
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.drilling_riser import drift_off
from digitalmodel.drilling_riser.envelope import EnvelopeCriteria, RiserSection
from digitalmodel.drilling_riser.telemetry_inputs import DPState
from digitalmodel.subsea.mooring_analysis.models import EnvironmentalConditions

_MASS_KG = 1.0e6
_ACCEL = 0.01
_R_WATCH_M = 100.0
_T_EDS_S = 60.0


def _screen(monkeypatch, *, t_now_s, x0_m=0.0, v0_mps=0.0, r_watch_m=_R_WATCH_M):
    monkeypatch.setattr(drift_off, "watch_circle_limit",
                        lambda *a, **k: (r_watch_m, "injected_limit"))
    monkeypatch.setattr(drift_off, "environmental_force_n",
                        lambda *a: (_ACCEL * _MASS_KG, {}))
    config = {"m_eff_low_kg": _MASS_KG, "m_eff_high_kg": _MASS_KG,
              "t_eds_s": _T_EDS_S, "thrust_efficiency": 0.0}
    condition = EnvironmentalConditions(
        wave_hs=1.0, wave_tp=10.0, wave_direction=0.0, current_speed=0.1,
        current_direction=0.0, wind_speed=1.0, wind_direction=0.0)
    return drift_off.drift_off_screen(
        DPState(thrusters_online=0, total_available_thrust_n=0.0,
                total_commanded_thrust_n=0.0), condition,
        section=RiserSection(outer_diameter_m=0.5334, wall_thickness_m=0.0254),
        water_depth_m=1500.0, length_m=1500.0, tension_n=5.0e6,
        criteria=EnvelopeCriteria(2.0, 4.0, 0.67), config=config,
        x0_m=x0_m, v0_mps=v0_mps, t_now_s=t_now_s, constant_tension=True)


def test_time_to_limit_matches_hand_kinematics(monkeypatch):
    # 100 = 0.5 x 0.01 x t^2  ->  t = sqrt(20000) = 141.421 s.
    result = _screen(monkeypatch, t_now_s=0.0)
    assert result.time_to_limit_s == pytest.approx(math.sqrt(20000.0), rel=1e-12)
    assert result.status == drift_off.DRIFT_OFF
    # margin 141.421 - 60 - 0 = 81.421 s; disconnect at 0.5 x 0.01 x 81.421^2.
    assert result.lead_time_margin_s == pytest.approx(math.sqrt(20000.0) - 60.0, rel=1e-12)
    assert result.point_of_disconnect_m == pytest.approx(
        0.5 * 0.01 * (math.sqrt(20000.0) - 60.0) ** 2, rel=1e-12)


def test_positive_margin_after_elapsed_time_still_drift_off(monkeypatch):
    # margin 141.421 - 60 - 50 = 31.421 s > 0.
    result = _screen(monkeypatch, t_now_s=50.0)
    assert result.lead_time_margin_s == pytest.approx(math.sqrt(20000.0) - 110.0, rel=1e-12)
    assert result.status == drift_off.DRIFT_OFF


def test_negative_margin_escalates(monkeypatch):
    """F15: margin 141.421 - 60 - 100 = -18.579 s was reported as drift_off."""
    result = _screen(monkeypatch, t_now_s=100.0)
    assert result.lead_time_margin_s == pytest.approx(math.sqrt(20000.0) - 160.0, rel=1e-12)
    assert result.lead_time_margin_s < 0.0
    assert result.status == drift_off.ESCALATE
    # disconnect now, at the offset at t_now (F35): 0.5 x 0.01 x 100^2 = 50 m
    assert result.point_of_disconnect_m == pytest.approx(50.0, abs=1e-12)


def test_zero_margin_escalates(monkeypatch):
    """A margin of exactly 0 s is a non-positive EDS window.

    50 m at 0.01 m/s^2: t = sqrt(2 x 50 / 0.01) = 100 s; 100 - 60 - 40 = 0 s.
    """
    result = _screen(monkeypatch, t_now_s=40.0, r_watch_m=50.0)
    assert result.time_to_limit_s == 100.0
    assert result.lead_time_margin_s == 0.0
    assert result.status == drift_off.ESCALATE
