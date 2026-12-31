"""Drift-off kinematics with a caller-supplied watch circle and force (aceengineer-website#843).

``drift_off_kinematics`` is the part of ``drift_off_screen`` after the watch circle and
the environmental force are known: x(t) = x0 + v0 t + a t^2 / 2 with
a = (F_env - eta T) / m_eff. It lets a Deckhand tool port the kinematics without the
riser envelope and the mooring force model.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.drilling_riser.drift_off import (
    DRIFT_OFF,
    ESCALATE,
    STATION_HELD,
    drift_off_kinematics,
    drift_off_screen,
)
from digitalmodel.drilling_riser.envelope import EnvelopeCriteria, RiserSection
from digitalmodel.drilling_riser.telemetry_inputs import DPState
from digitalmodel.subsea.mooring_analysis.models import EnvironmentalConditions


def test_w2006_constructed_case_by_hand():
    # Constructed benchmark W2006 (tests/drilling_riser/fixtures/drift_off_constructed_benchmark.json):
    # limit 113.2 m, a = 0.003652 m/s2 (36,520 N on 1.0e7 kg), EDS 45 s, from rest.
    # t = sqrt(2 x 113.2 / 0.003652) = 248.98 s (printed 249 s); margin 248.98 - 45 = 203.98 s
    # (printed 204 s); disconnect at 0.5 x 0.003652 x 203.98^2 = 75.98 m.
    result = drift_off_kinematics(
        r_watch_m=113.2, f_env_n=36_520.0, m_eff_kg=1.0e7, t_eds_s=45.0)
    t = math.sqrt(2.0 * 113.2 / 0.003652)
    assert result.status == DRIFT_OFF
    assert result.time_to_limit_s == pytest.approx(t, rel=1e-12)
    assert result.time_to_limit_s == pytest.approx(248.98, abs=0.01)
    assert result.lead_time_margin_s == pytest.approx(t - 45.0, rel=1e-12)
    assert result.point_of_disconnect_m == pytest.approx(0.5 * 0.003652 * (t - 45.0) ** 2, rel=1e-12)
    assert result.point_of_disconnect_m == pytest.approx(75.98, abs=0.01)
    assert result.f_net_n == 36_520.0


def test_thrust_credit_and_station_held():
    # 50 % of 80 kN surviving thrust against 40 kN: net 0 N, station held.
    held = drift_off_kinematics(r_watch_m=60.0, f_env_n=40_000.0, surviving_thrust_n=80_000.0,
                                thrust_efficiency_frac=0.5, m_eff_kg=5.0e7, t_eds_s=60.0)
    assert held.status == STATION_HELD
    assert math.isinf(held.time_to_limit_s) and math.isinf(held.lead_time_margin_s)
    assert held.point_of_disconnect_m == 60.0


def test_escalate_when_over_the_limit_or_eds_does_not_fit():
    over = drift_off_kinematics(r_watch_m=20.0, f_env_n=1.0e5, m_eff_kg=5.0e7, t_eds_s=60.0,
                                x0_m=25.0, t_now_s=10.0)
    assert (over.status, over.time_to_limit_s, over.point_of_disconnect_m,
            over.lead_time_margin_s) == (ESCALATE, 0.0, 25.0, -70.0)
    # a = 2e-3 m/s2, 4 m left from x0 16 m, v0 0.1 m/s: t = (-0.1 + sqrt(0.01 + 0.016)) / 0.002
    # = 30.990 s, below the 60 s EDS.
    late = drift_off_kinematics(r_watch_m=20.0, f_env_n=1.0e5, m_eff_kg=5.0e7, t_eds_s=60.0,
                                x0_m=16.0, v0_mps=0.1)
    assert late.status == ESCALATE
    assert late.time_to_limit_s == pytest.approx((-0.1 + math.sqrt(0.026)) / 0.002, rel=1e-12)
    assert late.lead_time_margin_s == pytest.approx(late.time_to_limit_s - 60.0, rel=1e-12)


@pytest.mark.parametrize("kwargs", [
    dict(r_watch_m=-1.0), dict(r_watch_m=math.nan), dict(f_env_n=0.0), dict(m_eff_kg=0.0),
    dict(t_eds_s=0.0), dict(thrust_efficiency_frac=1.5), dict(surviving_thrust_n=-1.0),
    dict(t_now_s=-1.0), dict(x0_m=math.inf), dict(v0_mps=math.nan),
])
def test_impossible_inputs_are_refused_by_name(kwargs):
    base = dict(r_watch_m=50.0, f_env_n=1.0e5, m_eff_kg=5.0e7, t_eds_s=60.0)
    name = next(iter(kwargs))
    with pytest.raises(ValueError, match=name):
        drift_off_kinematics(**{**base, **kwargs})


def test_screen_equals_kinematics_on_its_own_watch_circle_and_force():
    cond = EnvironmentalConditions(wave_hs=3.0, wave_tp=10.0, wave_direction=0.0,
                                   current_speed=0.3, current_direction=0.0,
                                   wind_speed=15.0, wind_direction=0.0)
    config = {"vessel": {"length_m": 230.0, "beam_m": 42.0, "draft_m": 12.0,
                         "displacement_t": 90_000.0, "windage_area_m2": 4_000.0},
              "m_eff_low_kg": 9.0e7, "m_eff_high_kg": 1.3e8, "t_eds_s": 45.0,
              "thrust_efficiency": 0.2}
    screen = drift_off_screen(
        DPState(total_available_thrust_n=2.0e5), cond,
        section=RiserSection(outer_diameter_m=0.5334, wall_thickness_m=0.0254),
        water_depth_m=1500.0, length_m=1500.0, tension_n=5.0e6,
        criteria=EnvelopeCriteria(2.0, 4.0, 0.67), config=config, x0_m=5.0, v0_mps=0.05,
        constant_tension=True)
    kin = drift_off_kinematics(
        r_watch_m=screen.r_watch_m, f_env_n=screen.f_env_n, surviving_thrust_n=2.0e5,
        thrust_efficiency_frac=0.2, m_eff_kg=9.0e7, t_eds_s=45.0, x0_m=5.0, v0_mps=0.05)
    assert kin.status == screen.status
    for name in ("time_to_limit_s", "point_of_disconnect_m", "lead_time_margin_s", "f_net_n"):
        assert getattr(kin, name) == getattr(screen, name)
