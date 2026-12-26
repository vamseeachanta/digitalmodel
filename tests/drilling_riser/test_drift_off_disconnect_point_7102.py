"""Review finding F46 of the drilling-riser drift-off screen (#7102).

F46: when ``drift_off_screen`` escalated because the elapsed time ``t_now_s``
made the lead-time margin non-positive, it reported the point of disconnect
as ``x0_m``. ``x0_m`` is the offset at thruster loss, and the margin counts
time from that moment, so at ``t_now_s`` the vessel is at
``x0 + v0 t_now + a t_now^2 / 2``. Escalate means disconnect now, so the
point of disconnect is that offset, flagged when it is at or past the watch
circle. The same holds for a vessel already over the limit at thruster loss.

Synthetic inputs only: watch circle 100 m (injected), acceleration
0.01 m/s^2 (force injected over a 1.0e6 kg placeholder mass), EDS 60 s.
"""
from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.drilling_riser import drift_off
from digitalmodel.drilling_riser.envelope import EnvelopeCriteria, RiserSection
from digitalmodel.drilling_riser.telemetry_inputs import DPState
from digitalmodel.subsea.mooring_analysis.models import EnvironmentalConditions

_MASS_KG = 1.0e6
_ACCEL = 0.01
_R_WATCH_M = 100.0
_T_EDS_S = 60.0
_CONFIG = {"m_eff_low_kg": _MASS_KG, "m_eff_high_kg": _MASS_KG,
           "t_eds_s": _T_EDS_S, "thrust_efficiency": 0.0}
_PAST = "point_of_disconnect_past_watch_circle"


def _screen(monkeypatch, *, config=None, criteria=(2.0, 4.0, 0.67), thrust=0.0,
            r_watch_m=_R_WATCH_M, force_n=_ACCEL * _MASS_KG, **kw):
    monkeypatch.setattr(drift_off, "watch_circle_limit",
                        lambda *a, **k: (r_watch_m, "injected_limit"))
    monkeypatch.setattr(drift_off, "environmental_force_n", lambda *a: (force_n, {}))
    condition = EnvironmentalConditions(
        wave_hs=1.0, wave_tp=10.0, wave_direction=0.0, current_speed=0.1,
        current_direction=0.0, wind_speed=1.0, wind_direction=0.0)
    args = {"water_depth_m": 1500.0, "length_m": 1500.0, "tension_n": 5.0e6,
            "x0_m": 0.0, "v0_mps": 0.0, "t_now_s": 0.0, "constant_tension": True}
    args.update(kw)
    return drift_off.drift_off_screen(
        DPState(thrusters_online=0, total_available_thrust_n=thrust,
                total_commanded_thrust_n=0.0), condition,
        section=RiserSection(outer_diameter_m=0.5334, wall_thickness_m=0.0254),
        criteria=EnvelopeCriteria(*criteria),
        config=dict(_CONFIG) if config is None else config, **args)


def test_escalate_on_elapsed_time_reports_offset_now(monkeypatch):
    # t = sqrt(2 x 100 / 0.01) = 141.421 s; margin 141.421 - 60 - 100 = -18.579 s.
    # Offset at 100 s: 0.5 x 0.01 x 100^2 = 50.000 m (main reported 0.0, x0).
    result = _screen(monkeypatch, t_now_s=100.0)
    assert result.status == drift_off.ESCALATE
    assert result.lead_time_margin_s == pytest.approx(math.sqrt(20000.0) - 160.0, rel=1e-12)
    assert result.point_of_disconnect_m == pytest.approx(50.0, abs=1e-12)
    assert result.provenance[_PAST] is False


def test_escalate_with_start_velocity(monkeypatch):
    # 90 = 0.5 t + 0.005 t^2 -> t = (-100 + sqrt(82000)) / 2 = 93.178 s;
    # margin 93.178 - 60 - 40 = -6.822 s. Offset at 40 s:
    # 10 + 0.5 x 40 + 0.005 x 40^2 = 10 + 20 + 8 = 38.000 m.
    result = _screen(monkeypatch, x0_m=10.0, v0_mps=0.5, t_now_s=40.0)
    assert result.time_to_limit_s == pytest.approx((-100.0 + math.sqrt(82000.0)) / 2.0, rel=1e-12)
    assert result.status == drift_off.ESCALATE
    assert result.point_of_disconnect_m == pytest.approx(38.0, abs=1e-12)


def test_escalate_past_the_watch_circle_is_flagged(monkeypatch):
    # Offset at 200 s: 0.5 x 0.01 x 200^2 = 200 m, past the 100 m circle.
    result = _screen(monkeypatch, t_now_s=200.0)
    assert result.point_of_disconnect_m == pytest.approx(200.0, abs=1e-12)
    assert result.provenance[_PAST] is True
    # At t_now = t_limit the vessel is on the circle: 0.5 x 0.01 x 20000 = 100 m.
    on_circle = _screen(monkeypatch, t_now_s=math.sqrt(20000.0))
    assert on_circle.point_of_disconnect_m == pytest.approx(100.0, rel=1e-12)


def test_already_over_the_limit_reports_offset_now(monkeypatch):
    # x0 = 120 m > 100 m: offset at 10 s is 120 + 0.5 x 0.01 x 10^2 = 120.5 m.
    result = _screen(monkeypatch, x0_m=120.0, t_now_s=10.0)
    assert result.status == drift_off.ESCALATE
    assert result.lead_time_margin_s == -70.0
    assert result.point_of_disconnect_m == pytest.approx(120.5, abs=1e-12)
    assert result.provenance[_PAST] is True


def test_t_now_zero_results_are_unchanged(monkeypatch):
    # With t_now = 0 the offset now is x0, so the escalate values of main stay.
    over = _screen(monkeypatch, x0_m=120.0)
    assert over.point_of_disconnect_m == 120.0
    # x0 = 90 m: t = sqrt(2 x 10 / 0.01) = 44.721 s < 60 s EDS: disconnect at x0.
    short = _screen(monkeypatch, x0_m=90.0)
    assert short.time_to_limit_s == pytest.approx(math.sqrt(2000.0), rel=1e-12)
    assert short.status == drift_off.ESCALATE and short.point_of_disconnect_m == 90.0
    drift = _screen(monkeypatch)
    assert drift.status == drift_off.DRIFT_OFF and drift.provenance[_PAST] is False
    held = _screen(monkeypatch, force_n=1.0, thrust=10.0, config=dict(_CONFIG, thrust_efficiency=1.0))
    assert held.status == drift_off.STATION_HELD and held.provenance[_PAST] is False


def test_numpy_integer_inputs_match_floats(monkeypatch):
    result = _screen(monkeypatch, x0_m=np.int64(0), v0_mps=np.int32(0), t_now_s=np.int64(100))
    assert result.point_of_disconnect_m == pytest.approx(50.0, abs=1e-12)
    assert type(result.point_of_disconnect_m) is float


def test_offset_overflow_is_refused(monkeypatch):
    # 0.5 x 0.01 x (1e200)^2 leaves the float range: ValueError, not inf.
    with pytest.raises(ValueError, match="offset at t_now_s"):
        _screen(monkeypatch, t_now_s=1e200)


_BAD = [True, np.bool_(True), np.timedelta64(5, "s"), np.ma.masked, None,
        float("nan"), float("inf"), complex(1.0, 0.0), datetime.timedelta(seconds=5),
        datetime.datetime(2026, 1, 1), np.datetime64("2026-01-01"), "5", np.array([5.0])]


@pytest.mark.parametrize("bad", _BAD, ids=lambda b: type(b).__name__ + repr(b)[:12])
@pytest.mark.parametrize("name", ["x0_m", "v0_mps", "t_now_s", "water_depth_m",
                                  "length_m", "tension_n"])
def test_scalar_inputs_refuse_non_real_values(monkeypatch, name, bad):
    with pytest.raises((TypeError, ValueError)):
        _screen(monkeypatch, **{name: bad})


@pytest.mark.parametrize("bad", [b for b in _BAD if b is not None],
                         ids=lambda b: type(b).__name__ + repr(b)[:12])
def test_bottom_tension_and_criteria_refuse_non_real_values(monkeypatch, bad):
    with pytest.raises((TypeError, ValueError)):
        _screen(monkeypatch, bottom_tension_n=bad, constant_tension=False)
    with pytest.raises((TypeError, ValueError)):
        _screen(monkeypatch, criteria=(2.0, 4.0, bad))


@pytest.mark.parametrize("key", sorted(_CONFIG))
def test_config_missing_or_boolean_key_is_refused(monkeypatch, key):
    missing = {k: v for k, v in _CONFIG.items() if k != key}
    with pytest.raises(TypeError, match=key):
        _screen(monkeypatch, config=missing)
    with pytest.raises((TypeError, ValueError), match=key):
        _screen(monkeypatch, config=dict(_CONFIG, **{key: True}))


def test_empty_config_is_refused_not_read_as_default(monkeypatch):
    with pytest.raises(TypeError, match="m_eff_low_kg"):
        _screen(monkeypatch, config={})
