"""Review finding F16 of the drilling-riser drift-off screen (#7102).

F16: ``watch_circle_limit`` scans vessel offsets of 0 to 20 % of water depth.
When every offset of the sweep is allowable it returned the sweep end as the
watch circle and named the check that governs there, although no limit was
reached. The radius is then the end of the sweep, not a limit, and is a lower
bound on the watch circle. Now the governing limit is ``None`` and the
drift-off result records ``watch_circle_basis`` as ``sweep_end``.

Public standard-factor criteria as in ``test_drift_off.py`` (API RP 16Q
2/4 deg, API STD 2RD 0.67); synthetic riser and environment.
"""
from __future__ import annotations

import pytest

from digitalmodel.drilling_riser import drift_off
from digitalmodel.drilling_riser.envelope import EnvelopeCriteria, RiserSection
from digitalmodel.drilling_riser.operability import watch_circle_radius_m
from digitalmodel.drilling_riser.telemetry_inputs import DPState
from digitalmodel.subsea.mooring_analysis.models import EnvironmentalConditions

_CRIT = EnvelopeCriteria(2.0, 4.0, 0.67)
_SECTION = RiserSection(outer_diameter_m=0.5334, wall_thickness_m=0.0254)
_WD = 1500.0
_COND = EnvironmentalConditions(
    wave_hs=3.0, wave_tp=10.0, wave_direction=0.0, current_speed=0.3,
    current_direction=0.0, wind_speed=15.0, wind_direction=0.0)
_DP = DPState(thrusters_online=0, total_available_thrust_n=0.0, total_commanded_thrust_n=0.0)


def _limit(offsets_pct=None):
    return drift_off.watch_circle_limit(
        _COND, section=_SECTION, water_depth_m=_WD, length_m=_WD, tension_n=5.0e6,
        criteria=_CRIT, offsets_pct=offsets_pct, constant_tension=True)


def test_sweep_that_reaches_no_limit_names_no_governing_limit():
    # 0 and 0.25 % of depth are both inside the envelope at this condition
    r_watch, governing = _limit([0.0, 0.25])
    assert r_watch == pytest.approx(watch_circle_radius_m(0.25, _WD))
    assert governing is None


def test_sweep_that_reaches_a_limit_still_names_it():
    r_watch, governing = _limit()
    assert 0.0 < r_watch < 0.2 * _WD
    assert isinstance(governing, str) and governing


def _screen(monkeypatch, governing):
    monkeypatch.setattr(drift_off, "watch_circle_limit",
                        lambda *a, **k: (300.0, governing))
    return drift_off.drift_off_screen(
        _DP, _COND, section=_SECTION, water_depth_m=_WD, length_m=_WD, tension_n=5.0e6,
        criteria=_CRIT, constant_tension=True)


def test_screen_records_sweep_end_basis_when_no_limit_is_reached(monkeypatch):
    result = _screen(monkeypatch, None)
    assert result.governing_limit is None
    assert result.provenance["watch_circle_basis"] == "sweep_end"


def test_screen_records_limit_basis_when_a_limit_governs(monkeypatch):
    result = _screen(monkeypatch, "flexjoint_angle")
    assert result.governing_limit == "flexjoint_angle"
    assert result.provenance["watch_circle_basis"] == "limit"
