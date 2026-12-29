"""Synthetic load, motion and capability counterexamples."""

from dataclasses import replace
from datetime import datetime, timedelta
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.installation import loadout_workflow as w, motion_accelerations as motion
from digitalmodel.marine_ops.installation.models import (
    CraneCurve, InstallationCase, InstallationCriteria, Structure,
)
from digitalmodel.marine_ops.installation.shore_approach import recommend_method
from digitalmodel.marine_ops.installation.sling_equal_strain import equal_sling_tension
from digitalmodel.marine_ops.installation.splash_zone import (
    splash_zone_assessment, varying_buoyancy_force,
)
from digitalmodel.marine_ops.installation.vessel_suitability import LiftRequirement, _dp_int, assess_vessel
from digitalmodel.marine_ops.installation.weather_downtime import Activity, HourlyCampaign
from digitalmodel.marine_ops.vessel_db import wed_adapter
from digitalmodel.marine_ops.vessel_db.confidence import ConfidenceTier


@pytest.fixture
def weak_promotion():
    # NumPy 1.x opt-in for dtype-preserving scalar powers (NEP 50).
    if np.lib.NumpyVersion(np.__version__) >= "2.0.0":
        yield
        return
    previous = np._get_promotion_state()
    try:
        np._set_promotion_state("weak")
        yield
    finally:
        np._set_promotion_state(previous)


def test_rule_length_square(weak_promotion):
    barge = replace(w.SAMPLE_BARGE, rule_length_m=np.int16(200))
    args = dict(w.SAMPLE_INPUTS, hull_length_m=204, tank_lcg_m=[15, 189])
    report = w.loadout_report(barge, w.SAMPLE_SECTION, title="test", **args)
    # Sample rule basis with C1 = 9.75 and L² = 40000 m².
    assert "19.305" in report and "**FAIL**" in report


def test_chart_bounds():
    curve = CraneCurve(np.array([10, 20]), np.array([100, 50]), 100)
    with pytest.raises(ValueError):
        curve.capacity_at_radius(35)


def test_chart_pairs():
    curve = CraneCurve(np.array([30, 20, 10]), np.array([40, 60, 100]), 100)
    assert curve.capacity_at_radius(25) == 50
    curve.radii_m[0] = 20
    with pytest.raises(ValueError):
        curve.capacity_at_radius(20)


def test_hook_limit():
    assert CraneCurve(np.array([10, 20]), np.array([100, 50]), 60).capacity_at_radius(12) == 60


def test_signed_lever():
    result = motion.harmonic_accelerations(
        {"p": (np.uint8(10), 0, 0)}, centre_m=(np.uint8(100), 0, 0),
        pitch_deg=motion.Harmonic(5, 10),
    )
    assert result["p"].vertical_m_s2 == pytest.approx(-90 * (np.pi / 5)**2 * np.pi / 36)


def test_roll_period_square(weak_promotion):
    design = motion.ABSDesign(200, 32, 2, 20, np.int8(20), 5, 10, (100, 0, 0))
    case = motion.abs_accelerations({"p": (100, 10, 20)}, design)["p"].roll_heave
    assert case.transverse_g == pytest.approx(1.2012 * np.sin(np.deg2rad(20)) + 0.0701)


def test_box_bound():
    box = Structure("box", 2, 2, 2, 10000, displaced_volume_m3=10)
    with pytest.raises(ValueError, match="displaced_volume"):
        box.submerged_weight_N()


def test_entry_slam():
    plate = Structure("plate", 6, 4, 0.1, 5000)
    case = InstallationCase(plate, None, InstallationCriteria(), 0, 8)
    result = splash_zone_assessment(case, 0, 1)
    assert result.min_crane_load_N == pytest.approx(5000 * 9.80665 - 61500)
    assert result.details["snap_risk"]


def test_open_frame():
    frame = Structure("frame", 6, 4, 2, 50000, displaced_volume_m3=8)
    case = InstallationCase(frame, None, InstallationCriteria(), 0, 8)
    assert splash_zone_assessment(case, 0, 0).min_crane_load_N == pytest.approx(450125.235)
    assert splash_zone_assessment(case, 0, 0, 2).varying_buoyancy_N == pytest.approx(4100 * 9.80665)


def test_separate_cranes(monkeypatch):
    fields = dict(main_crane_capacity_t=200, main_crane_reach_m=10,
                  aux_crane_capacity_t=100, aux_crane_reach_m=30)
    record = SimpleNamespace(raw_fields=fields, name="test", owner_operator="", vessel_type="")
    monkeypatch.setattr(wed_adapter, "construction_vessels", lambda: [record])
    info = wed_adapter.construction_crane_vessels()["test"]
    result = assess_vessel("test", info, LiftRequirement(120, 20, 1.2))
    assert not result.defensible and result.confidence == ConfidenceTier.GAP
    assert assess_vessel("test", info, LiftRequirement(80, 30, 1.2)).swl_at_radius_te == 100


def test_unsupported_reach():
    info = dict(source="curated", crane_curve=CraneCurve(np.array([10, 30]), np.array([200, 100]), 200))
    result = assess_vessel("test", info, LiftRequirement(80, 50, 1.2))
    assert not result.defensible and result.confidence == ConfidenceTier.GAP


def test_dp_designation():
    info = dict(source="curated", dp_class="3 thrusters, DP2",
                crane_curve=CraneCurve(np.array([10, 30]), np.array([200, 100]), 200))
    assert not assess_vessel("test", info, LiftRequirement(80, 30, 1.2, 3)).defensible


@pytest.mark.parametrize("level", [2, 3])
def test_dp_decimal_from_fleet(monkeypatch, level):
    fields = dict(main_crane_capacity_t=2000, main_crane_reach_m=48, dp_class=f"{level}.0")
    record = SimpleNamespace(raw_fields=fields, name="test", owner_operator="", vessel_type="")
    monkeypatch.setattr(wed_adapter, "construction_vessels", lambda: [record])
    info = wed_adapter.construction_crane_vessels()["test"]
    result = assess_vessel("test", info, LiftRequirement(1200, 48, 1.2, level))
    # 2000 / (1200 * 1.2) > 1 and DP margin = 1. Both cited fields score 0.85.
    assert result.defensible and result.score == 85


def test_dp_integral_class_only():
    for level in range(4):
        for value in (np.int32(level), float(level), f" {level}.00 ", f"DP class {level}.0"):
            assert _dp_int(value) == level
    assert _dp_int("3 thrusters, DP2") == 2
    assert _dp_int("Lloyd's Class 3") == 3
    for bad in ("DP3 / Class 2", "DP2 DP3", "3 thrusters", "DP2.5", "2.00000000000000001",
                "3.0x", "3.0.0", "4.0", -1, 2.5, True, np.bool_(True), np.ma.masked,
                np.nan, np.inf, None, 2 + 0j, datetime.min, timedelta(days=2),
                np.timedelta64(2, "D"), np.datetime64("2020-01-01")):
        assert _dp_int(bad) is None


@pytest.mark.parametrize("flag", ["False", np.nan])
def test_slope_requires_true(flag):
    trench = dict(slope_stable=flag, cover_m=1, lowering_end_reaction_kn=1, lowering_stress_mpa=1)
    result = recommend_method(surface_disturbance_allowed=True, required_cover_m=1,
                              allowable_stress_mpa=100, trench=trench)
    assert result["recommended_method"] is None


def test_impossible_cosine():
    with pytest.raises(ValueError, match="cosine"):
        equal_sling_tension(100, [1.2, 1.2])


def test_boolean_height():
    hs = pd.Series([False, 0.7], index=pd.date_range("2026-01-01", periods=2, freq="h"))
    with pytest.raises(ValueError, match="Hs"):
        HourlyCampaign(hs, [Activity("lift", 1, 1)])


@pytest.mark.parametrize("volume", [10, -1, np.nan, np.inf, True, None, 1 + 0j,
                                    np.timedelta64(1, "s"), np.ma.masked, "4"])
def test_varying_buoyancy_volume_domain(volume):
    box = Structure("box", 2, 2, 2, 10000, displaced_volume_m3=volume)
    if volume is None:
        # Omitted displacement: the 2 x 2 m waterplane, 1025 * 9.80665 * 4 * 1 N.
        assert varying_buoyancy_force(box, 1) == pytest.approx(40207.265)
        return
    with pytest.raises((TypeError, ValueError)):
        varying_buoyancy_force(box, 1)
    with pytest.raises((TypeError, ValueError)):
        box.submerged_weight_N()


def test_varying_buoyancy_given_volume():
    frame = Structure("frame", 2, 2, 2, 10000, displaced_volume_m3=np.int32(4))
    # 4 m3 over 2 m height: 2 m2; 1025 * 9.80665 * 2 * 1 = 20103.6325 N.
    assert varying_buoyancy_force(frame, np.int32(1)) == pytest.approx(20103.6325)
    for bad in (True, np.nan, -1, None, "1"):
        with pytest.raises((TypeError, ValueError)):
            varying_buoyancy_force(frame, bad)
