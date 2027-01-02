"""Follow-up to #8111 (after-merge read): exact limits, missing thickness, footprint order.

Hand arithmetic is in the comments; every value was worked by hand first.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.structural import equipment_support as es
from digitalmodel.structural import rack_floor_load as rfl

f = es.rack_floor_load_screen
g = rfl.rack_floor_load_screen
FP = {"width": 0.6, "depth": 1.2}


# --- 1. exact limits ---------------------------------------------------------

@pytest.mark.parametrize("thick,flag", [(0.209, True), (0.21, False), (0.211, False)])
def test_thickness_on_span_over_20_limit(thick, flag):
    # h_min = 4.2 / 20 = 0.21 m (float 0.21000000000000002). Loads: 12 / 1.8 / 20 = 0.333,
    # 12 / 0.72 / 20 = 0.833, leg 3 / 4.45 = 0.674, all below 1.
    r = f(12, FP, 3, 4.2, 20, thick, concentrated_load_allowance_kn=4.45)
    assert r["deflection_check_needed"] is flag
    assert r["detailed_analysis_needed"] is flag


@pytest.mark.parametrize("thick,flag", [(0.359, True), (0.36, False), (0.361, False)])
def test_thickness_on_limit_at_80000_psi(thick, flag):
    # 6 / 20 x (0.4 + 80,000 / 100,000) = 0.3 x 1.2 = 0.36 m
    r = f(12, FP, 3, 6, 20, thick, fy_psi=80000, concentrated_load_allowance_kn=4.45)
    assert r["minimum_thickness_m"] == pytest.approx(0.36, rel=1e-12)
    assert r["deflection_check_needed"] is flag


@pytest.mark.parametrize("allow,flag", [(9.99, True), (10.0, False), (10.01, False)])
def test_uniform_and_footprint_on_limit(allow, flag):
    # 9 kN on width 0.6 x depth 1.5 with pitch 1.5: both pressures 9 / 0.9 = 10 kPa.
    # Leg 9 / 4 = 2.25 kN over 3 kN = 0.75; h_min 0.30 m below 0.35 m.
    r = f(9, {"width": 0.6, "depth": 1.5}, 1.5, 6, allow, 0.35, concentrated_load_allowance_kn=3)
    assert r["uniform_load_kpa"] == pytest.approx(10.0, rel=1e-12)
    assert r["leg_load_utilisation"] == pytest.approx(0.75, rel=1e-12)
    assert r["detailed_analysis_needed"] is flag


@pytest.mark.parametrize("allow,flag", [(9.99, True), (10.0, False), (10.01, False)])
def test_footprint_alone_on_limit(allow, flag):
    # Pitch 3 m: bay 9 / 1.8 = 5 kPa (0.5 of 10); footprint 9 / 0.9 = 10 kPa.
    r = f(9, {"width": 0.6, "depth": 1.5}, 3, 6, allow, 0.35, concentrated_load_allowance_kn=3)
    assert r["uniform_utilisation"] < 0.51
    assert r["detailed_analysis_needed"] is flag


@pytest.mark.parametrize("leg_allow,flag", [(2.24, True), (2.25, False), (2.26, False)])
def test_leg_load_on_limit(leg_allow, flag):
    # Leg 9 / 4 = 2.25 kN; pressures 5 and 10 kPa against 20 kPa.
    r = f(9, {"width": 0.6, "depth": 1.5}, 3, 6, 20, 0.35, concentrated_load_allowance_kn=leg_allow)
    assert r["detailed_analysis_needed"] is flag


# --- 2. a missing thickness or leg allowance cannot clear the screen ---------

def test_missing_thickness_requires_analysis():
    r = f(12, FP, 3, 6, 20, concentrated_load_allowance_kn=4.45)
    assert r["deflection_check_needed"] is None
    assert r["limit_exceeded"] is False
    assert r["detailed_analysis_needed"] is True
    assert r["not_established"] == ["span-to-depth flag: no slab_thickness_m given"]
    thin = f(12, FP, 3, 6, 20, 0.29, concentrated_load_allowance_kn=4.45)
    assert thin["deflection_check_needed"] is True
    assert thin["limit_exceeded"] is True and thin["detailed_analysis_needed"] is True


def test_missing_leg_allowance_requires_analysis():
    r = f(12, FP, 3, 6, 20, 0.35)
    assert r["leg_load_utilisation"] is None
    assert r["limit_exceeded"] is False
    assert r["detailed_analysis_needed"] is True


def test_known_exceedance_stays_true_without_thickness():
    # 30 kN: 30 / 1.8 / 12 = 1.389 > 1
    r = f(30, FP, 3, 6, 12)
    assert r["limit_exceeded"] is True and r["detailed_analysis_needed"] is True


def test_all_inputs_given_and_within_limits_clears():
    r = f(12, FP, 3, 6, 20, 0.35, concentrated_load_allowance_kn=4.45)
    assert r["not_established"] == []
    assert r["limit_exceeded"] is False and r["detailed_analysis_needed"] is False


# --- 3. one footprint convention, distinct check names -----------------------

def test_both_screens_read_the_same_mapping_alike():
    # width 0.6, depth 1.2, pitch 3: bay 12 / (0.6 x 3) = 6.667 kPa, footprint 12 / 0.72 = 16.667 kPa.
    a = f(12, FP, 3, 6, 20, 0.35)
    b = g(12, FP, 3, 6, 20, 0.35)
    assert a["uniform_load_kpa"] == pytest.approx(12 / 1.8, rel=1e-12)
    assert b["equivalent_uniform_kpa"] == pytest.approx(a["uniform_load_kpa"], rel=1e-12)
    assert b["footprint_pressure_kpa"] == pytest.approx(a["footprint_pressure_kpa"], rel=1e-12)
    # the pair form of rack_floor_load is (depth, width)
    assert g(12, (1.2, 0.6), 3, 6, 20, 0.35)["equivalent_uniform_kpa"] == b["equivalent_uniform_kpa"]


def test_check_names_are_distinct():
    a = f(12, FP, 3, 6, 20, 0.35, concentrated_load_allowance_kn=4.45)
    b = g(12, FP, 3, 6, 20, 0.35)
    assert "concentrated_utilisation" not in a and "concentrated_utilisation" not in b
    assert a["leg_load_utilisation"] == pytest.approx(3 / 4.45, rel=1e-12)
    # 2 P / (q pitch L) = 24 / (20 x 3 x 6) = 0.0667
    assert b["concentrated_moment_utilisation"] == pytest.approx(24 / 360, rel=1e-12)


@pytest.mark.parametrize("fp", [(0.6, 1.2), [0.6, 1.2], np.array([0.6, 1.2])])
def test_equipment_screen_refuses_bare_pair(fp):
    with pytest.raises(TypeError, match="ambiguous"):
        f(12, fp, 3, 6, 20, 0.35)


@pytest.mark.parametrize("fp", [{}, {"width": 0.6}, {"depth": 1.2},
                                {"width": 0.6, "depth": 1.2, "height": 2.0},
                                {"w": 0.6, "d": 1.2}])
@pytest.mark.parametrize("screen", [f, g], ids=["equipment_support", "rack_floor_load"])
def test_refuses_malformed_mapping(screen, fp):
    with pytest.raises(ValueError, match="exactly the keys"):
        screen(12, fp, 3, 6, 20, 0.35)


# --- input domain -------------------------------------------------------------

BASE = dict(rack_weight_kn=12.0, footprint_m=FP, aisle_pitch_m=3.0, slab_span_m=6.0,
            live_load_allowance_kpa=20.0, slab_thickness_m=0.35, fy_psi=60000.0,
            concentrated_load_allowance_kn=4.45)
BAD = [float("nan"), float("inf"), np.nan, None, True, np.bool_(True), 1 + 0j, "12", "1x",
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked, 0.0, -1.0,
       np.timedelta64(1, "D"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("key", ["rack_weight_kn", "aisle_pitch_m", "slab_span_m",
                                 "live_load_allowance_kpa", "slab_thickness_m", "fy_psi",
                                 "concentrated_load_allowance_kn", "width", "depth"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_refuses_bad_numbers(key, bad):
    kw = dict(BASE)
    if key in ("width", "depth"):
        kw["footprint_m"] = {**FP, key: bad}
    else:
        kw[key] = bad
    with pytest.raises((TypeError, ValueError)):
        f(**kw)


@pytest.mark.parametrize("support", [None, 1, "fixed", ""])
def test_refuses_unknown_support(support):
    with pytest.raises(ValueError, match="support"):
        f(**{**BASE, "support": support})


def test_numpy_integer_inputs_accepted():
    # 12 kN over 1 m x 2 m at 4 m pitch, span 6 m, 10 kPa, 1 m slab, 80,000 psi, 5 kN per leg:
    # bay 12 / 4 = 3 kPa (0.3), footprint 12 / 2 = 6 kPa (0.6), leg 3 / 5 = 0.6, h_min 0.36 m.
    r = f(np.int64(12), {"width": np.uint16(1), "depth": np.int8(2)}, np.int32(4), np.uint8(6),
          np.int16(10), np.int64(1), fy_psi=np.int64(80000),
          concentrated_load_allowance_kn=np.uint32(5))
    assert r["uniform_utilisation"] == pytest.approx(0.3, rel=1e-12)
    assert r["footprint_utilisation"] == pytest.approx(0.6, rel=1e-12)
    assert r["leg_load_utilisation"] == pytest.approx(0.6, rel=1e-12)
    assert r["minimum_thickness_m"] == pytest.approx(0.36, rel=1e-12)
    assert r["detailed_analysis_needed"] is False


def test_both_screens_share_one_omitted_sentinel():
    # PR #9807 merge: a second sentinel defined below the rack screen made its
    # defaults and its `is _OMITTED` tests read different objects.
    import inspect

    rack = inspect.signature(es.rack_floor_load_screen).parameters
    equip = inspect.signature(es.equipment_support_load_screen).parameters
    for p in (rack["slab_thickness_m"], rack["concentrated_load_allowance_kn"],
              equip["kz"], equip["kd"], equip["cf"], equip["projected_area_m2"]):
        assert p.default is es._OMITTED
