"""Input checks of the CALM buoy fatigue damage helpers (#7849, F3 to F5).

F3: ``history_damage`` returned 0.0 damage for a negative or NaN nominal area
and spread one cycle count over every range. F4: ``MinersRuleDamage.compute``
returned NaN for a NaN range, negative damage for a negative count and dropped
ranges without a count. F5: ``SNcurve.cycles_to_failure`` returned NaN for a
NaN range. Each now raises ValueError; the hand values below are unchanged.
"""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.marine_engineering.calm_buoy_fatigue import (
    FatigueLifeReport,
    MinersRuleDamage,
    SNcurve,
    history_damage,
)
from digitalmodel.mooring_fatigue.curves import MOORING_CURVES

STUD = MOORING_CURVES["DNVGL-OS-E301:stud_chain"]
CURVE = SNcurve("hand", 1.0e12, 3.0)


def test_history_damage_hand_value():
    # S = 10 kN x 1000 / 100 mm2 = 100 MPa; D = 1 / (aD S^-m)
    expected = 1.0 / float(STUD.cycles(np.array([100.0]))[0])
    got = history_damage(STUD, 100.0, np.array([10.0]), np.array([1.0]))
    assert got == pytest.approx(expected, rel=1e-12)


def test_miner_hand_value():
    # 2 cycles at 10 and 1 at 20: 2 x 10^3 / 1e12 + 20^3 / 1e12 = 1.0e-8
    got = MinersRuleDamage(CURVE).compute(np.array([10.0, 20.0]), np.array([2.0, 1.0]))
    assert got == pytest.approx(1.0e-8, rel=1e-12)
    assert MinersRuleDamage(CURVE).compute(np.array([]), np.array([])) == 0.0


@pytest.mark.parametrize("area", [-100.0, math.nan, math.inf, 0.0, True, np.bool_(True)])
def test_f3_history_damage_refuses_bad_area(area):
    with pytest.raises(ValueError):
        history_damage(STUD, area, np.array([10.0]), np.array([1.0]))


@pytest.mark.parametrize("ranges,counts", [
    ([10.0, 20.0, 30.0], [1.0]),
    ([10.0], [1.0, 2.0]),
    ([], [1.0]),
])
def test_f3_history_damage_refuses_mismatched_counts(ranges, counts):
    with pytest.raises(ValueError):
        history_damage(STUD, 100.0, np.array(ranges), np.array(counts))


@pytest.mark.parametrize("ranges,counts", [
    ([math.nan], [1.0]),
    ([math.inf], [1.0]),
    ([-10.0], [1.0]),
    ([10.0], [-1.0]),
    ([10.0], [math.nan]),
    ([10.0, 20.0], [1.0]),
    ([10.0], [1.0, 1.0]),
])
def test_f4_miner_refuses_bad_cycles(ranges, counts):
    with pytest.raises(ValueError):
        MinersRuleDamage(CURVE).compute(np.array(ranges), np.array(counts))


def test_f5_cycles_to_failure_refuses_nan():
    with pytest.raises(ValueError):
        CURVE.cycles_to_failure(math.nan)
    assert CURVE.cycles_to_failure(0.0) == math.inf


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), -1, math.inf, -math.inf, 1e308, None, "100", 1 + 2j,
    np.timedelta64(5, "s"), np.datetime64("2026-01-01"), np.ma.masked,
])
def test_invalid_range_cannot_report_fatigue_life(bad):
    with pytest.raises(ValueError, match="stress_range"):
        CURVE.cycles_to_failure(bad)


@pytest.mark.parametrize("stress, expected", [
    (0, math.inf), (1, 1e12), (100, 1e6), (np.int32(100), 1e6), (np.float32(100), 1e6),
])
def test_hand_curve_cycles_to_failure(stress, expected):
    # N = K / S**m with K = 1e12, m = 3: 1e12 / 100**3 = 1e6.
    assert SNcurve("hand", 1e12, 3).cycles_to_failure(stress) == expected


@pytest.mark.parametrize("bad", [
    np.ma.array([0.0], mask=[True]), np.array(["2026-01-01"], dtype="datetime64[D]"),
    np.array([True]), np.array([1 + 2j]),
])
@pytest.mark.parametrize("field", ["ranges", "counts"])
@pytest.mark.parametrize("method", ["history", "miner"])
def test_cycle_validation_precedes_float_conversion(bad, field, method):
    cycles = {"ranges": np.array([10.0]), "counts": np.array([0.5])}
    cycles[field] = bad
    with pytest.raises(ValueError, match=field):
        if method == "history":
            history_damage(STUD, 100.0, cycles["ranges"], cycles["counts"])
        else:
            MinersRuleDamage(CURVE).compute(cycles["ranges"], cycles["counts"])


@pytest.mark.parametrize("damage", [-0.1, math.nan, math.inf, -math.inf])
def test_life_report_rejects_invalid_miner_sum(damage):
    report = FatigueLifeReport(20, 3)
    assert report.build({"L1": 0})["L1"].fatigue_life_years == math.inf
    with pytest.raises(ValueError, match="damage"):
        report.build({"L1": damage})
