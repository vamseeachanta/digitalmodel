"""
ABOUTME: Tests for Stroud parachute sizing chart logic
ABOUTME: WRK-1362 — single vs dual threshold, model lookup by weight and speed
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.parachute.stroud_sizing import (
    StroudRecommendation,
    recommend_stroud_chute,
)

# Stroud Safety drag chute sizing chart (2013), also the 2017 catalogue p. 6:
# https://quartermax.com/content/StroudSizingChart-Chute-2013.pdf


@pytest.mark.parametrize("weight, speed, model", [
    (2900, 140, "420"),           # 410/420 edge 2700 lb, 420/430 edge 3200 lb at 140 mph
    (2700, 140, "410"),           # on the 410/420 edge: assumed priority for 410
    (1500, 150, "400"),           # 400 edge 1500 lb at 150 mph
    (1000, 175, "420"),           # 170-180 mph column below 2550 lb
    (2600, 175, "430 Std. 32"),   # above the 2550 lb edge at 175 mph
    (2900, 195, "430 Std. 32"),   # whole chart height above 180 mph
    (3600, 130, "430 Std. 32"),   # above the 3400 lb edge at 130 mph
])
def test_single_regions(weight, speed, model):
    rec = recommend_stroud_chute(weight, speed)
    assert (rec.config, rec.model) == ("single", model)


@pytest.mark.parametrize("weight, speed, model", [
    (2700, 200, "430-30 Pro-Mod"),
    (3600, 200, "430-30 Pro-Mod"),
    (3600, 220, "430-30 Pro-Mod"),    # 430-30 edge 4000 - 20 x 20 = 3600 lb
    (2500, 210, "430-24 Pro Stock"),
    (3000, 240, "430-28"),            # 430-28 edge 3200 lb at 240 mph
    (3100, 260, "430-26"),            # 430-26 edge 3142.857 lb at 260 mph
    (2000, 300, "450 / 470"),
])
def test_dual_regions(weight, speed, model):
    rec = recommend_stroud_chute(weight, speed)
    assert (rec.config, rec.model) == ("dual", model)


@pytest.mark.parametrize("weight, speed", [
    (3600, 250),   # above 430-28 (3000 lb) in the unlabelled wedge (edge 3285.714 lb)
    (3700, 220),   # above the 430-30 edge of 3600 lb
    (3200, 260),   # above the 430-26 edge of 3142.857 lb
    (2600, 300),   # above the 450 / 470 region
])
def test_no_chart_model(weight, speed):
    with pytest.raises(ValueError, match="not established"):
        recommend_stroud_chute(weight, speed)


@pytest.mark.parametrize("weight, speed", [
    (999, 150), (4001, 150), (2000, 129), (2000, 321),
    (math.nan, 150), (2000, math.inf), (None, 150), (True, 150), (np.bool_(True), 150),
    ("2000", 150), (2000, np.timedelta64(150, "s")), (2000 + 1j, 150),
])
def test_bad_inputs(weight, speed):
    with pytest.raises((ValueError, TypeError)):
        recommend_stroud_chute(weight, speed)


# Assumed piecewise-linear edges. Pin each vertex and one pound
# above it, including the breaks in slope of the 410 and 420 regions.
@pytest.mark.parametrize("speed, weight, on_edge, above", [
    (130, 1700, "400", "410"),
    (170, 1300, "400", "410"),
    (130, 2900, "410", "420"),
    (160, 2300, "410", "420"),
    (170, 2200, "410", "420"),
    (130, 3400, "420", "430 Std. 32"),
    (170, 2600, "420", "430 Std. 32"),
    (180, 2500, "420", "430 Std. 32"),
    (199, 4000, "430 Std. 32", None),
    (200, 2500, "430-24 Pro Stock", "430-30 Pro-Mod"),
    (215, 2500, "430-24 Pro Stock", "430-30 Pro-Mod"),
    (200, 4000, "430-30 Pro-Mod", None),
    (220, 3600, "430-30 Pro-Mod", None),
    (230, 3400, "430-30 Pro-Mod", None),
    (240, 3200, "430-28", None),
    (250, 3000, "430-28", "430-26"),
    (250, 23000 / 7, "430-26", None),
    (270, 3000, "430-26", None),
    (300, 2500, "450 / 470", None),
    (320, 2500, "450 / 470", None),
])
def test_assumed_weight_edges(speed, weight, on_edge, above):
    assert recommend_stroud_chute(weight, speed).model == on_edge
    if above is None:
        with pytest.raises(ValueError):
            recommend_stroud_chute(weight + 1, speed)
    else:
        assert recommend_stroud_chute(weight + 1, speed).model == above


@pytest.mark.parametrize("speed, weight, at_limit, faster", [
    (170, 1200, "400", "420"),
    (170, 2000, "410", "420"),
    (180, 1200, "420", "430 Std. 32"),
    (215, 1200, "430-24 Pro Stock", "430-30 Pro-Mod"),
    (230, 1200, "430-30 Pro-Mod", "430-28"),
    (250, 1200, "430-28", "430-26"),
    (270, 1200, "430-26", "450 / 470"),
])
def test_assumed_speed_ties(speed, weight, at_limit, faster):
    # Both adjacent models cover the endpoint. The earlier
    # row wins only up to and including that speed.
    assert recommend_stroud_chute(weight, speed).model == at_limit
    assert recommend_stroud_chute(weight, math.nextafter(speed, math.inf)).model == faster


def test_numpy_integers():
    rec = recommend_stroud_chute(np.int32(2900), np.int64(140))
    assert rec.model == "420"


class TestStroudRecommendation:
    """2026 NHRA Heritage Series rulebook, p. 78: dual chutes at 200 mph."""

    def test_threshold_at_200mph(self):
        assert recommend_stroud_chute(3600.0, 200.0).config == "dual"

    def test_below_threshold_single(self):
        assert recommend_stroud_chute(3600.0, 199.9).config == "single"

    def test_returns_recommendation_dataclass(self):
        rec = recommend_stroud_chute(3600.0, 200.0)
        assert isinstance(rec, StroudRecommendation)
        assert rec.vehicle_weight_lbs == 3600.0
        assert rec.speed_mph == 200.0

    def test_import_from_stroud_sizing_module(self):
        from digitalmodel.structural.parachute import stroud_sizing
        assert hasattr(stroud_sizing, "recommend_stroud_chute")
        assert hasattr(stroud_sizing, "DUAL_CHUTE_SPEED_THRESHOLD_MPH")
