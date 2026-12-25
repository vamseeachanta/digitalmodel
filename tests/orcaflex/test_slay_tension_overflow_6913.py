"""SLayConfig refuses a lay tension that overflows to inf in N (#6913)."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.orcaflex.pipelay_analysis import SLayConfig


@pytest.mark.parametrize("tension", [1e306, np.float64(1e306), 1.7e308])
def test_sagbend_refuses_tension_that_overflows_in_newtons(tension):
    # 1e306 kN * 1000 = 1e309 N, which overflows a float to inf.
    with pytest.raises(ValueError, match="finite"):
        SLayConfig(lay_tension=tension).calculate_sagbend_stress()


def test_departure_table_refuses_tension_that_overflows_in_newtons():
    # Unfixed, T = inf gives cos(theta) = 0 and a feasible 90.0 deg row.
    with pytest.raises(ValueError, match="finite"):
        SLayConfig(lay_tension=1e306).calculate_departure_angle_table()


def test_large_finite_tension_still_computes():
    cfg = SLayConfig(lay_tension=1e300)
    out = cfg.calculate_sagbend_stress()
    w = cfg.pipe.submerged_weight_per_m
    h = 1e303 * math.cos(math.radians(60.0))
    assert out["horizontal_tension_kN"] == pytest.approx(h / 1000.0, rel=1e-12)
    assert out["sagbend_radius_m"] == pytest.approx(h / w, rel=1e-12)
    assert out["sagbend_bending_strain"] > 0.0
    assert math.isfinite(out["sagbend_radius_m"])


def test_overflow_threshold_in_kn():
    # 1.7976931348623156e305 kN * 1000 = 1.7976931348623155e308 N, still finite;
    # the next float up, 1.797693134862316e305 kN, gives inf in N.
    last = 1.7976931348623156e305
    out = SLayConfig(lay_tension=last).calculate_sagbend_stress()
    assert math.isfinite(out["sagbend_radius_m"]) and out["sagbend_radius_m"] > 0.0
    with pytest.raises(ValueError, match="finite"):
        SLayConfig(lay_tension=math.nextafter(last, math.inf)).calculate_sagbend_stress()


def test_int32_tension_unchanged():
    cfg = SLayConfig(lay_tension=np.int32(500))
    out = cfg.calculate_sagbend_stress()
    w = cfg.pipe.submerged_weight_per_m
    h = 500e3 * math.cos(math.radians(60.0))
    assert out["sagbend_radius_m"] == pytest.approx(h / w, rel=1e-12)
    assert out["sagbend_bending_strain"] == pytest.approx(0.3238 * w / (2.0 * h), rel=1e-12)


@pytest.mark.parametrize(
    "value",
    [
        math.nan, None, True, np.bool_(True), "500", complex(500, 0),
        datetime.timedelta(seconds=500), datetime.datetime(2026, 1, 1),
        np.ma.masked,
    ],
)
def test_lay_tension_refuses_non_real_inputs(value):
    with pytest.raises(ValueError):
        SLayConfig(lay_tension=value)
