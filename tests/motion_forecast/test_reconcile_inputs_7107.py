"""reconcile: hand cases and the min_overlap_samples refusal (#7107 F22)."""

import math

import numpy as np
import pytest

from digitalmodel.motion_forecast import reconcile as rc
from digitalmodel.motion_forecast.measured import MeasuredMotion
from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast


def _pair():
    # Forecast on even nodes 0..10 s: heave = t, roll = t**2 (linear resampling between nodes).
    ft = np.arange(0.0, 11.0, 2.0)
    fdof = {d: np.zeros_like(ft) for d in DOF_NAMES}
    fdof["heave"], fdof["roll"] = ft.copy(), ft**2
    forecast = MotionForecast(t=ft, dof=fdof, origin_time=0.0, horizon=10.0)
    mt = np.arange(2.0, 9.0, 1.0)
    mdof = {d: np.zeros_like(mt) for d in DOF_NAMES}
    mdof["heave"], mdof["roll"] = 2.0 * mt + 0.5, mt**2
    return MeasuredMotion(t=mt, dof=mdof), forecast


def test_seam_offset_by_hand():
    measured, forecast = _pair()
    offset = rc.seam_offset(measured, forecast)
    assert offset["heave"] == pytest.approx(2.0 * 8.0 + 0.5 - 8.0, abs=1e-12)
    assert offset["roll"] == pytest.approx(0.0, abs=1e-12)


def test_overlap_error_by_hand():
    measured, forecast = _pair()
    err = rc.overlap_error(measured, forecast)
    # Heave residual t + 0.5 at t = 2..8 s.
    assert err["heave"].bias == pytest.approx(5.5, abs=1e-12)
    assert err["heave"].rmse == pytest.approx(math.sqrt(239.75 / 7.0), abs=1e-12)
    assert err["heave"].correlation == pytest.approx(1.0, abs=1e-12)
    # Roll: linear interpolation of t**2 at odd t gives t**2 + 1, so residual -1 at t = 3, 5, 7.
    assert err["roll"].bias == pytest.approx(-3.0 / 7.0, abs=1e-12)
    assert err["roll"].rmse == pytest.approx(math.sqrt(3.0 / 7.0), abs=1e-12)
    assert err["surge"].correlation is None and err["surge"].rmse == 0.0


@pytest.mark.parametrize("value", [True, 0, -1, 2.5, float("nan"), None, "3", np.bool_(True)])
def test_min_overlap_samples_refused(value):
    measured, forecast = _pair()
    with pytest.raises(ValueError, match="min_overlap_samples"):
        rc.overlap_residuals(measured, forecast, min_overlap_samples=value)
    with pytest.raises(ValueError, match="min_overlap_samples"):
        rc.overlap_error(measured, forecast, min_overlap_samples=value)


@pytest.mark.parametrize("value", [1, 7, np.int64(3)])
def test_min_overlap_samples_integer_accepted(value):
    measured, forecast = _pair()
    tq, _ = rc.overlap_residuals(measured, forecast, min_overlap_samples=value)
    assert tq.size == 7


def test_min_overlap_samples_above_overlap_refused():
    measured, forecast = _pair()
    with pytest.raises(ValueError, match="overlap has 7 samples"):
        rc.overlap_residuals(measured, forecast, min_overlap_samples=8)
