"""recalibrate: affine gain and bias by hand, and a DOF with no finite overlap (#7107, F21).

Hand case: with the forecast x(t) = sin(2 pi t / 10) and the measured heave
2 x + 0.5, least squares gives gain = cov(x, m) / var(x) = 2 and
bias = mean(m) - 2 mean(x) = 0.5 exactly; the other DOFs, measured equal to the
forecast, give gain 1 and bias 0.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.motion_forecast.measured import MeasuredMotion
from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast
from digitalmodel.motion_forecast.recalibrate import fit_correction, holdout_report
from digitalmodel.motion_forecast.skill import SkillRecord

T = np.arange(0.0, 20.0, 0.5)
X = np.sin(2 * math.pi * T / 10.0)


def _record(heave_measured, *, offset=0.0, forecast=X):
    fc = MotionForecast(t=T + offset, dof={d: np.array(forecast, dtype=float) for d in DOF_NAMES},
                        origin_time=offset, horizon=20.0)
    dof = {d: np.array(forecast, dtype=float) for d in DOF_NAMES}
    dof["heave"] = np.asarray(heave_measured, dtype=float)
    return SkillRecord(forecast=fc, measured=MeasuredMotion(t=T + offset, dof=dof))


def test_gain_and_bias_by_hand():
    corr = fit_correction([_record(2 * X + 0.5)])
    assert corr.gain["heave"] == pytest.approx(2.0, abs=1e-12)
    assert corr.bias["heave"] == pytest.approx(0.5, abs=1e-12)
    assert corr.gain["surge"] == pytest.approx(1.0, abs=1e-12)
    assert corr.bias["surge"] == pytest.approx(0.0, abs=1e-12)


def test_constant_forecast_falls_back_to_bias_only():
    flat = np.full_like(T, 0.25)
    corr = fit_correction([_record(flat + 1.0, forecast=flat)])
    assert corr.gain["heave"] == 1.0
    assert corr.bias["heave"] == pytest.approx(1.0, abs=1e-12)


def test_dof_with_no_finite_overlap_is_refused():
    # Every heave sample is a dropout: before F21 the gain and bias were NaN
    with pytest.raises(ValueError, match="heave"):
        fit_correction([_record(np.full_like(T, np.nan))])


def test_holdout_refuses_a_test_split_with_no_finite_overlap():
    good = _record(2 * X + 0.5)
    dropout = _record(np.full_like(T, np.nan), offset=100.0)
    with pytest.raises(ValueError, match="heave"):
        holdout_report([good, dropout], test_fraction=0.5)


def test_report_explains_correlation_for_nonpositive_gain():
    from pathlib import Path

    reversed_case = holdout_report([_record(-X), _record(-X, offset=100.0)])["heave"]
    assert reversed_case.correlation_before == pytest.approx(-1)
    assert reversed_case.correlation_after == pytest.approx(1)
    flat = holdout_report([_record(np.zeros_like(X)), _record(X, offset=100.0)])["heave"]
    assert flat.correlation_before == pytest.approx(1)
    assert flat.correlation_after is None
    report = Path(__file__).resolve().parents[2] / "docs/reports/modules/motion_forecast/index.html"
    section = report.read_text(encoding="utf-8").split("5.8 Output-space")[1].split("<h3>")[0]
    assert "positive gain" in section and "negative gain reverses" in section
    assert "zero gain" in section and "undefined" in section
