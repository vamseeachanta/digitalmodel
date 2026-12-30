"""Measured-motion loop input and empty-data checks found in the module report review (#7107).

F9: a DOF whose pooled residuals are all non-finite (an unrecorded MRU channel)
reported RMSE 0.0 and bias 0.0, a perfect skill from zero samples.
F10: ``operability_summary`` read any value other than ``DecisionState`` as not
operable, so the text "GO" gave an operable fraction of 0.
F11: ``error_vs_lead_time`` returned an empty curve for ``n_bins`` 0 or negative and
read ``True`` as one bin.
"""

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.go_no_go import DecisionState
from digitalmodel.motion_forecast.feedback import operability_summary
from digitalmodel.motion_forecast.measured import MeasuredMotion
from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast
from digitalmodel.motion_forecast.skill import SkillRecord, aggregate_skill, error_vs_lead_time


def _record(yaw_measured):
    t = np.linspace(0.0, 10.0, 11)
    zeros = {k: np.zeros_like(t) for k in DOF_NAMES}
    fc = MotionForecast(t=t, dof=dict(zeros), origin_time=0.0, horizon=10.0)
    measured = dict(zeros, heave=np.full_like(t, 0.5), yaw=yaw_measured(t))
    return SkillRecord(fc, MeasuredMotion(t=t, dof=measured))


def test_all_masked_dof_has_no_skill_value():
    agg = aggregate_skill([_record(lambda t: np.full_like(t, np.nan))])
    assert agg["yaw"].n_samples == 0
    assert agg["yaw"].rmse is None and agg["yaw"].bias is None
    # Hand: heave residual 0.5 at each of 11 samples, so RMSE 0.5 and bias 0.5.
    assert agg["heave"].n_samples == 11
    assert agg["heave"].rmse == pytest.approx(0.5) and agg["heave"].bias == pytest.approx(0.5)


def test_partly_masked_dof_pools_the_finite_samples_only():
    def yaw(t):
        y = np.full_like(t, 2.0)
        y[:5] = np.nan
        return y

    agg = aggregate_skill([_record(yaw)])
    assert agg["yaw"].n_samples == 6
    assert agg["yaw"].rmse == pytest.approx(2.0) and agg["yaw"].bias == pytest.approx(2.0)


def test_operability_summary_refuses_values_that_are_not_states():
    with pytest.raises(ValueError, match="DecisionState"):
        operability_summary(["GO", "GO", "NO_GO"])
    with pytest.raises(ValueError, match="DecisionState"):
        operability_summary([DecisionState.GO, None])
    s = operability_summary([DecisionState.GO, DecisionState.GO, DecisionState.NO_GO, DecisionState.GO])
    assert (s.operable_fraction, s.longest_operable_run, s.n) == (0.75, 2, 4)


@pytest.mark.parametrize("bins", [0, -3, True, 2.5])
def test_error_vs_lead_time_refuses_bad_bin_counts(bins):
    with pytest.raises(ValueError, match="n_bins"):
        error_vs_lead_time([_record(lambda t: np.zeros_like(t))], "heave", n_bins=bins)
