"""Skill-decay bins keep the sample at the largest lead time (#7107, F28).

``error_vs_lead_time`` closed its top bin at ``max(lead) + 1e-12`` with a strict
``<``. From a lead of 16,384 s the floating-point spacing (3.6e-12 s) exceeds twice
1e-12 s, so the sum rounds back to ``max(lead)`` and the last sample fell out of
every bin.
"""

import math

import numpy as np
import pytest

from digitalmodel.motion_forecast.measured import MeasuredMotion
from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast
from digitalmodel.motion_forecast.skill import SkillRecord, error_vs_lead_time


def _record(t_end):
    # Samples at 0, at the ten bin centres (k + 0.5) t_end / 10 and at t_end, so no sample
    # lies on an interior bin edge; heave residual 1 m, 3 m at the last sample.
    t = np.concatenate(([0.0], (np.arange(10) + 0.5) * t_end / 10.0, [t_end]))
    zeros = {k: np.zeros_like(t) for k in DOF_NAMES}
    fc = MotionForecast(t=t, dof=dict(zeros), origin_time=0.0, horizon=t_end)
    heave = np.ones_like(t)
    heave[-1] = 3.0
    return SkillRecord(fc, MeasuredMotion(t=t, dof=dict(zeros, heave=heave)))


@pytest.mark.parametrize("t_end", [10.0, 8000.0, 16384.0, 20000.0, 86400.0])
def test_top_bin_holds_the_largest_lead(t_end):
    curve = error_vs_lead_time([_record(t_end)], "heave", n_bins=10)
    assert len(curve) == 10
    top = curve[max(curve)]
    # Hand: the top bin holds the samples at 0.95 t_end (1 m) and t_end (3 m).
    assert top == pytest.approx(math.sqrt((1.0 + 9.0) / 2.0), rel=1e-12)
    # Every other bin holds one 1 m residual.
    assert all(v == pytest.approx(1.0) for k, v in curve.items() if k != max(curve))

