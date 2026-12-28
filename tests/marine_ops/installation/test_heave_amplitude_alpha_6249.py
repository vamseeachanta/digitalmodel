"""#6249: MRU significant heave basis and the DNV-ST-N001 alpha direction.

Values worked by hand:

* Unit-amplitude sinusoid a*sin(2*pi*i/20), 100 samples = 5 whole periods.
  Population variance m0 = a^2/2 = 0.5, std = 0.707107 m.
  Single-amplitude significant heave 2*sqrt(m0) = 1.414214 m (the planning
  basis of ``crane_tip_significant_motion``); double amplitude
  4*sqrt(m0) = 2.828427 m. Against a 2.0 m single-amplitude limit the margin
  is +0.586 m (GO); the old double-amplitude value gave -0.828 m (NO_GO).
* Alpha factor (DNV-ST-N001, alpha <= 1): forecast limit = alpha x
  operational limit, so 0.8 x 1.70 m = 1.36 m; alpha = 1.5 (old docstring
  range 1.0-1.5) would raise 1.70 m to 2.55 m and is refused.
"""
from __future__ import annotations

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.models import (
    GoNoGoState,
    InstallationCriteria,
)
from digitalmodel.marine_ops.installation.operability import compute_operability
from digitalmodel.marine_ops.installation.realtime_feedback import (
    InstallationStateMachine,
    MRUBuffer,
    MRUReading,
)


def _sine_buffer(amplitude_m: float) -> MRUBuffer:
    t0 = datetime.now() - timedelta(seconds=100)
    buf = MRUBuffer(window_seconds=1200.0)
    for i in range(100):
        buf.add(MRUReading(
            timestamp=t0 + timedelta(seconds=i),
            heave_m=amplitude_m * math.sin(2.0 * math.pi * i / 20.0),
        ))
    return buf


def test_mru_significant_heave_is_single_amplitude():
    assert _sine_buffer(1.0).significant_heave() == pytest.approx(1.414214, abs=1e-6)


def test_mru_matches_planning_two_sqrt_m0():
    buf = _sine_buffer(1.0)
    m0 = float(np.var([r.heave_m for r in buf.readings]))
    assert m0 == pytest.approx(0.5, abs=1e-12)
    assert buf.significant_heave() == pytest.approx(2.0 * math.sqrt(m0), rel=1e-12)


def test_single_amplitude_limit_gives_go_for_1_414_m():
    sm = InstallationStateMachine(
        criteria=InstallationCriteria(max_crane_tip_heave_m=2.0, max_tilt_deg=5.0)
    )
    assert sm.check_criteria(_sine_buffer(1.0)) == GoNoGoState.GO


def test_exceedance_is_labelled_single_amplitude():
    sm = InstallationStateMachine(
        criteria=InstallationCriteria(max_crane_tip_heave_m=1.0, max_tilt_deg=5.0)
    )
    assert sm.check_criteria(_sine_buffer(1.0)) == GoNoGoState.NO_GO
    (exc,) = [e for e in sm.exceedances if "heave" in e.criterion]
    assert exc.criterion == "significant_heave_single_amplitude"
    assert exc.measured_value == pytest.approx(1.414214, abs=1e-6)


@pytest.mark.parametrize("alpha", [1.5, 1.0001, 0.0, -0.5, math.nan, math.inf])
def test_alpha_outside_zero_one_is_refused(alpha):
    with pytest.raises(ValueError, match="alpha_operational"):
        InstallationCriteria(alpha_operational=alpha)


def test_alpha_reduces_hs_limit(vessel, structure, tp_range):
    base = compute_operability(
        vessel, structure, InstallationCriteria(alpha_operational=1.0), tp_range
    )
    reduced = compute_operability(
        vessel, structure, InstallationCriteria(alpha_operational=0.8), tp_range
    )
    assert reduced.hs_limit_m == pytest.approx(0.8 * base.hs_limit_m, rel=1e-12)
    assert reduced.hs_limit_m <= base.hs_limit_m
