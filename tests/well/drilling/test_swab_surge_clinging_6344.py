"""SwabSurge refuses an invalid clinging constant at construction (#6344)."""

import math

import numpy as np
import pytest

from digitalmodel.well.drilling.swab_surge import SwabSurge

_BASE = dict(
    pipe_od=5.0,
    pipe_id=4.276,
    hole_diameter=8.5,
    mud_weight=12.0,
    tvd=10000.0,
    plastic_viscosity=20.0,
    yield_point=15.0,
)


@pytest.mark.parametrize(
    "kc",
    [-0.45, -1e-12, 1.0000001, 2.0, math.nan, math.inf, -math.inf,
     np.float64(math.nan), True, False, None, "0.45", "abc"],
)
def test_invalid_clinging_constant_refused_at_construction(kc):
    with pytest.raises(ValueError, match="clinging_constant"):
        SwabSurge(**_BASE, clinging_constant=kc)


@pytest.mark.parametrize(
    "kc", [0.0, 0.45, 1.0, np.float64(0.45), np.int32(0), np.int64(1), 0, 1]
)
def test_valid_clinging_constant_accepted(kc):
    ss = SwabSurge(**_BASE, clinging_constant=kc)
    assert ss.clinging_constant == float(kc)
    assert isinstance(ss.clinging_constant, float)


def test_issue_case_default_kc_unchanged():
    # Issue #6344 reference: Kc 0.45 at 90 ft/min gives 88.12 ft/min, 238.3 psi.
    r = SwabSurge(**_BASE, clinging_constant=0.45).evaluate(90.0)
    assert r.effective_velocity_ft_min == pytest.approx(88.12, abs=0.01)
    assert r.pressure_psi == pytest.approx(238.3, abs=0.1)
