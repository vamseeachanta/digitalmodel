"""Issue 6378: morison_member_load refuses booleans instead of reading them as 1.

AiryWave / StreamFunctionWave inputs already refuse booleans on main (#6546).
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wave_loads.loads import morison_member_load
from digitalmodel.wave_loads.theory import AiryWave

NAMES = ["diameter", "cd", "cm", "rho", "kinematics_factor",
         "blockage", "accel_scale", "steady_force", "steady_moment"]


def _call(name, bad):
    kwargs = dict(diameter=1.0, cd=1.0, cm=1.6)
    kwargs[name] = bad
    with pytest.raises(ValueError):
        morison_member_load(AiryWave(5.0, 10.0, 50.0), n_z=8, n_phase=8, **kwargs)


@pytest.mark.parametrize("bad", [True, np.True_, None, "5.0", "abc"], ids=repr)
@pytest.mark.parametrize("name", NAMES)
def test_morison_member_load_refuses_non_numbers(name, bad):
    # Before the fix: True read as 1, None/text raised TypeError.
    _call(name, bad)


@pytest.mark.parametrize("bad", [False, np.False_, math.nan, math.inf], ids=repr)
@pytest.mark.parametrize("name", NAMES)
def test_morison_member_load_refuses_false_nan_inf(name, bad):
    # Guard: most of these were already refused (False via > 0, NaN/inf via
    # isfinite); new here are False for cd/cm/blockage/steady and accel_scale.
    _call(name, bad)


def test_numpy_numbers_still_accepted():
    ref = morison_member_load(AiryWave(5.0, 10.0, 50.0), 1.0, 1.0, 1.6, n_z=8, n_phase=8)
    got = morison_member_load(AiryWave(np.int32(5), np.float32(10.0), np.int64(50)),
                              np.int32(1), np.float64(1.0), np.float32(1.6), n_z=8, n_phase=8)
    assert got.base_shear == pytest.approx(ref.base_shear, rel=1e-6)
    assert got.overturning_moment == pytest.approx(ref.overturning_moment, rel=1e-6)
