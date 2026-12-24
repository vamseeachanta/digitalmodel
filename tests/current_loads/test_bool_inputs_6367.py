"""Booleans are refused where current_loads expects a real number (#6367).

``True`` and ``numpy.bool_`` pass ``float()``, ``math.isfinite`` and ``<``, so
before the fix ``dnv_cd_steady(True)`` read True as k/D = 1 and returned the
rough-cylinder 1.05, and ``drag_per_metre(True, 1.0, 1.0)`` gave 512.5 N/m.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.current_loads import slab_profile
from digitalmodel.current_loads.codes import dnv_cd_steady
from digitalmodel.current_loads.loads import drag_per_metre, member_load, reynolds_number

BOOLS = [True, False, np.bool_(True), np.bool_(False)]


@pytest.mark.parametrize("flag", BOOLS, ids=repr)
def test_dnv_cd_steady_refuses_bool(flag):
    with pytest.raises(ValueError, match="roughness_ratio must be a real number"):
        dnv_cd_steady(flag)


@pytest.mark.parametrize("flag", BOOLS, ids=repr)
@pytest.mark.parametrize("position", [0, 1, 2, 3])
def test_drag_per_metre_refuses_bool_in_any_argument(flag, position):
    args = [1.0, 1.0, 1.0, 1025.0]
    args[position] = flag
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        drag_per_metre(*args)


@pytest.mark.parametrize("flag", BOOLS, ids=repr)
@pytest.mark.parametrize("position", [0, 1, 2])
def test_reynolds_number_refuses_bool_in_any_argument(flag, position):
    args = [1.0, 1.0, 1.19e-6]
    args[position] = flag
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        reynolds_number(*args)


@pytest.mark.parametrize("flag", BOOLS, ids=repr)
def test_member_load_and_profile_refuse_bool(flag):
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        member_load(slab_profile(1.0, 100.0), flag, 0.65)
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        slab_profile(flag, 100.0)


def test_numpy_numbers_still_accepted_and_values_unchanged():
    # 0.5 * 1025 * 0.65 * 1 * 1^2 = 333.125 N/m; Re = 1 * 1 / 1.19e-6
    assert drag_per_metre(np.float64(1.0), np.int32(1), np.float32(0.65)) == pytest.approx(333.125)
    assert drag_per_metre(1, 1, 0.65) == pytest.approx(333.125)
    assert reynolds_number(np.int32(1), 1.0) == pytest.approx(1.0 / 1.19e-6)
    assert dnv_cd_steady(np.int32(0)) == pytest.approx(0.65)
    assert dnv_cd_steady(np.float64(1e-2)) == pytest.approx((29.0 + 4.0 * math.log10(1e-2)) / 20.0)


@pytest.mark.parametrize("bad", [float("nan"), None, "1.0"], ids=repr)
def test_other_non_numbers_still_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        dnv_cd_steady(bad)
    with pytest.raises((ValueError, TypeError)):
        reynolds_number(bad, 1.0)
    with pytest.raises((ValueError, TypeError)):
        drag_per_metre(1.0, bad, 1.0)
