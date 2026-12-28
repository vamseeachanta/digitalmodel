"""NumPy real scalars are numbers in the p-y input checks (#5987).

Expected values follow the float cases: Matlock (1970) soft clay at
z = 5 m, D = 1 m, su = 20 kPa, gamma' = 6 kN/m3, J = 0.5 gives
pu = min((3 + 6*5/20 + 0.5*5/1) * 20 * 1, 9 * 20 * 1) = min(140, 180) = 140 kN/m
(benchmark case py-matlock-z5-static).
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.geotechnical.py_curves import SoftClay, soft_clay_py


def _pu(**kwargs) -> float:
    base = {"depth_m": 5.0, "diameter_m": 1.0, "displacements_m": [0.0, 0.05]}
    base.update(kwargs)
    return soft_clay_py(SoftClay(20.0, 6.0, 0.02, 0.5), **base).ultimate_kn_m


@pytest.mark.parametrize(
    "value", [np.int64(5), np.int32(5), np.float32(5.0), np.float64(5.0)]
)
def test_numpy_depth_matches_float_case(value):
    assert _pu(depth_m=value) == pytest.approx(140.0, rel=1e-9)


def test_numpy_diameter_matches_float_case():
    assert _pu(diameter_m=np.int64(1)) == pytest.approx(_pu(), rel=1e-12)


@pytest.mark.parametrize("value", [np.bool_(True), True, np.float64("nan"), "5"])
def test_non_numbers_and_nan_still_refused(value):
    with pytest.raises(ValueError):
        _pu(depth_m=value)
