"""After-merge read of #6510: hydrodynamics.berthing_energy refuses numpy booleans.

``_finite`` refused only a Python ``bool``, so ``np.True_`` and ``np.array(True)``
were read as 1 (a 1 t ship or a 1 m/s approach).
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.berthing_energy import berthing_energy

ARGS = {"displacement_t": 5000.0, "velocity_m_s": 0.2, "ce": 0.7, "cm": 1.5,
        "cs": 1.0, "cc": 1.0}
FLAGS = [np.True_, np.False_, np.array(True), np.array([True])]


@pytest.mark.parametrize("name", list(ARGS))
@pytest.mark.parametrize("flag", FLAGS, ids=["np.True_", "np.False_", "arr0d", "arr1d"])
def test_numpy_boolean_refused(name, flag):
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        berthing_energy(**dict(ARGS, **{name: flag}))


def test_numpy_numbers_still_accepted():
    # 0.5 * 5000 t * 0.2**2 m2/s2 * 0.7 * 1.5 = 105 kNm
    res = berthing_energy(np.int64(5000), np.float64(0.2), np.float32(0.7), np.int32(1) + 0.5)
    assert math.isclose(res, 105.0, rel_tol=1e-6)
