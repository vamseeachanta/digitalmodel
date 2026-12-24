"""arps_cumulative with an economic limit at or above qi (#5980).

Arps (1945): cumulative production to an abandonment rate qa is zero when
qi <= qa, because the limit is reached at t = 0.
"""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.arps import arps_cumulative


@pytest.mark.parametrize("b", [0.0, 0.5, 1.0])
def test_limit_above_qi_gives_zero(b):
    # Issue case: qi 100, D 0.001, 1000 d, limit 200 returned -82,843 for b=0.5.
    assert arps_cumulative(100.0, 0.001, b, 1000.0, limit=200.0) == 0.0


@pytest.mark.parametrize("b", [0.0, 0.5, 1.0])
def test_limit_equal_to_qi_gives_zero(b):
    assert arps_cumulative(100.0, 0.001, b, 1000.0, limit=100.0) == 0.0


def test_limit_above_qi_with_zero_decline_gives_zero():
    # Flat rate below the limit never produces; previously qi * days.
    assert arps_cumulative(100.0, 0.0, 0.5, 1000.0, limit=200.0) == 0.0


def test_numpy_integer_inputs():
    got = arps_cumulative(np.int32(100), 0.001, 0.5, np.int32(1000), limit=np.int64(200))
    assert got == 0.0


def test_limit_below_qi_unchanged():
    # Exponential to limit: N = (qi - qa) / D when the limit is reached first.
    got = arps_cumulative(100.0, 0.001, 0.0, 1.0e6, limit=50.0)
    assert math.isclose(got, 50_000.0, rel_tol=1e-12)


def test_nan_limit_rejected():
    with pytest.raises(ValueError, match="limit"):
        arps_cumulative(100.0, 0.001, 0.5, 1000.0, limit=float("nan"))
