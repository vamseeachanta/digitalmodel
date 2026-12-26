"""Issue #6299: h_external_axial refuses NaN, infinite or zero inputs.

A NumPy integer input must still give the Python-number answer.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.thermal.natick import h_external_axial

NAN, INF = math.nan, math.inf


# --- h_external_axial ------------------------------------------------------

@pytest.mark.parametrize("bad", [NAN, INF, 0.0, -0.5])
def test_natick_h_refuses_bad_velocity(bad):
    with pytest.raises(ValueError, match="current"):
        h_external_axial(bad, 12.2)


@pytest.mark.parametrize("bad", [NAN, 0.0])
def test_natick_h_refuses_bad_length(bad):
    with pytest.raises(ValueError, match="length"):
        h_external_axial(0.5, bad)


def test_natick_h_numpy_integer_matches_python_number():
    assert h_external_axial(1, np.int32(12)) == pytest.approx(h_external_axial(1.0, 12.0), rel=1e-15)
