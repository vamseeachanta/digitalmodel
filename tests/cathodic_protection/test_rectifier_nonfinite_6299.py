"""Issue #6299: design_rectifier refuses NaN, infinite or zero inputs.

A NumPy integer input must still give the Python-number answer.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.cathodic_protection.fuel_system_cp import design_ground_bed, design_rectifier

NAN, INF = math.nan, math.inf


# --- design_rectifier ------------------------------------------------------

@pytest.mark.parametrize("bad", [NAN, INF, -1.0])
def test_rectifier_refuses_bad_current(bad):
    bed = design_ground_bed(0.5, 50.0)
    with pytest.raises(ValueError, match="total_current_a"):
        design_rectifier(bad, bed)


@pytest.mark.parametrize("name", ["structure_resistance_ohm", "cable_resistance_ohm"])
def test_rectifier_refuses_nan_resistance(name):
    bed = design_ground_bed(0.5, 50.0)
    with pytest.raises(ValueError, match=name):
        design_rectifier(0.5, bed, **{name: NAN})


def test_rectifier_numpy_integer_current_matches_python_number():
    bed = design_ground_bed(4.0, 50.0)
    ref = design_rectifier(4, bed)
    got = design_rectifier(np.int32(4), bed)
    assert got.dc_voltage_v == pytest.approx(ref.dc_voltage_v, rel=1e-15)
