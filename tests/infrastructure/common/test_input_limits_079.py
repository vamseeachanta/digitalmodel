"""Synthetic limit checks and constant-damping cosine integral at t=0."""

import math
import os
import subprocess
import sys

import numpy as np
import pytest

from digitalmodel.common import limits
from digitalmodel.common.calculation_sheet import display_value
from digitalmodel.motion_forecast.cummins import retardation_kernel_matrix
from digitalmodel.reporting.display import format_ratio
from digitalmodel.units import Q_


def test_pressure_comparison_requires_explicit_units():
    # 2 MPa = 2000 kPa, above 1000 kPa.
    pressure, capacity = Q_([2], "MPa"), Q_([1000], "kPa")
    with pytest.raises(ValueError):
        limits.within_limit_each(pressure, capacity)
    assert not limits.within_limit_each(pressure.to("kPa").magnitude, capacity.magnitude)[0]


def test_nested_damping_needs_si_conversion():
    damping = [Q_([[1]], "kN*s/m")] * 2
    with pytest.raises(ValueError, match="damping"):
        retardation_kernel_matrix([0, 1], damping, [0])
    si = [b.to("N*s/m").magnitude for b in damping]
    assert retardation_kernel_matrix([0, 1], si, [0]).item() == pytest.approx(2000 / math.pi)


def test_nested_missing_damping():
    damping = [[np.ma.array([0.], mask=[True])], [np.array([2.])]]
    with pytest.raises(ValueError, match="damping"):
        retardation_kernel_matrix([0, 1], damping, [0])


@pytest.mark.parametrize("values", [np.ma.array([0.2], mask=True), [False, 0.8]])
def test_unmeasured_inputs_cannot_pass(values):
    with pytest.raises(ValueError):
        limits.within_limit_each(values, 1)


def test_strict_limit_needs_two_finite_operands():
    for missing in (math.nan, math.inf, -math.inf):
        assert not limits.strictly_below(missing, 1)
        assert not limits.strictly_below(1, missing)
    assert not limits.strictly_below(1 - 1e-10, 1)
    assert limits.strictly_below(1 - 1e-6, 1)


def test_float32_does_not_round_the_limit_to_10():
    # NumPy 1.26 supports weak promotion at process startup. 2e-7 exceeds 1e-8.
    subprocess.run([sys.executable, "-c",
                    "import numpy as np; from digitalmodel.common.limits import within_limit; "
                    "assert not within_limit(np.float32(10), 9.9999998)"],
                   env={**os.environ, "NPY_PROMOTION_STATE": "weak"}, check=True)


@pytest.mark.parametrize("value,limit", [(0.014, 0.0125), (0.016, 0.0175)])
def test_rounding_preserves_limit_side(value, limit):
    assert limits.display_round(value, 2, limit) == value
    assert float(format_ratio(value, 2, limit)) == value


def test_thin_wall_gauge_keeps_precision():
    assert display_value(0.0125, "in", "Wall thickness") == "0.0125"


def test_strict_operands_require_real_scalars():
    for bad in (False, True, np.bool_(True), None, np.ma.masked, np.ma.array(1, mask=True),
                np.timedelta64(1, "s"), np.datetime64("2020-01-01"), 1j, "1", "bad", [1]):
        with pytest.raises(TypeError):
            limits.strictly_below(bad, 1.0)
        with pytest.raises(TypeError):
            limits.strictly_below(0.8, bad)
    assert limits.strictly_below(np.int32(0), np.int32(1))
    assert not limits.strictly_below(np.int32(1), np.int32(1))
    missing = np.full((3, 1), np.nan)
    assert not limits.within_limit_each(missing, 1).any()
