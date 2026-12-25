# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Every numeric input of the tree flow and choke screens refuses non-real values.

Booleans used to pass the local helpers as 1 and 0 (``True`` is finite and
nonnegative), so ``bore_capacity(True, 100, 20)`` returned a 1 m bore.
"""

import datetime as dt
import math

import numpy as np
import pytest

from digitalmodel.subsea.trees import flow_capacity as fc
from digitalmodel.subsea.trees import pressure_control as pc

BAD = [True, np.bool_(True), None, 1 + 0j, "1", dt.timedelta(1),
       dt.datetime(2026, 1, 1), np.ma.masked]
NONFINITE = [math.nan, math.inf, -math.inf]

CAP = fc.bore_capacity(1, 100, 20)
GOOD = {
    "bore_capacity": (fc.bore_capacity, (1.0, 100.0, 20.0)),
    "flow_handoff_rates": (
        lambda q, qa, p, dp: fc.flow_handoff(q, qa, CAP, CAP, p, dp),
        (1.0, 0.1, 1000.0, 200.0)),
    "liquid_critical_drop": (pc.liquid_critical_drop, (100.0, 10.0, 0.8, 0.9)),
    "trim_cv": (lambda cv, x, r: pc.trim_cv(cv, x, "equal-percentage", r),
                (40.0, 0.75, 16.0)),
    "valve_pressure_drop": (pc.valve_pressure_drop, (10.0, 10.0, 1.0)),
    "series_pressure_drop": (
        lambda q, cv, sg: pc.series_pressure_drop(q, (cv,), sg), (10.0, 10.0, 1.0)),
    "liquid_choke_flow": (pc.liquid_choke_flow, (100.0, 20.0, 10.0, 0.91, 58.24)),
}
CASES = [(name, i) for name, (_, args) in GOOD.items() for i in range(len(args))]


def _call(name, index, value):
    func, args = GOOD[name]
    args = list(args)
    args[index] = value
    return func(*args)


@pytest.mark.parametrize(("name", "index"), CASES)
@pytest.mark.parametrize("value", BAD, ids=repr)
def test_non_real_inputs_are_refused(name, index, value):
    if name == "trim_cv" and index == 2 and value is None:
        pytest.skip("None is the documented 'not supplied' rangeability")
    with pytest.raises(TypeError):
        _call(name, index, value)


@pytest.mark.parametrize(("name", "index"), CASES)
@pytest.mark.parametrize("value", NONFINITE, ids=repr)
def test_nonfinite_inputs_are_refused(name, index, value):
    with pytest.raises(ValueError):
        _call(name, index, value)


def test_numpy_integer_and_zero_d_inputs_give_the_float_result():
    # C=20, rho=100: v = 20/sqrt(100) = 2 m/s; d=1: Q = pi*1**2*2/4 = pi/2 m3/s.
    result = fc.bore_capacity(np.int32(1), np.int64(100), np.array(20))
    assert result.velocity_m_s == 2.0
    assert result.rate_m3_s == pytest.approx(math.pi / 2)
    # 0.8**2 * (100 - 0.9*10) = 0.64 * 91 = 58.24 psi.
    drop = pc.liquid_critical_drop(np.int32(100), np.int16(10), 0.8, 0.9)
    assert drop == pytest.approx(58.24)


@pytest.mark.parametrize("capacity", [None, 1.0, "cap"])
def test_production_capacity_must_be_a_bore_capacity(capacity):
    with pytest.raises(TypeError):
        fc.flow_handoff(1.0, 0.0, capacity, None, 1000.0, 200.0)


def test_annulus_capacity_must_be_a_bore_capacity_or_none():
    with pytest.raises(TypeError):
        fc.flow_handoff(1.0, 0.1, CAP, 5.0, 1000.0, 200.0)


@pytest.mark.parametrize("cvs", [None, 10.0, "10"])
def test_series_valve_cvs_must_be_a_sequence_of_numbers(cvs):
    with pytest.raises(TypeError):
        pc.series_pressure_drop(10.0, cvs, 1.0)


def test_missing_rangeability_is_refused_for_equal_percentage_only():
    assert pc.trim_cv(40.0, 0.5, "linear") == 20.0  # 40 * 0.5
    with pytest.raises(ValueError, match="rangeability"):
        pc.trim_cv(40.0, 0.5, "equal-percentage")


@pytest.mark.parametrize("characteristic", [None, 1, b"linear"])
def test_trim_characteristic_must_be_known_text(characteristic):
    with pytest.raises((TypeError, ValueError)):
        pc.trim_cv(40.0, 0.5, characteristic, 16.0)


@pytest.mark.parametrize("value", BAD, ids=repr)
def test_bore_capacity_result_refuses_non_real_fields(value):
    with pytest.raises(TypeError):
        fc.BoreCapacity(value, 1.0)
