"""Burst and MAOP input checks (issues #6187 and #6188).

#6187: DNV p_b(t1) and MAOP need t1 = t (1 - tol/100) - t_corr > 0.
#6188: API RP 1111 burst and the Eq. (8) check refuse non-finite D, t and T_e.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.pipeline_pressure import (
    PipeMaterial,
    api_combined_loading_internal_check,
    dnv_burst_resistance,
    dnv_maop,
)
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import api_burst_pressure

MAT = PipeMaterial("X65", SMYS=450, SMTS=535)
D = 0.3239
T = 0.0159


# --- #6187: wall consumed by tolerance and corrosion -------------------------

CONSUMED = [
    pytest.param({"t_corr": 0.017}, id="t1_negative_corrosion"),
    pytest.param({"t_fab_neg": 12.5, "t_corr": 0.014}, id="t1_negative_tol_and_corr"),
    pytest.param({"t_corr": T}, id="t1_zero"),
]


@pytest.mark.parametrize("kwargs", CONSUMED)
def test_dnv_burst_resistance_refuses_consumed_wall(kwargs):
    with pytest.raises(ValueError, match="t1"):
        dnv_burst_resistance(D, T, MAT, **kwargs)


@pytest.mark.parametrize("kwargs", CONSUMED)
def test_dnv_maop_refuses_consumed_wall(kwargs):
    with pytest.raises(ValueError, match="t1"):
        dnv_maop(D, T, MAT, safety_class="normal", **kwargs)


def test_dnv_burst_resistance_thin_remaining_wall_still_positive():
    # 0.1 mm left after deductions: small but valid.
    p_b = dnv_burst_resistance(D, T, MAT, t_corr=T - 1.0e-4)
    assert p_b > 0.0


def test_dnv_burst_resistance_unchanged_for_normal_wall():
    # Hand value, Eq. (5.8): t1 = 0.0159*(1-0.125) - 0.003 = 0.0109125 m,
    # f_cb = min(450*0.96, 535*0.96/1.15) = 432 MPa.
    t1 = T * (1.0 - 0.125) - 0.003
    expected = 2.0 * t1 / (D - t1) * 432.0 * 2.0 / math.sqrt(3.0)
    got = dnv_burst_resistance(D, T, MAT, t_fab_neg=12.5, t_corr=0.003)
    assert got == pytest.approx(expected, rel=1e-12)


def test_dnv_burst_resistance_numpy_float32_inputs():
    got = dnv_burst_resistance(np.float32(D), np.float32(T), MAT, t_corr=np.float64(0.003))
    assert got > 0.0
    with pytest.raises(ValueError, match="t1"):
        dnv_burst_resistance(np.float64(D), np.float64(T), MAT, t_corr=np.float64(0.017))


# --- #6188: non-finite inputs to API RP 1111 burst and Eq. (8) ---------------

@pytest.mark.parametrize(
    ("d", "t", "name"),
    [
        (math.nan, T, "D"),
        (D, math.nan, "t"),
        (math.inf, T, "D"),
        (D, math.inf, "t"),
        (-math.inf, T, "D"),
    ],
)
def test_api_burst_pressure_refuses_non_finite(d, t, name):
    with pytest.raises(ValueError, match=rf"\b{name}\b"):
        api_burst_pressure(d, t, MAT)


def test_api_burst_pressure_accepts_numpy_int32_mm_style_inputs():
    # Integer inputs (NumPy int32) still give the D/t > 15 formula value.
    got = api_burst_pressure(np.int32(324), np.int32(16), MAT)
    assert got == pytest.approx(0.90 * 985.0 * 16 / (324 - 16), rel=1e-12)


@pytest.mark.parametrize("t_e", [math.nan, math.inf, -math.inf])
def test_api_combined_internal_refuses_non_finite_tension(t_e):
    with pytest.raises(ValueError, match="T_e"):
        api_combined_loading_internal_check(20.0, 5.0, t_e, 0.0, D, T, MAT)


@pytest.mark.parametrize("m", [math.nan, math.inf])
def test_api_combined_internal_refuses_non_finite_moment(m):
    with pytest.raises(ValueError, match=r"\bM\b"):
        api_combined_loading_internal_check(20.0, 5.0, 1.0e6, m, D, T, MAT)


def test_api_combined_internal_finite_tension_unchanged():
    res = api_combined_loading_internal_check(20.0, 5.0, np.int32(1_000_000), 0.0, D, T, MAT)
    assert math.isfinite(res["utilization"])
    p_b = api_burst_pressure(D, T, MAT)
    T_y = 450e6 * math.pi * (D - T) * T
    expected = math.sqrt((15.0 / p_b) ** 2 + (1.0e6 / T_y) ** 2) / 0.9
    assert res["utilization"] == pytest.approx(expected, rel=1e-12)
