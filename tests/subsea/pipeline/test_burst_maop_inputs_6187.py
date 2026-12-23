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
    dnv_pressure_containment_check,
)
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import api_burst_pressure

MAT = PipeMaterial("X65", SMYS=450, SMTS=535)
D = 0.3239
T = 0.0159


# --- #6187: wall consumed by tolerance and corrosion -------------------------

CONSUMED = [
    pytest.param(T, {"t_corr": 0.017}, id="t1_negative_corrosion"),
    pytest.param(T, {"t_fab_neg": 12.5, "t_corr": 0.014}, id="t1_negative_tol_and_corr"),
    pytest.param(T, {"t_corr": T}, id="t1_zero"),
    # After-merge read of #6218: in decimals these walls are exactly zero
    # (18.3 * 0.82 = 15.006 mm; 15.9 * 0.875 = 13.9125 mm), but the float
    # expression leaves +1.734723475976807e-18 m, which passed the t1 > 0 guard.
    pytest.param(0.0183, {"t_fab_neg": 18, "t_corr": 0.015006}, id="t1_zero_rounding_18pct"),
    pytest.param(T, {"t_fab_neg": 12.5, "t_corr": 0.0139125}, id="t1_zero_rounding_12p5pct"),
    pytest.param(
        0.0183, {"t_fab_neg": np.int64(18), "t_corr": np.float64(0.015006)},
        id="t1_zero_rounding_numpy_int_tol",
    ),
    # float32 wall less a float64 allowance of the same decimal value leaves
    # +9.3e-10 m, below float32 precision of 0.0159 m (about 1.9e-9 m per ulp).
    pytest.param(np.float32(T), {"t_corr": T}, id="t1_zero_float32_operand"),
]


@pytest.mark.parametrize(("t_nom", "kwargs"), CONSUMED)
def test_dnv_burst_resistance_refuses_consumed_wall(t_nom, kwargs):
    with pytest.raises(ValueError, match="t1"):
        dnv_burst_resistance(D, t_nom, MAT, **kwargs)


@pytest.mark.parametrize(("t_nom", "kwargs"), CONSUMED)
def test_dnv_maop_refuses_consumed_wall(t_nom, kwargs):
    with pytest.raises(ValueError, match="t1"):
        dnv_maop(D, t_nom, MAT, safety_class="normal", **kwargs)


@pytest.mark.parametrize(("t_nom", "kwargs"), CONSUMED)
def test_dnv_containment_check_refuses_consumed_wall(t_nom, kwargs):
    # Equal pressures gave a pass on a consumed wall before the fix.
    with pytest.raises(ValueError, match="t1"):
        dnv_pressure_containment_check(
            p_li=5.0, p_e=5.0, D=D, t_nom=t_nom, mat=MAT, safety_class="normal", **kwargs
        )


@pytest.mark.parametrize("t_corr", [math.nan, np.nan, None, np.float64("nan")])
def test_dnv_burst_resistance_refuses_missing_corrosion(t_corr):
    # A missing value (NaN or None, as from an empty column) is not zero corrosion.
    with pytest.raises(ValueError, match="t_corr"):
        dnv_burst_resistance(D, T, MAT, t_corr=t_corr)


def test_dnv_burst_resistance_nanometre_wall_still_positive():
    # 1 nm left: far above float64 rounding (8 eps * 0.0159 m = 2.8e-17 m).
    assert dnv_burst_resistance(D, T, MAT, t_corr=T - 1.0e-9) > 0.0


def test_dnv_burst_resistance_thin_remaining_wall_still_positive():
    # 0.1 mm left after deductions: small but valid.
    p_b = dnv_burst_resistance(D, T, MAT, t_corr=T - 1.0e-4)
    # t1 = 1e-4 m: 2e-4 / 0.3238 * 432 * 2 / sqrt(3) = 0.308110 MPa.
    assert p_b == pytest.approx(0.3081103351, rel=1e-9)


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


def test_api_combined_internal_pinned_hand_value():
    # Independent of api_burst_pressure, so a shared error would show:
    # D/t = 20.371 > 15, p_b = 0.90 * 985 * 15.9 / 308.0 = 45.764123377 MPa;
    # A = pi/4 (0.3239^2 - 0.2921^2) = 0.015385008 m^2, T_y = 6,923,253.394 N;
    # hypot(15 / 45.764123377, 1e6 / 6923253.394) / 0.9 = 0.397980672.
    res = api_combined_loading_internal_check(20.0, 5.0, 1.0e6, 0.0, D, T, MAT)
    assert res["utilization"] == pytest.approx(0.397980672, abs=5e-10)
