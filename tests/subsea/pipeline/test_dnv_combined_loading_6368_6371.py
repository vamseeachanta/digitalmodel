# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Combined-loading regressions for #6368, #6369, #6370 and #6371.

The reference is the load-controlled criterion for external overpressure,
DNV-OS-F101 (October 2013) Sec. 5 D607, Eq. 5.28 (public PDF on rules.dnv.com),
worked by hand below with alpha_c = 1:

    UF = (g |M|/M_p + (g S/S_p)^2)^2 + (g (p_e - p_min)/p_c)^2,  g = 1.15 * 1.14

with gamma_m = 1.15 and gamma_SC = 1.14 (normal class, other limit states),
M_p = f_y (D - t)^2 t, S_p = f_y pi (D - t) t and f_y = 0.96 SMYS.

The synthetic pipe (D = 1 m, t = 0.05 m, f_y = 350 MPa, E = 144000 MPa,
nu = 0, f_0 = 0.005) has the hand collapse root p_c = 28 MPa:
p_el = 2 * 144000 * 0.05^3 = 36 MPa, p_p = 2 * 350 * 0.05 = 35 MPa and
(28 - 36)(28^2 - 35^2) = 3528 = 28 * 36 * 35 * 0.005 / 0.05.
"""

import math

import numpy as np
import pytest

from digitalmodel.code_checks.dnv_os_f101 import plastic_moment_capacity
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    MATERIAL_LIBRARY,
    PipeMaterial,
    dnv_combined_loading_check,
)

G = 1.15 * 1.14  # 1.311
SYNTHETIC = dict(
    D=1.0, t=0.05, mat=PipeMaterial("synthetic", 350.0 / 0.96, 400.0),
    E=144000.0, nu=0.0, f_0=0.005,
)
X52 = MATERIAL_LIBRARY["X52"]
X65 = MATERIAL_LIBRARY["X65"]


# --- #6368: the DNV external-overpressure form --------------------------------


def test_6368_pressure_alone_at_89_percent_of_p_c_fails():
    """p_e = 25 MPa on p_c = 28 MPa: UF = (1.311 * 25/28)^2 = 1.3701539 > 1.

    Before the fix the unfactored ratio 25/28 = 0.893 passed.
    """
    result = dnv_combined_loading_check(
        M_Sd=0.0, S_Sd=0.0, p_li=0.0, p_e=25.0, **SYNTHETIC,
    )
    assert result["p_c"] == pytest.approx(28.0, rel=1e-10)
    assert result["utilization"] == pytest.approx(1.3701538584, rel=1e-9)
    assert result["pass"] is False


def test_6368_all_four_terms_by_hand():
    """M = 5 MN m, S = 10 MN, p_e = 14 MPa on the synthetic pipe.

    M_p = 350e6 * 0.95^2 * 0.05 = 15.79375e6 N m (f_y, not SMYS).
    S_p = 350e6 * pi * 0.95 * 0.05 = 52.228978e6 N.
    a = 1.311 * 5/15.79375 = 0.4150376; b = 1.311 * 10/52.228978 = 0.2510101.
    q = 1.311 * 14/28 = 0.6555.
    UF = (a + b^2)^2 + q^2 = 0.4780432^2 + 0.42968025 = 0.6582060.
    The legacy screen gave 0.6826841 (SMYS, pressure-containment gamma_SC,
    unfactored pressure, root of three squares).
    """
    result = dnv_combined_loading_check(
        M_Sd=5.0e6, S_Sd=10.0e6, p_li=0.0, p_e=14.0, **SYNTHETIC,
    )
    assert result["M_p"] == pytest.approx(15.79375e6, rel=1e-12)
    assert result["S_p"] == pytest.approx(350e6 * math.pi * 0.95 * 0.05, rel=1e-12)
    assert result["utilization"] == pytest.approx(0.6582059862, rel=1e-9)
    assert result["pass"] is True


@pytest.mark.parametrize(
    "p_e, expected_uf",
    [
        pytest.param(15.0, 1.710534, id="issue-6368"),
        pytest.param(15.03, 1.717383, id="between-X65-collapse-pressures"),
        pytest.param(1025 * 9.81 * 1495 / 1e6, 1.717977, id="1495m-seawater"),
    ],
)
def test_6368_issue_example_fails(p_e, expected_uf):
    """X65 at D/t = 30 fails even when the unfactored pressure ratio is below 1.

    With f_y = 432 MPa, p_p = 28.8 MPa and p_el = 16.849817 MPa,
    the collapse root is 15.035854 MPa. Both 15.03 MPa and the pressure
    at 1495 m lie above the old 448 MPa grade's root of 15.024131 MPa.
    D607 gives UF = (1.311 * p_e / p_c)^2 for these pressure-only cases.
    """
    result = dnv_combined_loading_check(
        D=0.3239, t=0.3239 / 30.0, mat=X65, M_Sd=0.0, S_Sd=0.0, p_li=0.0, p_e=p_e,
    )
    assert result["p_c"] == pytest.approx(15.035854, abs=5e-7)
    assert p_e < result["p_c"]
    assert result["pass"] is False
    assert result["utilization"] == pytest.approx((G * p_e / result["p_c"]) ** 2, rel=1e-12)
    assert result["utilization"] == pytest.approx(expected_uf, abs=5e-7)


# --- #6369: D/t range ---------------------------------------------------------


@pytest.mark.parametrize("d_over_t", [2.2, 2.5, 14.9])
def test_6369_wall_below_criterion_range_refused(d_over_t):
    """D/t below 15 (Sec. 5 D607) is refused; the #6369 pair was 2.2 and 2.5."""
    with pytest.raises(ValueError, match="D/t"):
        dnv_combined_loading_check(
            D=0.3239, t=0.3239 / d_over_t, mat=X52,
            M_Sd=50e3, S_Sd=-1000e3, p_li=0.0, p_e=0.0, safety_class="low",
        )


def test_6369_thicker_wall_never_raises_utilisation():
    """Issue #6369 loads, D/t 15 to 100: utilisation rises with D/t throughout."""
    ratios = np.linspace(15.0, 100.0, 171)
    utils = [
        dnv_combined_loading_check(
            D=0.3239, t=0.3239 / r, mat=X52,
            M_Sd=50e3, S_Sd=-1000e3, p_li=0.0, p_e=5.0, safety_class="low",
        )["utilization"]
        for r in ratios
    ]
    assert all(b > a for a, b in zip(utils, utils[1:]))


@pytest.mark.parametrize("d_over_t, in_range", [(15.0, True), (45.0, True), (46.0, False)])
def test_6369_above_45_flagged(d_over_t, in_range):
    result = dnv_combined_loading_check(
        D=0.3239, t=0.3239 / d_over_t, mat=X65, M_Sd=0.0, S_Sd=0.0, p_li=0.0, p_e=1.0,
    )
    assert result["d_over_t"] == pytest.approx(d_over_t, rel=1e-12)
    assert result["d_over_t_in_range"] is in_range


def test_6369_plastic_moment_refuses_wall_past_d_over_3():
    """dM_p/dt = f_y (D - t)(D - 3t) < 0 for t > D/3: D/t 2.5 refused, 3 kept.

    At D/t = 3 (D = 1, f_y = 1): M_p = (2/3)^2 / 3 = 4/27.
    """
    assert plastic_moment_capacity(1.0, 1.0 / 3.0, 1.0) == pytest.approx(4.0 / 27.0, rel=1e-12)
    with pytest.raises(ValueError, match="D/t below 3"):
        plastic_moment_capacity(1.0, 1.0 / 2.5, 1.0)


# --- #6370: load domains --------------------------------------------------------

BASE = dict(D=0.3239, t=0.3239 / 20.0, mat=X65, M_Sd=200e3, S_Sd=100e3, p_li=0.0, p_e=10.0)


@pytest.mark.parametrize(
    "name, value",
    [
        ("M_Sd", math.nan), ("S_Sd", math.nan), ("p_e", math.nan), ("p_li", math.nan),
        ("M_Sd", math.inf), ("S_Sd", -math.inf), ("p_e", math.inf),
        ("p_e", -5.0), ("p_li", -5.0),
        ("M_Sd", True), ("S_Sd", False), ("p_e", np.bool_(True)), ("p_li", None),
    ],
)
def test_6370_bad_load_refused(name, value):
    with pytest.raises(ValueError, match=name):
        dnv_combined_loading_check(**{**BASE, name: value})


def test_6370_numpy_and_negative_mechanical_loads_accepted():
    """A NumPy float load and negative M or S (compression) are valid numbers."""
    ref = dnv_combined_loading_check(**BASE)["utilization"]
    alt = dnv_combined_loading_check(
        **{**BASE, "M_Sd": np.float64(-200e3), "S_Sd": -100e3},
    )["utilization"]
    assert alt == pytest.approx(ref, rel=1e-12)


# --- #6371: net internal pressure ---------------------------------------------


def test_6371_net_internal_pressure_refused():
    """p_li = 20 > p_e = 10 MPa is the internal form (D605 Eq. 5.19), not p_c."""
    with pytest.raises(ValueError, match=r"internal overpressure.*D605, Eq\. 5\.19"):
        dnv_combined_loading_check(**{**BASE, "p_li": 20.0})


def test_6371_internal_pressure_up_to_p_e_lowers_pressure_term():
    """p_li acts as p_min: p_e - p_li = 14 - 7 = 7 MPa, q = 1.311 * 7/28 = 0.32775."""
    result = dnv_combined_loading_check(
        M_Sd=0.0, S_Sd=0.0, p_li=7.0, p_e=14.0, **SYNTHETIC,
    )
    assert result["utilization"] == pytest.approx(0.32775**2, rel=1e-10)
    equal = dnv_combined_loading_check(M_Sd=0.0, S_Sd=0.0, p_li=14.0, p_e=14.0, **SYNTHETIC)
    assert equal["utilization"] == 0.0


# --- #6369 round 2: walls exactly on a D/t limit --------------------------------
# Exact decimal walls whose float D/t lands one ulp outside the limit:
# 0.1065/0.0071 = 15 (float 14.999999999999998), 0.2025/0.0045 = 45
# (float 45.00000000000001), 0.009/0.003 = 3 (3.0 * 0.003 > 0.009 in floats).


def test_6369_wall_exactly_at_d_over_t_15_accepted():
    """DNV-OS-F101 (2013) Sec. 5 D607 range 15 <= D/t2 <= 45 includes 15."""
    assert 0.1065 / 0.0071 < 15.0  # the float trap this test guards
    result = dnv_combined_loading_check(
        D=0.1065, t=0.0071, mat=X65, M_Sd=10e3, S_Sd=0.0, p_li=0.0, p_e=1.0,
    )
    assert result["d_over_t"] == pytest.approx(15.0, rel=1e-12)
    assert result["d_over_t_in_range"] is True


def test_6369_wall_exactly_at_d_over_t_45_in_range():
    assert 0.2025 / 0.0045 > 45.0
    result = dnv_combined_loading_check(
        D=0.2025, t=0.0045, mat=X65, M_Sd=10e3, S_Sd=0.0, p_li=0.0, p_e=1.0,
    )
    assert result["d_over_t_in_range"] is True


def test_6369_plastic_moment_exact_d_over_t_3_kept():
    """M_p = f_y (D - t)^2 t = 1 * 0.006^2 * 0.003 = 1.08e-7 at D/t 3."""
    assert 3.0 * 0.003 > 0.009
    assert plastic_moment_capacity(0.009, 0.003, 1.0) == pytest.approx(1.08e-7, rel=1e-12)


def test_6369_tolerance_does_not_admit_real_violations():
    """A few ulps only: D/t 14.9999 and 45.0001 stay outside."""
    with pytest.raises(ValueError, match="D/t"):
        dnv_combined_loading_check(
            D=0.3239, t=0.3239 / 14.9999, mat=X65, M_Sd=0.0, S_Sd=0.0, p_li=0.0, p_e=1.0,
        )
    result = dnv_combined_loading_check(
        D=0.3239, t=0.3239 / 45.0001, mat=X65, M_Sd=0.0, S_Sd=0.0, p_li=0.0, p_e=1.0,
    )
    assert result["d_over_t_in_range"] is False
    with pytest.raises(ValueError, match="D/t below 3"):
        plastic_moment_capacity(1.0, 1.0 / 2.9999, 1.0)


@pytest.mark.parametrize("name", ["f_0", "E", "nu"])
@pytest.mark.parametrize("value", [None, True, "1"])
def test_6369_non_scalar_material_inputs_raise_type_error(name, value):
    """The collapse inputs keep main's TypeError (#6548), as documented."""
    with pytest.raises(TypeError):
        dnv_combined_loading_check(
            D=0.3239, t=0.0127, mat=X65, M_Sd=0.0, S_Sd=0.0, p_li=0.0, p_e=1.0,
            **{name: value},
        )


def test_6369_exact_limit_sweep():
    """t 1.0 to 200.0 mm in 0.1 mm steps, D = 15t, 45t, 3t as exact decimals."""
    from decimal import Decimal
    for k in range(10, 2001):
        t_dec = Decimal(k) / Decimal(10000)  # metres
        t = float(t_dec)
        for ratio, check in ((15, "low"), (45, "high")):
            r = dnv_combined_loading_check(
                D=float(t_dec * ratio), t=t, mat=X65,
                M_Sd=0.0, S_Sd=0.0, p_li=0.0, p_e=1.0,
            )
            assert r["d_over_t_in_range"] is True, (ratio, k)
        plastic_moment_capacity(float(t_dec * 3), t, 1.0)
