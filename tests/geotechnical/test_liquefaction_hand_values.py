"""Liquefaction triggering checked against hand values.

``tests/workflows/test_durable_workflows.py::test_liquefaction_seed_idriss_closed_form``
builds its expected factor of safety from ``layer.csr``, the value under
test, so a wrong CSR inside ``assess_liquefaction`` (for example the total
and effective stresses swapped) still passes there (the workflow registry
golden run catches that one). Its rd checks also copy two branch formulas
but never probe the branch limits. The #7103 tests cover deeper layers at
25 and 31 m. These cases check both sides of each cutoff and the workflow
layer against independent hand values.

Formulas (Youd et al. 2001, NCEER summary paper, Eqs. 1, 2a-b, 4, 23, 24):
    rd = 1 - 0.00765 z            z <= 9.15 m      (Youd Eq. 2a)
    rd = 1.174 - 0.0267 z         9.15 < z <= 23 m (Youd Eq. 2b)
    CSR = 0.65 (a_max/g) (sigma_v / sigma_v') rd
    CRR7.5 = 1/(34 - N) + N/135 + 50/(10 N + 45)**2 - 1/200
    MSF = 10**2.24 / Mw**2.56 (Youd et al. 2001 Eq. 24, #9689)
Youd et al. stop Eq. 2 at 23 m and place deeper use outside the verified
range of the simplified procedure. The module's two deeper branches are an
extension, taken from Utah DOT report UT-21.20 (2021), Eq. 13:
    rd = 0.744 - 0.008 z          23 < z <= 30 m
    rd = 0.5                      z > 30 m
The 25, 30 and 35 m cases below pin that extension only; they are not
checks of Youd et al. and do not show the method holds deeper than 23 m.
"""

import math

import pytest

from digitalmodel.geotechnical.liquefaction import (
    assess_liquefaction,
    stress_reduction_factor,
)


def _layer():
    # a_max = 0.25 g, Mw 7.0, z = 3 m, sigma_v = 54 kPa, sigma_v' = 34 kPa,
    # (N1)60cs = 8.
    res = assess_liquefaction(
        pga_g=0.25,
        magnitude=7.0,
        layers=[{"depth_m": 3.0, "sigma_v_kpa": 54.0,
                 "sigma_v_eff_kpa": 34.0, "N1_60cs": 8.0}],
        required_factor_of_safety=1.2,
    )
    return res, res.layers[0]


def test_layer_csr_uses_total_over_effective_stress():
    # CSR = 0.65 * 0.25 * (54/34) * 0.97705 = 0.2521651.
    # Swapping the stresses gives 0.65 * 0.25 * (34/54) * 0.97705 = 0.09997.
    _, layer = _layer()
    assert layer.rd == pytest.approx(0.97705, rel=1e-12)
    assert layer.csr == pytest.approx(0.2521651103, rel=1e-9)


def test_layer_factor_of_safety_hand_value():
    # CRR7.5(8) = 1/26 + 8/135 + 50/125**2 - 0.005 = 0.0959208
    # MSF(7.0)  = 10**2.24 / 7**2.56 = 1.192749
    # FS        = 0.0959208 / 0.2521651 * 1.192749 = 0.453708
    res, layer = _layer()
    assert layer.crr75 == pytest.approx(0.0959207977, rel=1e-9)
    assert layer.msf == pytest.approx(1.1927488804, rel=1e-9)
    assert layer.factor_of_safety == pytest.approx(0.4537083815, rel=1e-9)
    assert layer.liquefies is True
    assert res.screening_status == "fail"


@pytest.mark.parametrize(
    ("depth_m", "rd"),
    [
        (9.15, 0.9300025),   # 1 - 0.00765 * 9.15 (upper end of branch 1)
        # The next float above each cutoff must use the next branch.
        (math.nextafter(9.15, math.inf), 0.929695),  # 1.174 - 0.0267 * 9.15
        (9.5, 0.92035),      # 1.174 - 0.0267 * 9.5
        (23.0, 0.5599),      # 1.174 - 0.0267 * 23 (upper end of branch 2)
        (math.nextafter(23.0, math.inf), 0.56),     # 0.744 - 0.008 * 23
        (25.0, 0.544),       # 0.744 - 0.008 * 25 (UT-21.20 extension)
        (30.0, 0.504),       # 0.744 - 0.008 * 30 (UT-21.20, end of branch 3)
        (math.nextafter(30.0, math.inf), 0.5),
        (35.0, 0.5),         # UT-21.20 extension: constant below 30 m
    ],
)
def test_rd_branch_limits(depth_m, rd):
    assert stress_reduction_factor(depth_m) == pytest.approx(rd, rel=1e-12)
