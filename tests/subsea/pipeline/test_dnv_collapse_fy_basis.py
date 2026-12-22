"""DNV collapse resistance and check basis, DNV-OS-F101 (October 2013) (#5792).

Sec. 5 D401: Eq. 5.10 criterion p_e - p_min <= p_c / (gamma_m gamma_SC), no
gamma_inc; Eq. 5.12 plastic collapse with f_y = (SMYS - f_y,temp) alpha_U
(Eq. 5.4), alpha_U = 0.96; gamma_SC from the other-limit-states row, 1.14 for
normal. Hand values are from issue #5792 (benchmark cases
dnv-collapse-pressure-fy and dnv-external-collapse-util) and are written out,
independent of the production constants.
"""

import pytest

from digitalmodel.code_checks.dnv_os_f101 import collapse_pressure
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import (
    dnv_collapse_pressure,
    dnv_external_collapse_check,
)
from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial

D, T = 0.3239, 0.0159  # m
MAT = PipeMaterial("X65", SMYS=450.0, SMTS=535.0)
P_C = 36.2947  # MPa, f_y = 0.96 x 450 = 432 MPa (37.4116 with SMYS before #5792)


def test_collapse_pressure_uses_fy():
    assert dnv_collapse_pressure(D, T, MAT, f_0=0.005) == pytest.approx(P_C, abs=5e-5)


def test_collapse_pressure_matches_code_checks_at_fy_432():
    shared = collapse_pressure(D, T, 432.0, 207000.0, ovality=0.005, poisson_ratio=0.3)
    assert dnv_collapse_pressure(D, T, MAT) == pytest.approx(shared, rel=1e-9)


def test_external_collapse_utilisation_normal_class():
    # 1500 m, 1025 kg/m3: p_e = 15.0829 MPa. U = 15.0829 / (36.2947 / (1.15 x 1.14))
    # = 0.5448 (0.5804 before #5792: SMYS, gamma_inc 1.1, gamma_SC 1.138).
    result = dnv_external_collapse_check(depth=1500.0, D=D, t=T, mat=MAT)
    assert result["p_water"] == pytest.approx(15.0829, abs=5e-5)
    assert result["p_allowable"] == pytest.approx(P_C / (1.15 * 1.14), rel=2e-6)
    assert result["utilization"] == pytest.approx(0.5448, abs=5e-5)
    assert result["standard_compliance"] == "NOT_EVALUATED"


@pytest.mark.parametrize("safety_class, gamma_sc", [("low", 1.04), ("high", 1.26)])
def test_external_collapse_gamma_sc_row(safety_class, gamma_sc):
    result = dnv_external_collapse_check(
        depth=1500.0, D=D, t=T, mat=MAT, safety_class=safety_class
    )
    assert result["p_allowable"] == pytest.approx(P_C / (1.15 * gamma_sc), rel=2e-6)
