"""DNV collapse resistance and check basis, DNV-OS-F101 (October 2013) (#5792).

Sec. 5 D401: Eq. 5.10 criterion p_e - p_min <= p_c / (gamma_m gamma_SC), no
gamma_inc; Eq. 5.13 plastic collapse with f_y = (SMYS - f_y,temp) alpha_U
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


# ---------------------------------------------------------------------------
# Second read, round 1 (#5803): minimum wall and ovality floor for the pass flag
# ---------------------------------------------------------------------------

from digitalmodel.subsea.pipeline.pipeline_pressure import MATERIAL_LIBRARY  # noqa: E402
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import (  # noqa: E402
    WallThicknessSizingWorkflow,
)

SIZING = {
    "outer_diameter_m": 0.3239,
    "design_pressure_MPa": 15,
    "depth_m": 500,
    "material": "X65",
    "safety_class": "normal",
    "corrosion_allowance_m": 0,
    "fab_tol_pct": 12.5,
}


def test_sizing_workflow_checks_collapse_on_minimum_wall_t1():
    # X65 library SMYS 450 MPa, f_y = 432 MPa. The first passing wall
    # on the collapse sizing bisection grid is 8.266004417 mm.
    # t1 = 8.266004417 x (1 - 0.125) = 7.232753865 mm, D/t1 = 44.782389.
    # p_el = 2 x 207000 / 44.782389^3 / 0.91 = 5.065673 (5.0657), p_p =
    # 2 x 432.0 / 44.782389 = 19.293298; cubic root p_c = 4.767184 MPa (see
    # test_sizing_hand_check_values_reproduce). Allowable 4.767184 / (1.15 x 1.14)
    # = 3.63630 MPa; p_e = 1025 x 9.81 x 500 / 1e6 = 5.027625 MPa; U = 1.38262.
    # On the nominal wall the check gave U = 0.93688, a false pass.
    result = WallThicknessSizingWorkflow({"pipeline": SIZING}).run()
    collapse = result["dnv_external_collapse"]
    assert result["t_min_m"] == pytest.approx(8.266004e-3, abs=5e-10)
    assert result["t_dnv_collapse_m"] == pytest.approx(7.232754e-3, abs=5e-10)
    assert collapse["p_water"] == pytest.approx(5.027625, abs=1e-9)
    assert collapse["p_c"] == pytest.approx(4.76718, abs=5e-6)
    assert collapse["p_allowable"] == pytest.approx(3.63630, abs=5e-6)
    assert collapse["utilization"] == pytest.approx(1.38262, abs=5e-6)
    assert collapse["pass"] is False


# Published hand check for the sizing case (test comment above and PR body).
HAND_D_OVER_T1 = 44.782389
HAND_P_EL = 5.065673
HAND_P_P = 19.293298
HAND_P_C = 4.767184


def _cubic_smallest_root(p_el, p_p, d_over_t, f_0=0.005):
    # (p - p_el)(p^2 - p_p^2) = p p_el p_p f_0 D/t, smallest positive root by
    # bisection on [0, min(p_el, p_p)], where the residual changes sign.
    def residual(p):
        return (p - p_el) * (p * p - p_p * p_p) - p * p_el * p_p * f_0 * d_over_t

    lo, hi = 0.0, min(p_el, p_p)
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if residual(lo) * residual(mid) <= 0.0:
            hi = mid
        else:
            lo = mid
    return 0.5 * (lo + hi)


def test_sizing_hand_check_values_reproduce():
    result = WallThicknessSizingWorkflow({"pipeline": SIZING}).run()
    d_over_t1 = 0.3239 / result["t_dnv_collapse_m"]
    assert d_over_t1 == pytest.approx(HAND_D_OVER_T1, abs=5e-7)
    p_el = 2.0 * 207000.0 / d_over_t1**3 / (1.0 - 0.3**2)
    assert p_el == pytest.approx(HAND_P_EL, abs=5e-7)
    assert round(p_el, 4) == 5.0657
    assert 2.0 * 432.0 / d_over_t1 == pytest.approx(HAND_P_P, abs=5e-7)
    # The printed inputs give the production root, within the test tolerance.
    hand = _cubic_smallest_root(HAND_P_EL, HAND_P_P, HAND_D_OVER_T1)
    assert hand == pytest.approx(HAND_P_C, abs=5e-7)
    assert hand == pytest.approx(result["dnv_external_collapse"]["p_c"], abs=5e-6)


def test_sizing_workflow_t1_deducts_corrosion_allowance():
    # t1 = t (1 - f) - c, the basis of dnv_wall_thickness.
    cfg = dict(SIZING, corrosion_allowance_m=0.001)
    result = WallThicknessSizingWorkflow({"pipeline": cfg}).run()
    assert result["t_dnv_collapse_m"] == pytest.approx(
        result["t_min_m"] * 0.875 - 0.001, rel=1e-12
    )


def test_direct_check_keeps_supplied_thickness():
    # The direct check uses t as given: the nominal 8.266004 mm wall gives
    # p_c = 7.03531 MPa, allowable 5.36637 MPa and U = 0.93688.
    result = dnv_external_collapse_check(
        depth=500.0, D=0.3239, t=8.266004417e-3, mat=MATERIAL_LIBRARY["X65"]
    )
    assert result["p_c"] == pytest.approx(7.03531, abs=5e-6)
    assert result["utilization"] == pytest.approx(0.93688, abs=5e-6)


def test_external_check_applies_minimum_ovality():
    # f_0 = 0.003 is raised to 0.005: p_c = 36.29466 MPa (f_y 432 MPa),
    # allowable 36.29466 / 1.311 = 27.68471 MPa, p_e = 1025 x 9.81 x 2850 / 1e6
    # = 28.6574625 MPa, U = 1.03514, fail. Unfloored f_0 = 0.003 gave
    # p_c = 38.18523 MPa and U = 0.98389, a false pass.
    result = dnv_external_collapse_check(
        depth=2850.0, D=D, t=T, mat=MAT, f_0=0.003
    )
    assert result["f_0"] == 0.005
    assert result["p_c"] == pytest.approx(36.29466, abs=5e-6)
    assert result["p_allowable"] == pytest.approx(27.68471, abs=5e-6)
    assert result["utilization"] == pytest.approx(1.03514, abs=5e-6)
    assert result["pass"] is False


def test_external_check_matches_code_checks_floor_below_minimum():
    shared = collapse_pressure(D, T, 432.0, 207000.0, ovality=0.003, poisson_ratio=0.3)
    result = dnv_external_collapse_check(depth=0.0, D=D, t=T, mat=MAT, f_0=0.003)
    assert result["p_c"] == pytest.approx(shared, rel=1e-9)


def test_raw_solver_keeps_zero_ovality():
    # The solver is not floored: f_0 = 0 returns min(p_el, p_p).
    # p_p = 432 x 2 x 0.0159 / 0.3239 = 42.41309 MPa < p_el = 53.81675 MPa.
    assert dnv_collapse_pressure(D, T, MAT, f_0=0.0) == pytest.approx(42.41309, abs=5e-6)


@pytest.mark.parametrize("f_0", [-0.001, float("nan")])
def test_external_check_rejects_invalid_ovality(f_0):
    with pytest.raises(ValueError):
        dnv_external_collapse_check(depth=100.0, D=D, t=T, mat=MAT, f_0=f_0)
