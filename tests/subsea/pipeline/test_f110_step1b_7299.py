"""Imperfection-triggered lateral buckling, DNV-RP-F110 (October 2007) Sec. 6.3.3 (#7299).

F110 (2007) p. 25, Step 1b, after Hobbs (1984):
    Lbar = [(EI)^3 / ((fL_LB)^2 E As)]^0.125            Eq. (11)
    S_inf = 2.29 EI / Lbar^2                            Eq. (10)
    R_inf = 2.41 (D - t) sqrt(E t / fL_LB)              Eq. (13)
    no buckling: S(op) < S_inf(100 yr), S(des) < S_inf(1 yr)   Eq. (9)
p. 26: S_LB = fL_LB R_LB                                Eq. (14)

Hand case (inputs for the arithmetic only, not a soil value): OD 0.3239 m,
t 0.0159 m, E 207 GPa, fL_LB 600 N/m.
    As = pi/4 (0.3239^2 - 0.2921^2) = 0.01538501 m^2
    EI = 207e9 x 1.829216e-4 = 3.786477e7 N m^2
    (EI)^3 = 5.42876e22; fL^2 E As = 1.146492e15; ratio 4.73508e7; Lbar = 9.107872 m
    S_inf = 2.29 x 3.786477e7 / 9.107872^2 = 1.045290e6 N
    R_inf = 2.41 x 0.3080 x sqrt(207e9 x 0.0159 / 600) = 1738.505 m
    S_LB at R_LB 1500 m = 600 x 1500 = 9.0e5 N
"""
import math

import pytest

from digitalmodel.subsea.pipeline.global_buckling.f110_step1b import (
    SOURCE,
    hobbs_infinite_capacity,
    imperfection_radius,
    no_buckling_check,
    radius_capacity,
)

OD, T, E, F = 0.3239, 0.0159, 207e9, 600.0
AS = math.pi / 4 * (OD**2 - (OD - 2 * T) ** 2)
EI = E * math.pi / 64 * (OD**4 - (OD - 2 * T) ** 4)


def test_infinite_mode_capacity_hand_values():
    out = hobbs_infinite_capacity(bending_stiffness_nm2=EI, e_modulus_pa=E,
                                  steel_area_m2=AS, lateral_resistance_lb_n_per_m=F)
    assert out["buckle_length_m"] == pytest.approx(9.107872, rel=1e-6)
    assert out["capacity_n"] == pytest.approx(1.045290e6, rel=1e-6)
    assert "Eq. (10)" in out["source"] and "Eq. (11)" in out["source"]


def test_imperfection_radius_hand_value():
    out = imperfection_radius(outer_diameter_m=OD, wall_thickness_m=T, e_modulus_pa=E,
                              lateral_resistance_lb_n_per_m=F)
    assert out["radius_m"] == pytest.approx(1738.505, rel=1e-6)
    assert "Eq. (13)" in out["source"]


def test_radius_capacity_hand_value():
    out = radius_capacity(lateral_resistance_lb_n_per_m=F, lower_bound_radius_m=1500.0)
    assert out["capacity_n"] == pytest.approx(9.0e5, rel=1e-12)
    assert "Eq. (14)" in out["source"]


def test_no_buckling_check_both_conditions():
    ok = no_buckling_check(s_op_n=8.0e5, s_des_n=9.0e5, s_inf_100yr_n=1.0e6, s_inf_1yr_n=1.1e6)
    assert ok["no_buckling"] is True
    fail = no_buckling_check(s_op_n=8.0e5, s_des_n=1.2e6, s_inf_100yr_n=1.0e6,
                             s_inf_1yr_n=1.1e6)
    assert fail["operating_ok"] is True and fail["design_ok"] is False
    assert fail["no_buckling"] is False
    assert fail["source"].startswith(SOURCE)
    assert any("Maybe Buckling" in gap for gap in fail["gaps"])


@pytest.mark.parametrize("kwargs", [
    {"bending_stiffness_nm2": 0.0}, {"e_modulus_pa": math.nan},
    {"steel_area_m2": -1.0}, {"lateral_resistance_lb_n_per_m": 0.0},
])
def test_capacity_refuses_invalid_inputs(kwargs):
    args = {"bending_stiffness_nm2": EI, "e_modulus_pa": E, "steel_area_m2": AS,
            "lateral_resistance_lb_n_per_m": F, **kwargs}
    with pytest.raises(ValueError):
        hobbs_infinite_capacity(**args)


def test_radius_refuses_wall_not_thinner_than_diameter():
    with pytest.raises(ValueError):
        imperfection_radius(outer_diameter_m=0.1, wall_thickness_m=0.1, e_modulus_pa=E,
                            lateral_resistance_lb_n_per_m=F)
