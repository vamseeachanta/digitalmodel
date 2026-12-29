"""Imperfection-triggered lateral buckling, DNV-RP-F110 (October 2007) Sec. 6.3.3 (#7299).

F110 (2007) p. 25, Step 1b, after Hobbs (1984):
    Lbar = [(EI)^3 / ((fL_LB)^2 E As)]^0.125            Eq. (11)
    S_inf = 2.29 EI / Lbar^2                            Eq. (10)
    R_inf = 2.41 (D - t) sqrt(E t / fL_LB)              Eq. (13)
    Assumed infinite-mode check: S(op) < S_inf(100 yr), S(des) < S_inf(1 yr)   Eq. (9)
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
    figure_6_6_outcome,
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
    assert ok["eq9_pass"] is True
    fail = no_buckling_check(s_op_n=8.0e5, s_des_n=1.2e6, s_inf_100yr_n=1.0e6,
                             s_inf_1yr_n=1.1e6)
    assert fail["operating_ok"] is True and fail["design_ok"] is False
    assert fail["eq9_pass"] is False
    assert fail["source"].startswith(SOURCE)
    assert any("k_mb" in gap for gap in fail["gaps"])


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


# --- Figure 6-6 (p. 25): design flow for imperfection-triggered buckling ------
# Assumed flow pending verification. Entry is the Step 1a outcome. The No Buckling
# column checks S < S_inf, then R > R_inf, then S < S(R); a failed S < S_inf or
# S < S(R) moves to the Maybe Buckling column, where every limit is multiplied
# by k_mb. A failed k_mb S < k_mb S_inf or k_mb S(R) check goes to Engineering
# Evaluation (dashed line to Buckling). Buckling at entry stays Buckling.
# Inputs are round numbers for the logic only, not soil or pipe values.
BASE = dict(s_inf_100yr_n=1.0e6, s_inf_1yr_n=1.2e6, r_inf_100yr_m=1700.0,
            r_inf_1yr_m=1500.0, s_r_100yr_n=0.9e6, s_r_1yr_n=1.0e6)


def _flow(**kw):
    args = dict(BASE, entry="no_buckling", s_op_n=0.8e6, s_des_n=0.9e6,
                r_op_m=2000.0, r_des_m=2000.0)
    args.update(kw)
    return figure_6_6_outcome(**args)


def test_figure_6_6_no_buckling_by_capacity_and_radius():
    out = _flow()
    assert out["outcome"] == "no_buckling"
    assert [c["check"] for c in out["path"]] == ["S < S_inf", "R > R_inf"]
    assert "Figure 6-6" in out["source"]


def test_figure_6_6_no_buckling_by_radius_capacity():
    # R(op) 1600 m < R_inf 1700 m; then S(op) 0.8e6 < S(R) 0.9e6 and
    # S(des) 0.9e6 < 1.0e6: No Buckling, no k_mb needed.
    out = _flow(r_op_m=1600.0)
    assert out["outcome"] == "no_buckling"
    assert [c["check"] for c in out["path"]] == ["S < S_inf", "R > R_inf", "S < S(R)"]


def test_figure_6_6_radius_capacity_failure_moves_to_maybe_column():
    # S(op) 0.95e6 > S(R) 0.9e6 -> Maybe column with k_mb 1.5:
    # 0.95e6 < 1.5e6 and 0.9e6 < 1.8e6; R 1600 > 1.5 x 1700 = 2550 fails;
    # 0.95e6 < 1.35e6 and 0.9e6 < 1.5e6 -> Maybe Buckling.
    out = _flow(s_op_n=0.95e6, r_op_m=1600.0, k_mb=1.5)
    assert out["outcome"] == "maybe_buckling"
    assert [c["check"] for c in out["path"]] == [
        "S < S_inf", "R > R_inf", "S < S(R)",
        "S < k_mb S_inf", "R > k_mb R_inf", "S < k_mb S(R)"]
    assert out["path"][4]["operating"]["limit"] == pytest.approx(2550.0)


def test_figure_6_6_capacity_failure_with_k_mb_goes_to_engineering_evaluation():
    # S(op) 1.6e6 > 1.0e6, then > 1.5 x 1.0e6 = 1.5e6.
    out = _flow(s_op_n=1.6e6, k_mb=1.5)
    assert out["outcome"] == "engineering_evaluation"
    assert out["path"][-1]["check"] == "S < k_mb S_inf"
    assert out["path"][-1]["passed"] is False


def test_figure_6_6_maybe_column_radius_capacity_failure():
    # Enter at Maybe: 1.4e6 < 1.5e6, 1.0e6 < 1.8e6; R 2000 < 2550 fails;
    # S(op) 1.4e6 > 1.5 x 0.9e6 = 1.35e6 -> Engineering Evaluation.
    out = _flow(entry="maybe_buckling", s_op_n=1.4e6, s_des_n=1.0e6, k_mb=1.5)
    assert out["outcome"] == "engineering_evaluation"
    assert [c["check"] for c in out["path"]] == [
        "S < k_mb S_inf", "R > k_mb R_inf", "S < k_mb S(R)"]


def test_figure_6_6_maybe_entry_by_radius():
    out = _flow(entry="maybe_buckling", r_op_m=2600.0, r_des_m=2300.0, k_mb=1.5)
    assert out["outcome"] == "maybe_buckling"
    assert [c["check"] for c in out["path"]] == ["S < k_mb S_inf", "R > k_mb R_inf"]


def test_figure_6_6_design_condition_alone_fails():
    # S(op) passes but S(des) 1.3e6 > S_inf(1 yr) 1.2e6: both must hold.
    out = _flow(s_des_n=1.3e6, k_mb=1.5)
    assert out["path"][0]["passed"] is False
    assert out["path"][0]["operating"]["passed"] is True
    assert out["outcome"] == "maybe_buckling"


def test_figure_6_6_buckling_entry_stays_buckling():
    out = _flow(entry="buckling")
    assert out["outcome"] == "buckling" and out["path"] == []


def test_figure_6_6_needs_k_mb_only_in_the_maybe_column():
    with pytest.raises(ValueError, match="k_mb"):
        _flow(s_op_n=1.6e6)
    assert _flow(k_mb=None)["outcome"] == "no_buckling"


@pytest.mark.parametrize("kw", [{"entry": "unknown"}, {"k_mb": 0.9, "s_op_n": 1.6e6},
                                {"r_op_m": -1.0}, {"s_inf_1yr_n": 0.0}])
def test_figure_6_6_refuses_invalid_inputs(kw):
    with pytest.raises(ValueError):
        _flow(**kw)


def test_infinite_mode_pass_leaves_radius_decision_open():
    loads = dict(s_op_n=950000, s_des_n=1000000,
                 s_inf_100yr_n=1045290.3942, s_inf_1yr_n=1045290.3942)
    screen = no_buckling_check(**loads)
    assert screen["no_buckling"] is None
    assert screen["eq9_pass"] is True
    # The hand case above gives 600 N/m x 1500 m = 900 kN for each period.
    flow = _flow(**loads, r_op_m=1500, r_des_m=1500,
                 r_inf_100yr_m=1738.505, r_inf_1yr_m=1738.505,
                 s_r_100yr_n=900000, s_r_1yr_n=900000, k_mb=1.5)
    assert flow["outcome"] == "maybe_buckling"
    check = flow["path"][2]
    for condition, ratio in (("operating", 19 / 18), ("design", 10 / 9)):
        assert check[condition]["value"] / check[condition]["limit"] == pytest.approx(ratio)
        assert check[condition]["passed"] is False


def test_assumed_period_pairing_with_load_between_capacities():
    # Equal compression isolates the assumed pairing of operation with 100 years
    # and design with 1 year. Only the 1,200 kN limit clears 1,100 kN.
    loads = dict(s_op_n=1.1e6, s_des_n=1.1e6, s_inf_100yr_n=1.0e6, s_inf_1yr_n=1.2e6)
    screen = no_buckling_check(**loads)
    assert screen["operating_ratio"] == pytest.approx(11 / 10)
    assert screen["design_ratio"] == pytest.approx(11 / 12)
    flow = _flow(**loads, k_mb=1.5)
    first = flow["path"][0]
    assert first["operating"]["passed"] is screen["operating_ok"] is False
    assert first["design"]["passed"] is screen["design_ok"] is True
    assert flow["outcome"] == "maybe_buckling"


def test_step_1b_identifies_unverified_provisions():
    screen = no_buckling_check(s_op_n=1, s_des_n=1, s_inf_100yr_n=2, s_inf_1yr_n=2)
    for result in (screen, _flow()):
        assert "assumed" in result["source"]
        for reference in ("Eq. (7)", "Eq. (9)", "Eq. (12)", "Figure 6-6"):
            assert any(reference in gap and "assumed" in gap for gap in result["gaps"])
        assert "dimensionally inconsistent" not in " ".join(result["gaps"])
