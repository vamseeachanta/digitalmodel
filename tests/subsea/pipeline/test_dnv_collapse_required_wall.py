"""Required wall for DNV system collapse (aceengineer-website#1006).

Criterion (DNV-OS-F101, October 2013, Sec. 5 D401, Eq. 5.10), as in
``dnv_external_collapse_check``: ``p_water <= p_c(t1) / (gamma_m gamma_SC)``.
The required t1 is the wall at utilisation 1; the nominal wall adds the
fabrication tolerance and the corrosion allowance (t1 = t - t_fab - t_corr).

Pinned case: issue #6383, D 0.3239 m, D/t 20 (t 0.016195 m), SMYS 450 MPa,
f_0 0.005, E 207 GPa, nu 0.3, seamless: p_c = 37.3599 MPa. At the normal
class, p_c / (1.15 x 1.14) = 28.4973 MPa, which is 2834.0 m of 1025 kg/m3
seawater at g 9.81 m/s2. At that depth the required t1 is D / 20 again.
"""

import math

import pytest

from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import (
    dnv_collapse_required_wall,
    dnv_external_collapse_check,
)

D = 0.3239
T = D / 20.0
MAT = PipeMaterial("X65", SMYS=450.0, SMTS=535.0)
P_C_SEAMLESS = 37.3599  # MPa, issue #6383
DEPTH_AT_UNITY = P_C_SEAMLESS / (1.15 * 1.14) * 1.0e6 / (1025.0 * 9.81)


def test_pinned_6383_case_gives_back_its_wall():
    assert DEPTH_AT_UNITY == pytest.approx(2834.0, abs=0.1)
    res = dnv_collapse_required_wall(DEPTH_AT_UNITY, D, MAT)
    assert res["t1_required"] == pytest.approx(T, rel=1e-5)
    assert res["nominal_wall_required"] == pytest.approx(T, rel=1e-5)
    assert res["utilization"] == pytest.approx(1.0, rel=1e-9)
    assert res["p_water"] == pytest.approx(28.4973, rel=1e-5)
    assert res["p_c"] == pytest.approx(P_C_SEAMLESS, rel=1e-5)


def test_required_t1_is_the_check_limit():
    res = dnv_collapse_required_wall(1500.0, D, MAT, safety_class="high")
    t1 = res["t1_required"]
    at = dnv_external_collapse_check(1500.0, D, t1, MAT, safety_class="high")
    assert at["utilization"] == pytest.approx(1.0, rel=1e-9)
    assert not dnv_external_collapse_check(1500.0, D, t1 * 0.999, MAT, safety_class="high")["pass"]
    assert dnv_external_collapse_check(1500.0, D, t1 * 1.001, MAT, safety_class="high")["pass"]


def test_fabrication_tolerance_and_corrosion_are_added_to_t1():
    res = dnv_collapse_required_wall(DEPTH_AT_UNITY, D, MAT, t_fab=0.0015, t_corr=0.003)
    assert res["t1_required"] == pytest.approx(T, rel=1e-5)
    assert res["nominal_wall_required"] == pytest.approx(T + 0.0045, rel=1e-5)


def test_welded_pipe_and_higher_class_need_more_wall():
    base = dnv_collapse_required_wall(2000.0, D, MAT)["t1_required"]
    assert dnv_collapse_required_wall(2000.0, D, MAT, alpha_fab=0.85)["t1_required"] > base
    assert dnv_collapse_required_wall(2000.0, D, MAT, safety_class="high")["t1_required"] > base


def test_result_keeps_the_not_evaluated_qualification():
    res = dnv_collapse_required_wall(1000.0, D, MAT)
    assert res["standard_compliance"] == "NOT_EVALUATED"
    assert "fabrication_factor" in res["not_evaluated"]


@pytest.mark.parametrize("depth", [0.0, -1.0, math.nan])
def test_no_water_pressure_is_refused(depth):
    with pytest.raises(ValueError, match="depth"):
        dnv_collapse_required_wall(depth, D, MAT)


@pytest.mark.parametrize("name", ["t_fab", "t_corr"])
def test_negative_allowance_is_refused(name):
    with pytest.raises(ValueError, match=name):
        dnv_collapse_required_wall(1000.0, D, MAT, **{name: -0.001})


def test_demand_no_wall_below_half_the_diameter_can_carry_is_refused():
    with pytest.raises(ValueError, match="D/2"):
        dnv_collapse_required_wall(200000.0, D, MAT)
