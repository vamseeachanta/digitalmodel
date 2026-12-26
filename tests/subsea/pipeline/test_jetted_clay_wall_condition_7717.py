"""Eq. (B.33) validity check of the jetted clay uplift, DNV-RP-F110 (October 2007).

F110 App. B.4.6, Eq. (B.33), p. 53: the trench-wall limit on Hcons holds for
K0 s'v tan(phi) < alpha su, with su the average shear strength of the intact
clay along the trench wall and K0 = 1 - sin(phi). The symbol list under the
equation does not define alpha or s'v, so both are caller inputs here.
Comparators are hand expansions of that inequality.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.pipeline.uplift_resistance import jetted_clay_uplift

BASE = dict(
    pipe_outer_diameter_m=0.5,
    cover_height_m=1.0,
    submerged_unit_weight_n_per_m3=6000.0,
    roughness=0.0,
    trench_width_m=1.5,
    fluidised_height_m=1.5,
    consolidation_coefficient_m2_per_year=0.75,
    time_years=1.0,
    wall_friction_angle_deg=25.0,
)
WALL = dict(wall_shear_strength_pa=10e3, wall_adhesion_factor=0.5,
            wall_vertical_effective_stress_pa=7.5e3)


def _lhs(sigma):
    phi = math.radians(25.0)
    return (1.0 - math.sin(phi)) * sigma * math.tan(phi)


def test_condition_met_matches_hand_expansion():
    res = jetted_clay_uplift(**BASE, **WALL)
    cond = res["hcons_condition"]
    assert cond["checked"] is True
    assert "Eq. (B.33), p. 53" in cond["basis"]
    assert cond["k0_sigma_v_tan_phi_pa"] == pytest.approx(_lhs(7.5e3), rel=1e-12)
    assert cond["k0_sigma_v_tan_phi_pa"] == pytest.approx(2019.28, abs=0.005)
    assert cond["alpha_su_pa"] == pytest.approx(5e3, rel=1e-12)
    assert cond["satisfied"] is True
    assert res["status"] == "established"
    assert "alpha" in cond["inputs_note"] and "s'v" in cond["inputs_note"]


def test_condition_not_met_leaves_hcons_not_established():
    res = jetted_clay_uplift(**{**BASE, **WALL, "wall_shear_strength_pa": 3e3})
    # alpha su = 1500 Pa < K0 s'v tan(phi) = 2019.28 Pa
    assert res["status"] == "not established"
    assert res["hcons_condition"]["satisfied"] is False
    assert "B.33" in res["reason"]
    assert "governing" not in res


def test_equality_is_not_met():
    sigma = 5e3 / _lhs(1.0)
    res = jetted_clay_uplift(**{**BASE, **WALL, "wall_vertical_effective_stress_pa": sigma})
    assert res["hcons_condition"]["satisfied"] is False


@pytest.mark.parametrize("angle,sigma,strength", [(25.0, 5571.288746440574, 3000.0),
                                                  (45.0, 17071.06781186548, 10000.0)])
def test_rounded_wall_equality_withholds_resistance(angle, sigma, strength):
    res = jetted_clay_uplift(**dict(BASE, wall_friction_angle_deg=angle),
                             **dict(WALL, wall_vertical_effective_stress_pa=sigma,
                                    wall_shear_strength_pa=strength))
    condition = res["hcons_condition"]
    assert condition["k0_sigma_v_tan_phi_pa"] == pytest.approx(0.5 * strength, abs=1e-10)
    assert condition["satisfied"] is False
    assert res["status"] == "not established"
    assert "governing" not in res


def test_without_wall_inputs_the_condition_stays_unchecked():
    res = jetted_clay_uplift(**BASE)
    assert res["status"] == "established"
    assert isinstance(res["hcons_condition"], str)
    assert "not checked" in res["hcons_condition"]


@pytest.mark.parametrize("missing", sorted(WALL))
def test_wall_inputs_come_together(missing):
    partial = {k: v for k, v in WALL.items() if k != missing}
    with pytest.raises(ValueError, match="together"):
        jetted_clay_uplift(**BASE, **partial)


@pytest.mark.parametrize("name,value", [("wall_shear_strength_pa", 0.0),
                                        ("wall_adhesion_factor", -0.1),
                                        ("wall_adhesion_factor", 1.5),
                                        ("wall_vertical_effective_stress_pa", float("nan")),
                                        ("wall_shear_strength_pa", True)])
def test_bad_wall_inputs_are_refused(name, value):
    with pytest.raises((TypeError, ValueError)):
        jetted_clay_uplift(**{**BASE, **WALL, name: value})
