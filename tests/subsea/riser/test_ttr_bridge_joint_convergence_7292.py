# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: stepped stress joint of the modular bridge against the screen.

``to_modular_spec`` writes a linearly tapered stress joint as ``n`` stepped
sections at the taper wall of each section midpoint, and sets the tensioner
target to ``TF sum(w_i L_i)``. ``screen_ttr_tapered_stress_joint`` integrates
the joint weight exactly. ``stress_joint_step_difference`` reports the
difference of the two weights and of the two top tensions.

Comparator (``math`` only): the submerged weight per length is quadratic in
``z`` along the joint (areas in OD^2, OD linear in z), so the midpoint-rule
error of the stepped sum is exactly ``c2 Lj^3 / (12 n^2)`` with
``c2 = (w(0) - 2 w(Lj/2) + w(Lj)) / (2 (Lj/2)^2)``. Inputs are the synthetic
screening values (assumed) of the other #7292 bridge tests, not catalogue
rows. No OrcaFlex licence is used.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.riser import ttr_cases

G = 9.80665
OD, WT = 0.27305, 0.020244
BORE = OD - 2 * WT
RISER = {
    "outer_diameter_m": OD, "wall_thickness_m": WT, "inner_strings": [],
    "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": 207.0e9,
    "contents_density_kg_m3": 800.0,
}
CRITERIA = {"minimum_tension_factor": 1.3, "stroke_capacity_m": 7.5}
BASIS = "synthetic generic 10.75 in casing; assumed values, not a design"
BRIDGE = {
    "drag_coefficient": 1.2, "added_mass_coefficient": 1.0, "poisson_ratio": 0.3,
    "segment_length_m": 10.0, "tensioner_count": 4, "tensioner_stiffness_kn_per_m": 500.0,
    "tensioner_radius_m": 3.0, "tensioner_height_m": 8.0,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0,
}
LJ, TB = 20.0, 0.050


def _joint(n: int) -> dict:
    return {"length_m": LJ, "base_wall_thickness_m": TB, "section_count": n,
            "wellhead_bending_stiffness_kn_m_per_rad": 1.0e6}


def _case():
    return ttr_cases.ttr_case(
        host_type="tlp", water_depth_m=1000.0, top_elevation_m=20.0,
        seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=40.0,
        current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)


def _w_at(z: float) -> float:
    """Submerged weight per length [N/m] at height z on the joint, bore BORE."""
    t = TB + (WT - TB) * z / LJ
    od = BORE + 2 * t
    steel = math.pi / 4 * (od**2 - BORE**2)
    return G * (7850 * steel + 800 * math.pi / 4 * BORE**2 - 1025 * math.pi / 4 * od**2)


def _c2() -> float:
    return (_w_at(0.0) - 2 * _w_at(LJ / 2) + _w_at(LJ)) / (2 * (LJ / 2) ** 2)


def _exact_weight() -> float:
    # Simpson's rule is exact for the quadratic joint weight; the rest is uniform.
    joint = LJ / 6 * (_w_at(0.0) + 4 * _w_at(LJ / 2) + _w_at(LJ))
    return joint + _w_at(LJ) * (1020.0 - LJ) + 1025 * G * math.pi * OD**2 / 4 * 20


@pytest.mark.parametrize("n", [1, 2, 4, 8, 16])
def test_weight_difference_is_the_midpoint_rule_error(n):
    r = ttr_cases.stress_joint_step_difference(_case(), stress_joint=_joint(n))
    assert r["section_count"] == n
    assert r["screen_weight_n"] == pytest.approx(_exact_weight(), rel=1e-12)
    assert r["weight_difference_n"] == pytest.approx(
        _c2() * LJ**3 / (12 * n**2), rel=1e-6)
    assert r["written_weight_n"] == pytest.approx(
        r["screen_weight_n"] - r["weight_difference_n"], abs=1e-9)
    assert r["relative_difference"] == pytest.approx(
        r["weight_difference_n"] / r["screen_weight_n"], rel=1e-12)


def test_written_target_is_the_bridge_tensioner_tension():
    case = _case()
    r = ttr_cases.stress_joint_step_difference(case, stress_joint=_joint(4))
    spec = ttr_cases.to_modular_spec(case, bridge=BRIDGE, stress_joint=_joint(4))
    assert r["written_top_tension_n"] == pytest.approx(
        spec["riser"]["tensioners"][0]["total_tension"] * 1000, rel=1e-12)
    assert r["screen_top_tension_n"] == pytest.approx(1.5 * _exact_weight(), rel=1e-12)
    assert r["top_tension_difference_n"] == pytest.approx(
        1.5 * r["weight_difference_n"], rel=1e-9)


def test_difference_falls_by_four_per_doubling_of_the_section_count():
    d = [ttr_cases.stress_joint_step_difference(_case(), stress_joint=_joint(n))
         ["weight_difference_n"] for n in (2, 4, 8)]
    assert d[0] / d[1] == pytest.approx(4.0, rel=1e-6)
    assert d[1] / d[2] == pytest.approx(4.0, rel=1e-6)
    # A convex taper (c2 > 0): the stepped sections underweight the joint.
    assert _c2() > 0 and all(x > 0 for x in d)


def test_joint_inputs_are_checked_as_in_the_bridge():
    bad = _joint(4)
    bad["base_wall_thickness_m"] = WT / 2
    with pytest.raises(ValueError, match="below the riser wall"):
        ttr_cases.stress_joint_step_difference(_case(), stress_joint=bad)


def test_waterline_through_joint():
    # Synthetic 30 m casing. Waterline halfway up a 20 m joint.
    case = _case()
    case["environment"]["water_depth_m"] = 10
    case["load_case"]["top_offset_m"] = 0
    out = ttr_cases.stress_joint_step_difference(case, stress_joint=_joint(2))
    displacement = 1025 * G * math.pi / 4

    def dry(z):
        diameter = BORE + 2 * (TB + (WT - TB) * z / LJ)
        return _w_at(z) + displacement * diameter**2

    # Integrate each half separately by Simpson's rule and midpoint quadrature.
    upper = 10 * dry(20)
    exact = upper + 10 / 6 * (_w_at(0) + 4 * _w_at(5) + _w_at(10)
                             + dry(10) + 4 * dry(15) + dry(20))
    assert out["screen_weight_n"] == pytest.approx(exact, rel=1e-12)
    assert out["written_weight_n"] == pytest.approx(upper + 10 * (_w_at(5) + dry(15)), rel=1e-12)
