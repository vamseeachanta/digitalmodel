"""Fugro-05 CPT-based pile axial capacity in sand, as restated in Energies 13, 3128 (#7316)."""
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_axial_fugro05 import (
    SOURCE, fugro05_axial_capacity, fugro05_base_resistance_kpa, fugro05_equivalent_radius_m,
    fugro05_shaft_friction_kpa)


def _uniform(qc=10000.0, gamma=10.0, bottom=21.5, step=0.005):
    depth = np.linspace(0.0, bottom, round(bottom / step) + 1)
    return depth, np.full_like(depth, qc), gamma * depth


def test_equivalent_radius_is_the_steel_annulus_radius():
    # R* = (R^2 - Ri^2)^0.5 (Eq. 4 notes): D 2.0, Di 1.9 gives (1 - 0.9025)^0.5 = 0.3122499 m.
    assert fugro05_equivalent_radius_m(2.0, 1.9) == pytest.approx(0.0975 ** 0.5, rel=1e-12)
    assert fugro05_equivalent_radius_m(1.0, 0.0) == 0.5


def test_point_friction_worked_by_hand_compression_and_tension():
    # qc 20 MPa, s'v 100 kPa (= pref, so the stress term is 1), h 10 m, closed D 1.0 (R* 0.5):
    # h/R* = 20. Eq. 6: 0.08 x 20000 x 20^-0.9 = 1600 / 14.822689 = 107.94263 kPa.
    # Eq. 8: 0.045 x 20000 x 20^-0.85 = 900 / 12.760729 = 70.52888 kPa.
    comp = fugro05_shaft_friction_kpa([20000.0], [100.0], [10.0], 1.0, 0.0)
    assert comp[0] == pytest.approx(107.94263, rel=1e-6)
    ten = fugro05_shaft_friction_kpa([20000.0], [100.0], [10.0], 1.0, 0.0, tension=True)
    assert ten[0] == pytest.approx(70.52888, rel=1e-6)


def test_stress_term_exponents_differ_by_direction():
    # s'v 400 kPa: (400/100)^0.05 = 1.071773 in compression, (4)^0.15 = 1.231144 in tension.
    base_c = fugro05_shaft_friction_kpa([20000.0], [100.0], [10.0], 1.0, 0.0)[0]
    base_t = fugro05_shaft_friction_kpa([20000.0], [100.0], [10.0], 1.0, 0.0, tension=True)[0]
    c = fugro05_shaft_friction_kpa([20000.0], [400.0], [10.0], 1.0, 0.0)[0]
    t = fugro05_shaft_friction_kpa([20000.0], [400.0], [10.0], 1.0, 0.0, tension=True)[0]
    assert c / base_c == pytest.approx(4.0 ** 0.05, rel=1e-12)
    assert t / base_t == pytest.approx(4.0 ** 0.15, rel=1e-12)


def test_compression_friction_tapers_linearly_below_four_radii_and_is_continuous():
    # Eq. 7: for h/R* < 4, tau = 0.08 qc s^0.05 4^-0.9 (h / 4R*); it meets Eq. 6 at h = 4 R*
    # and is 0 at the tip. Tension (Eq. 8) holds the h/R* = 4 value instead.
    h = np.array([0.0, 1.0, 2.0 - 1e-12, 2.0, 2.0 + 1e-9])  # h/R* = 0, 2, ~4, 4, ~4
    tau = fugro05_shaft_friction_kpa([12000.0] * 5, [80.0] * 5, h, 1.0, 0.0)
    assert tau[0] == 0.0
    assert tau[1] == pytest.approx(0.5 * tau[3], rel=1e-12)
    assert tau[2] == pytest.approx(tau[3], rel=1e-9)
    assert tau[4] == pytest.approx(tau[3], rel=1e-8)
    ten = fugro05_shaft_friction_kpa([12000.0] * 3, [80.0] * 3, [0.0, 1.0, 2.0], 1.0, 0.0,
                                     tension=True)
    assert ten[0] == ten[1] == ten[2]


def test_base_resistance_worked_by_hand():
    # Eq. 13: qb0.1 = 8.5 qc,avg (pref / qc,avg)^0.5 Ar^0.25. qc,avg 10 MPa, closed (Ar 1):
    # 8.5 x 10000 x (100 / 10000)^0.5 = 8500 kPa. Open D 2.0, Di 1.9: Ar = 0.0975,
    # Ar^0.25 = 0.5587933, qb = 4749.743 kPa.
    assert fugro05_base_resistance_kpa(10000.0, 1.0) == pytest.approx(8500.0, rel=1e-12)
    assert fugro05_base_resistance_kpa(10000.0, 0.0975) == pytest.approx(4749.743, rel=1e-6)


def test_uniform_profile_closed_pile_matches_the_closed_form_integral():
    # Closed D 1.0 (R* 0.5), L 20 m, qc 10 MPa, s'v = 10 z. Compression shaft:
    # pi D int_0^L 0.08 qc (s'v/pref)^0.05 f(h) dz with f from Eqs. 6-7, integrated finely
    # here by a 1e-4 m midpoint rule in place of the module's trapezoid on 5 mm steps.
    depth, qc, sv = _uniform()
    cap = fugro05_axial_capacity(depth, qc, sv, outer_diameter_m=1.0, inner_diameter_m=0.0,
                                 penetration_m=20.0)
    z = np.arange(0.0, 20.0, 1e-4) + 5e-5
    h_r = (20.0 - z) / 0.5
    shape = np.where(h_r >= 4.0, np.maximum(h_r, 1e-300) ** -0.9, 4.0 ** -0.9 * h_r / 4.0)
    tau = 0.08 * 10000.0 * (10.0 * z / 100.0) ** 0.05 * shape
    expected_shaft = math.pi * 1.0 * float(np.sum(tau) * 1e-4)
    assert cap.shaft_kn == pytest.approx(expected_shaft, rel=2e-3)
    assert cap.base_kn == pytest.approx(8500.0 * math.pi / 4.0, rel=1e-9)
    assert cap.total_kn == pytest.approx(cap.shaft_kn + cap.base_kn, rel=1e-12)
    assert cap.area_ratio == 1.0 and cap.qc_avg_kpa == pytest.approx(10000.0, rel=1e-12)
    assert cap.source == SOURCE
    assert "Gandina (2018), Table 2.2" in cap.limits[2]


def test_tension_has_no_base_and_uses_eq_8():
    depth, qc, sv = _uniform()
    cap = fugro05_axial_capacity(depth, qc, sv, outer_diameter_m=1.0, inner_diameter_m=0.0,
                                 penetration_m=20.0, load_direction="tension")
    assert cap.base_kn == 0.0 and cap.total_kn == cap.shaft_kn
    comp = fugro05_axial_capacity(depth, qc, sv, outer_diameter_m=1.0, inner_diameter_m=0.0,
                                  penetration_m=20.0)
    assert 0.0 < cap.shaft_kn < comp.shaft_kn


def test_open_pile_uses_the_area_ratio_and_annulus_radius():
    depth, qc, sv = _uniform()
    cap = fugro05_axial_capacity(depth, qc, sv, outer_diameter_m=1.0, inner_diameter_m=0.95,
                                 penetration_m=20.0)
    assert cap.area_ratio == pytest.approx(1.0 - 0.95 ** 2, rel=1e-12)
    assert cap.equivalent_radius_m == pytest.approx((0.25 - 0.475 ** 2) ** 0.5, rel=1e-12)
    assert cap.base_kn == pytest.approx(8500.0 * cap.area_ratio ** 0.25 * math.pi / 4.0,
                                        rel=1e-9)


@pytest.mark.parametrize("kwargs, match", [
    ({"inner_diameter_m": 1.0}, "inner_diameter_m"),
    ({"penetration_m": -1.0}, "penetration_m"),
    ({"load_direction": "up"}, "load_direction"),
    ({"penetration_m": 21.0}, "1.5 D"),
    ({"reference_stress_kpa": 0.0}, "reference_stress_kpa"),
])
def test_bad_inputs_raise(kwargs, match):
    depth, qc, sv = _uniform()
    args = dict(outer_diameter_m=1.0, inner_diameter_m=0.0, penetration_m=20.0)
    args.update(kwargs)
    with pytest.raises(ValueError, match=match):
        fugro05_axial_capacity(depth, qc, sv, **args)


def test_point_inputs_refuse_nan_negative_and_mismatched_shapes():
    with pytest.raises(ValueError):
        fugro05_shaft_friction_kpa([float("nan")], [100.0], [1.0], 1.0, 0.0)
    with pytest.raises(ValueError):
        fugro05_shaft_friction_kpa([1000.0], [-1.0], [1.0], 1.0, 0.0)
    with pytest.raises(ValueError, match="one shape"):
        fugro05_shaft_friction_kpa([1000.0, 2.0], [1.0], [1.0], 1.0, 0.0)
    with pytest.raises(TypeError):
        fugro05_shaft_friction_kpa([1000.0], [1.0], [1.0], 1.0, 0.0, tension="yes")
    with pytest.raises(ValueError):
        fugro05_base_resistance_kpa(-1.0, 1.0)


def test_two_point_profile_integrates_the_shaft_between_the_cpt_nodes():
    # Review r5060380318: depth [0, 21.5] with L 20 m gives tau_f = 0 at both CPT nodes
    # (s'v = 0 at the mudline, Eq. 7 taper at the tip), so a node-only trapezoid returns 0.
    # The interpolated profile is the uniform one above, so the shaft is the same integral.
    depth = np.array([0.0, 21.5])
    qc, sv = np.full(2, 10000.0), 10.0 * depth
    cap = fugro05_axial_capacity(depth, qc, sv, outer_diameter_m=1.0, inner_diameter_m=0.0,
                                 penetration_m=20.0)
    fine = fugro05_axial_capacity(*_uniform(), outer_diameter_m=1.0, inner_diameter_m=0.0,
                                  penetration_m=20.0)
    z = np.arange(0.0, 20.0, 1e-4) + 5e-5
    h_r = (20.0 - z) / 0.5
    shape = np.where(h_r >= 4.0, np.maximum(h_r, 1e-300) ** -0.9, 4.0 ** -0.9 * h_r / 4.0)
    tau = 0.08 * 10000.0 * (10.0 * z / 100.0) ** 0.05 * shape
    expected_shaft = math.pi * float(np.sum(tau) * 1e-4)
    assert cap.shaft_kn == pytest.approx(expected_shaft, rel=2e-3)
    assert cap.shaft_kn == pytest.approx(fine.shaft_kn, rel=1e-3)
    tension = fugro05_axial_capacity(depth, qc, sv, outer_diameter_m=1.0, inner_diameter_m=0.0,
                                     penetration_m=20.0, load_direction="tension")
    fine_tension = fugro05_axial_capacity(*_uniform(), outer_diameter_m=1.0,
                                          inner_diameter_m=0.0, penetration_m=20.0,
                                          load_direction="tension")
    assert tension.shaft_kn == pytest.approx(fine_tension.shaft_kn, rel=1e-3)


def test_review_case_error_is_about_0_00315_percent_not_within_0_003():
    # After-merge read of #8507: the review case gives 4481.765053 kN against a 1e-4 m
    # midpoint integral of 4481.906249 kN; (4481.906249 - 4481.765053) / 4481.906249
    # = 0.141196 / 4481.906249 = 3.15036e-5 = 0.00315 %, above the 0.003 % first stated.
    depth = np.array([0.0, 21.5])
    cap = fugro05_axial_capacity(depth, np.full(2, 10000.0), 10.0 * depth,
                                 outer_diameter_m=1.0, inner_diameter_m=0.0, penetration_m=20.0)
    z = np.arange(0.0, 20.0, 1e-4) + 5e-5
    h_r = (20.0 - z) / 0.5
    shape = np.where(h_r >= 4.0, np.maximum(h_r, 1e-300) ** -0.9, 4.0 ** -0.9 * h_r / 4.0)
    reference = math.pi * float(np.sum(0.08 * 10000.0 * (z / 10.0) ** 0.05 * shape) * 1e-4)
    error = (reference - cap.shaft_kn) / reference
    assert error == pytest.approx(3.15036e-5, rel=1e-4)
    assert 3.0e-5 < error < 3.2e-5


def test_shaft_still_depends_slightly_on_cpt_sampling():
    # After-merge read of #8507: closed D 1 m, L 100 m, qc 15 MPa, s'v = 10 z. Two CPT
    # nodes give 12581.482403 kN; 10151 nodes (10 mm) give 12581.625332 kN. The grid
    # reduces the dependence (0.142929 / 12581.625332 = 1.136e-5) but does not remove it,
    # and the limits say so.
    def shaft(depth):
        return fugro05_axial_capacity(depth, np.full(depth.size, 15000.0), 10.0 * depth,
                                      outer_diameter_m=1.0, inner_diameter_m=0.0,
                                      penetration_m=100.0).shaft_kn
    sparse, dense = shaft(np.array([0.0, 101.5])), shaft(np.linspace(0.0, 101.5, 10151))
    assert sparse == pytest.approx(12581.482403, abs=1e-5)
    assert dense == pytest.approx(12581.625332, abs=1e-5)
    assert (dense - sparse) / dense == pytest.approx(1.136e-5, rel=1e-3)
    limits = fugro05_axial_capacity(np.array([0.0, 101.5]), np.full(2, 15000.0),
                                    np.array([0.0, 1015.0]), outer_diameter_m=1.0,
                                    inner_diameter_m=0.0, penetration_m=100.0).limits
    assert any("reduces, not removes" in item and "sampled" in item for item in limits)
