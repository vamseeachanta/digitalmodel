"""Hand checks for local denting and fender energy (#3840, first slice).

Curve: DNV-RP-C204 (October 2010) Sec. 3.6, Eq. (3.6). Hand values from the
issue: D = 1.0 m, t = 25 mm, f_y = 355 MPa, B/D = 0 (c1 = 22, c2 = 0.55).
"""

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.technical_safety.impact_absorption import (
    DEFAULT_EDITION,
    DENT_CURVES,
    TubularDentInput,
    dent_depth_for_energy,
    dent_energy_j,
    dent_resistance_n,
    fender_response,
    residual_axial_after_impact,
)
from digitalmodel.structural.jacket_topside.dented_axial_screen import screen_dented_axial


def _tube(**kw):
    base = dict(diameter_m=1.0, wall_thickness_m=0.025,
                yield_strength_pa=355e6, contact_width_m=0.0)
    base.update(kw)
    return TubularDentInput(**base)


def test_issue_hand_check_resistance_and_energy():
    tube = _tube()
    assert tube.c1 == 22.0
    assert tube.c2 == pytest.approx(0.55)
    # R_c = 355e6 * 0.025^2 / 4 * sqrt(40) = 0.350815 MN
    assert tube.characteristic_resistance_n == pytest.approx(350815.18, rel=1e-7)
    # R = 0.3508 * 22 * 0.1^0.55 = 2.175 MN
    assert dent_resistance_n(tube, 0.10) / 1e6 == pytest.approx(2.175, abs=5e-4)
    # E = R_c c1 D (0.1)^1.55 / 1.55 = 0.1403 MJ
    assert dent_energy_j(tube, 0.10) / 1e6 == pytest.approx(0.1403, abs=5e-5)


def test_inverse_returns_the_dent_depth():
    tube = _tube()
    result = dent_depth_for_energy(tube, dent_energy_j(tube, 0.10))
    assert result.dent_depth_m == pytest.approx(0.100, rel=1e-12)
    assert result.dent_depth_ratio == pytest.approx(0.100, rel=1e-12)
    assert "DNV-RP-C204" in result.citation


def test_contact_width_constants():
    tube = _tube(contact_width_m=1.0)  # B/D = 1, the Sec. 3.6 default
    assert tube.c1 == pytest.approx(23.2)
    assert tube.c2 == pytest.approx(1.925 / 4.5)


@pytest.mark.parametrize("n, k", [(0.0, 1.0), (0.2, 1.0), (0.4, 0.6), (0.6, 0.0), (0.9, 0.0)])
def test_axial_reduction_factor(n, k):
    assert _tube(axial_utilisation=n).k == pytest.approx(k)


def test_energy_is_integral_of_resistance():
    tube = _tube(contact_width_m=0.5, axial_utilisation=0.3)
    n = 20000
    h = 0.2 / n
    integral = sum(dent_resistance_n(tube, (i + 0.5) * h) for i in range(n)) * h
    assert dent_energy_j(tube, 0.2) == pytest.approx(integral, rel=1e-4)


def test_refusals():
    with pytest.raises(ValueError, match="edition"):
        _tube(edition="NORSOK N-004:uncited")
    with pytest.raises(ValueError, match="B/D"):
        _tube(contact_width_m=2.5)
    with pytest.raises(ValueError, match="w_d/D"):
        dent_resistance_n(_tube(), 0.6)
    with pytest.raises(ValueError, match="exceeds"):
        dent_depth_for_energy(_tube(), 10e6)
    with pytest.raises(ValueError, match="k = 0"):
        dent_depth_for_energy(_tube(axial_utilisation=0.7), 1e5)
    with pytest.raises(ValueError, match="finite"):
        _tube(diameter_m=math.nan)


def test_linear_fender_hand_check():
    # k = 20 MN/m, E = 0.5 MJ: deflection sqrt(2E/k) = 0.2236 m,
    # reaction sqrt(2Ek) = 4.472 MN.
    result = fender_response([0.0, 1.0], [0.0, 20e6], 0.5e6)
    assert result.deflection_m == pytest.approx(math.sqrt(0.05))
    assert result.reaction_n == pytest.approx(math.sqrt(2e13))
    assert result.capacity_j == pytest.approx(10e6)


def test_piecewise_fender_and_bottoming_out():
    x, f = [0.0, 0.1, 0.3], [0.0, 1e6, 1e6]
    # first segment holds 0.05 MJ; then constant 1 MN.
    result = fender_response(x, f, 0.15e6)
    assert result.deflection_m == pytest.approx(0.2)
    assert result.reaction_n == pytest.approx(1e6)
    with pytest.raises(ValueError, match="bottoms out"):
        fender_response(x, f, 0.26e6)
    with pytest.raises(ValueError, match="strictly increasing"):
        fender_response([0.0, 0.1, 0.1], [0.0, 1.0, 2.0], 0.01)


# --- #3840 item 2: impact energy -> dent depth -> Cho (1987) residual axial.
# Tube from the issue: D = 1.0 m, t = 25 mm, f_y = 355 MPa,
# B/D = 0. E = 0.140336 MJ gives w_d = 0.100 m (DNV-RP-C204 Oct 2010 Eq. 3.6).
# Cho (1987) normalises by the mid-wall diameter D - t = 0.975 m:
# D_m/t   = 0.975 / 0.025 = 39.0
# w_d/D_m = 0.100 / 0.975 = 0.102564
# With lambda = 0.5, bow/L = 0.001, E/f_y = 600 (Cho Eqs. 6.13-6.17, P = 0):
# overall   = 22.2 (0.001 * 0.5)^0.7             = 0.108551
# dent      = 1 + 1.26 * 0.102564^1.3 * 39^0.6   = 1.587900
# eta       = 0.108551 * 1.587900                = 0.172367
# sigma_E   = 1 / 0.5^2                          = 4.0
# half      = (1 + 1.172367 * 4) / 2             = 2.844735
# capacity  = 2.844735 - sqrt(2.844735^2 - 4)    = 0.821738
# util      = 0.5 / 0.821738                     = 0.608466

CONDITIONS = dict(
    simply_supported=True,
    sharp_midspan_dent=True,
    bow_at_plastic_neutral_axis=True,
    has_applied_bending=False,
    has_hydrostatic_pressure=False,
)


_DEFAULT = object()


def _run(energy_j=_DEFAULT, **kw):
    tube = _tube()
    if energy_j is _DEFAULT:
        energy_j = dent_energy_j(tube, 0.10)
    args = dict(reduced_slenderness=0.5, neutral_axis_bow_ratio=0.001,
                elastic_to_yield_ratio=600.0, axial_demand_ratio=0.5,
                **CONDITIONS)
    args.update(kw)
    return residual_axial_after_impact(tube, energy_j, **args)


def test_hand_check_energy_to_residual_capacity():
    result = _run()
    assert result.dent.dent_depth_m == pytest.approx(0.100, rel=1e-12)
    assert result.axial_input.midwall_diameter_to_thickness == pytest.approx(39.0)
    assert result.axial_input.dent_depth_ratio == pytest.approx(0.1 / 0.975)
    assert result.axial.capacity_ratio == pytest.approx(0.821738, abs=5e-6)
    assert result.axial.utilization == pytest.approx(0.608466, abs=5e-6)
    assert result.axial.verdict == "within_predicted_capacity"


def test_hand_value_energy():
    # E = R_c c1 D 0.1^1.55 / 1.55, R_c = 0.350815 MN -> 0.140336 MJ
    assert dent_energy_j(_tube(), 0.10) == pytest.approx(140336.085, rel=1e-8)


def test_dent_beyond_cho_envelope_is_flagged_not_computed():
    # w_d = 0.20 m -> w_d/D_m = 0.205 > 0.15 (Cho Sec. 6.3.1 study grid)
    result = _run(energy_j=dent_energy_j(_tube(), 0.20))
    assert result.axial.capacity_ratio is None
    assert "dent_depth_ratio" in result.axial.applicability_flags


def test_numpy_float64_energy_accepted():
    assert _run(energy_j=np.float64(dent_energy_j(_tube(), 0.10))).axial.capacity_ratio


@pytest.mark.parametrize("bad", [None, math.nan, math.inf, True, "1", -1.0])
def test_bad_energy_refused(bad):
    with pytest.raises(ValueError):
        _run(energy_j=bad)


@pytest.mark.parametrize("bad", [None, math.nan, True, "0.5"])
def test_bad_slenderness_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        _run(reduced_slenderness=bad)


def test_condition_must_be_boolean():
    with pytest.raises(TypeError):
        _run(simply_supported=1)


def test_tube_must_be_dent_input():
    with pytest.raises(TypeError):
        residual_axial_after_impact(None, 1.0, reduced_slenderness=0.5,
                                    neutral_axis_bow_ratio=0.001,
                                    elastic_to_yield_ratio=600.0,
                                    axial_demand_ratio=0.5, **CONDITIONS)


# --- #6779 follow-up: tubes exactly on Cho's D_m/t walls (Sec. 6.3.1, p.193).
# D = 0.21 m, t = 0.01 m: D_m/t = (0.21 - 0.01) / 0.01 = 0.20 / 0.01 = 20,
# which floating point gives as 19.999999999999996.
# D = 0.0854 m, t = 0.0014 m: D_m/t = 0.084 / 0.0014 = 60, computed as
# 60.00000000000001. Both are study-grid points, so both are inside.
@pytest.mark.parametrize("diameter, thickness, wall", [
    (0.21, 0.01, 20.0),
    (0.0525, 0.0025, 20.0),
    (0.0854, 0.0014, 60.0),
])
def test_tube_on_cho_diameter_to_thickness_wall_is_computed(diameter, thickness, wall):
    tube = _tube(diameter_m=diameter, wall_thickness_m=thickness)
    midwall = diameter - thickness
    # Dent of 5 % of D_m: inside the 0 to 0.15 grid, so only D_m/t is at a wall.
    energy = dent_energy_j(tube, 0.05 * midwall)
    args = dict(reduced_slenderness=0.5, neutral_axis_bow_ratio=0.001,
                elastic_to_yield_ratio=600.0, axial_demand_ratio=0.5, **CONDITIONS)
    result = residual_axial_after_impact(tube, energy, **args)
    assert result.axial_input.midwall_diameter_to_thickness == pytest.approx(wall, rel=1e-12)
    assert result.axial.applicability_flags == ()
    assert result.axial.verdict != "outside_applicability"
    exact = screen_dented_axial(replace(result.axial_input,
                                        midwall_diameter_to_thickness=wall))
    assert result.axial.capacity_ratio == pytest.approx(exact.capacity_ratio, rel=1e-12)


def test_numpy_float64_energy_matches_float():
    energy = dent_energy_j(_tube(), 0.10)
    assert (_run(energy_j=np.float64(energy)).axial.capacity_ratio
            == _run(energy_j=energy).axial.capacity_ratio)

# D in DNV-RP-C204 (October 2010) Eq. (3.6) (#3840). The free publisher copy
# (rules.dnv.com, read 26 Dec 2026) defines D in Sec. 1.6 Symbols, page 8, as
# the diameter of circular sections; Sec. 3.6, page 14, does not say outer or
# mid-wall, so the outer reading is assumed and every dent result says so.

def _tube_3840():
    return TubularDentInput(diameter_m=1.0, wall_thickness_m=0.025,
                            yield_strength_pa=355e6, contact_width_m=0.0)


def test_curve_records_where_d_is_defined_and_that_outer_is_assumed():
    curve = DENT_CURVES[DEFAULT_EDITION]
    assert curve.diameter_status == "assumed"
    assert curve.diameter_reading == "outer"
    assert "Sec. 1.6" in curve.diameter_locator
    assert "page 8" in curve.diameter_locator


def test_constants_match_the_publisher_copy_of_eq_3_6():
    # Sec. 3.6, page 14: c1 = 22 + 1.2 B/D, c2 = 1.925 / (3.5 + B/D);
    # Figure 3-8 plots B/D 0 to 2 and w_d/D 0 to 0.5.
    curve = DENT_CURVES[DEFAULT_EDITION]
    assert (curve.c1_base, curve.c1_slope) == (22.0, 1.2)
    assert (curve.c2_numerator, curve.c2_offset) == (1.925, 3.5)
    assert (curve.b_over_d_max, curve.dent_ratio_max) == (2.0, 0.5)


def test_dent_result_carries_the_diameter_status():
    dent = dent_depth_for_energy(_tube_3840(), 0.1403e6)
    assert dent.dent_depth_m == pytest.approx(0.100, abs=5e-4)
    assert dent.diameter_status == "assumed"
    assert "outer" in dent.diameter_basis and "Sec. 1.6" in dent.diameter_basis


def test_residual_axial_hand_off_keeps_the_status():
    result = residual_axial_after_impact(
        _tube_3840(), 0.05e6, reduced_slenderness=0.5, neutral_axis_bow_ratio=0.001,
        elastic_to_yield_ratio=600.0, axial_demand_ratio=0.5, simply_supported=True,
        sharp_midspan_dent=True, bow_at_plastic_neutral_axis=True,
        has_applied_bending=False, has_hydrostatic_pressure=False)
    assert result.dent.diameter_status == "assumed"


def test_fender_root_on_near_flat_segment_keeps_precision():
    # #7117 F1. Second segment: f0 = 1e6 N, slope s = 1e-3 / 0.999 N/m.
    # Hand: u = 2 e / (f0 + sqrt(f0^2 + 2 s e)) = 1.000e-6 m for e = 1 J
    # (s e / f0^2 is 1e-15, so u = e / f0 to 15 digits).
    x = [0.0, 0.001, 1.0]
    f = [0.0, 1.0e6, 1.0e6 + 1.0e-3]
    result = fender_response(x, f, 500.0 + 1.0)
    assert result.deflection_m - 0.001 == pytest.approx(1.0e-6, rel=1e-9)
    result = fender_response(x, f, 500.0 + 1.0e-3)
    assert result.deflection_m - 0.001 == pytest.approx(1.0e-9, rel=1e-6)


def test_fender_full_capacity_on_falling_segment():
    # #7117 F2. Triangle curve dropping to zero force: E at the last point is
    # the whole area 0.5 x 763774.855 x 0.99198 J; the root lies at the end.
    x = [0.0, 0.14302060167127723, 0.9919800012391375]
    f = [0.0, 763774.855201995, 0.0]
    energy = 0.5 * f[1] * x[1] + 0.5 * f[1] * (x[2] - x[1])
    result = fender_response(x, f, energy)
    assert result.deflection_m == pytest.approx(x[2], rel=1e-6)
    assert result.reaction_n == pytest.approx(0.0, abs=1.0)
    assert result.capacity_j == pytest.approx(energy, rel=1e-12)


def test_full_triangular_fender_capacity():
    x, force = [0, 0.1, 0.42], [0, 1e6, 0]
    energy = 0.42 * 1e6 / 2
    result = fender_response(x, force, energy)
    assert (result.deflection_m, result.reaction_n) == (0.42, 0)
    with pytest.raises(ValueError, match="exceeds"):
        fender_response(x, force, energy + 0.001)


def test_dent_inverse_at_plotted_limit():
    tube = _tube(contact_width_m=1)
    energy = dent_energy_j(tube, 0.5)
    assert energy == pytest.approx(2118857.75934)
    assert dent_depth_for_energy(tube, energy).dent_depth_m == 0.5
    with pytest.raises(ValueError, match="exceeds"):
        dent_depth_for_energy(tube, energy + 0.001)
