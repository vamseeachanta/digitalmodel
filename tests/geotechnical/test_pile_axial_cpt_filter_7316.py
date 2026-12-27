"""Filtered qp for layered sand (#7316).

Lehane et al. (2020), Proc. 4th ISFOG, p. 467-468: qp is the qc profile filtered
by the Boulanger and DeJong (2018) model with z' = z / d. The filter is
Boulanger and DeJong (2018), Proc. CPT'18, pp. 25-44, Eqs. (3)-(8), with the
baseline z'50,ref = 4.0, mz = 3.0, m50 = 0.5, mq = 2, C2 = 0.8 above the tip
and the window truncated at -30 <= z' <= 30 and at the sounding limits (p. 30).
Absolute distance in Eq. (5) is assumed for decay on both sides of the tip.
Expected values below are worked by hand, not taken from the module.
"""
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_axial_cpt import (
    boulanger_dejong_filtered_qc, unified_axial_capacity)


def _w(z, q, q0):
    """One filter weight w1 w2 by hand from Eqs. (5)-(8) (|z'| in Eq. 5)."""
    c1 = 1.0 if z >= 0 else (1.0 + z / 8.0 if z >= -4 else 0.5)
    c2 = 1.0 if z >= 0 else 0.8
    z50 = 1.0 + 2.0 * (c2 * 4.0 - 1.0) * (1.0 - 1.0 / (1.0 + (q0 / q) ** 0.5))
    w1 = c1 / (1.0 + (abs(z) / z50) ** 3.0)
    w2 = math.sqrt(2.0 / (1.0 + (q / q0) ** 2.0))
    return w1 * w2


def test_three_point_profile_worked_by_hand():
    # d = 1 m, samples at 0, 1, 2 m, tip at 1 m, qc 10, 20, 40 MPa.
    # z' = -1: C1 = 0.875, z'50 = 1 + 2 (3.2 - 1)(1 - 1/(1 + 2^0.5)) = 3.577460,
    #   w1 = 0.875 / (1 + (1/3.577460)^3) = 0.856297, w2 = (2/1.25)^0.5 = 1.264911.
    # z' = 0: w1 = w2 = 1.
    # z' = +1: z'50 = 1 + 6 (1 - 1/(1 + 0.5^0.5)) = 3.485281,
    #   w1 = 1 / (1 + (1/3.485281)^3) = 0.976925, w2 = (2/5)^0.5 = 0.632456.
    # qm = sum(q w) / sum(w) = 20.5649 MPa.
    w_above = 0.875 / (1.0 + (1.0 / 3.577460) ** 3) * math.sqrt(2.0 / 1.25)
    w_below = 1.0 / (1.0 + (1.0 / 3.485281) ** 3) * math.sqrt(0.4)
    expected = (10.0 * w_above + 20.0 + 40.0 * w_below) / (w_above + 1.0 + w_below)
    assert _w(-1.0, 10.0, 20.0) == pytest.approx(w_above, rel=1e-6)
    assert _w(1.0, 40.0, 20.0) == pytest.approx(w_below, rel=1e-6)
    got = boulanger_dejong_filtered_qc([0.0, 1.0, 2.0], [10.0, 20.0, 40.0],
                                       tip_depth_m=1.0, diameter_m=1.0)
    assert got == pytest.approx(expected, rel=1e-6)
    assert got == pytest.approx(20.5649, rel=1e-5)


def test_uniform_profile_returns_qc():
    depth = np.linspace(0.0, 30.0, 301)
    assert boulanger_dejong_filtered_qc(depth, np.full_like(depth, 12000.0),
                                        tip_depth_m=15.0, diameter_m=0.5) == pytest.approx(12000.0)


def test_window_is_truncated_at_30_diameters_and_the_sounding_limits():
    # d = 0.1 m: points more than 3 m from the tip carry no weight.
    depth = np.linspace(0.0, 10.0, 1001)
    qc = np.where(depth > 8.05, 1.0, 10000.0)
    assert boulanger_dejong_filtered_qc(depth, qc, tip_depth_m=5.0, diameter_m=0.1) == pytest.approx(10000.0, rel=1e-12)
    # Tip at the first sample: only points below it count (sum of weights renormalised).
    by_hand = (20.0 + 40.0 * _w(1.0, 40.0, 20.0)) / (1.0 + _w(1.0, 40.0, 20.0))
    assert boulanger_dejong_filtered_qc([0.0, 1.0], [20.0, 40.0], tip_depth_m=0.0,
                                        diameter_m=1.0) == pytest.approx(by_hand, rel=1e-12)


def test_weak_layer_below_the_tip_lowers_the_filtered_qp():
    # Dense sand 20 MPa over loose sand 2 MPa starting 3 D below the tip of a
    # closed-ended 1 m pile at 20 m: the 1.5 D mean ignores the loose layer;
    # the filter gives weaker soil remote from the tip more influence
    # (Lehane et al. 2020, p. 468, item ii).
    depth = np.linspace(0.0, 40.0, 4001)
    qc = np.where(depth < 23.0, 20000.0, 2000.0)
    sigma_v = 10.0 * depth
    common = dict(outer_diameter_m=1.0, inner_diameter_m=0.0, penetration_m=20.0)
    mean = unified_axial_capacity(depth, qc, sigma_v, **common)
    filtered = unified_axial_capacity(depth, qc, sigma_v, qp_method="filtered", **common)
    assert mean.qp_kpa == pytest.approx(20000.0)
    assert filtered.qp_kpa < 0.9 * mean.qp_kpa
    assert filtered.shaft_kn == mean.shaft_kn
    assert filtered.base_kn == pytest.approx(0.5 * filtered.qp_kpa * math.pi / 4.0)
    assert any("Boulanger and DeJong" in item for item in filtered.limits)


def test_filtered_qp_equals_the_mean_in_uniform_sand():
    depth = np.linspace(0.0, 25.0, 2501)
    qc, sigma_v = np.full_like(depth, 10000.0), 10.0 * depth
    common = dict(outer_diameter_m=1.0, inner_diameter_m=0.0, penetration_m=20.0)
    filtered = unified_axial_capacity(depth, qc, sigma_v, qp_method="filtered", **common)
    assert filtered.qp_kpa == pytest.approx(10000.0, rel=1e-12)


@pytest.mark.parametrize("kwargs", [
    dict(tip_depth_m=-0.1), dict(tip_depth_m=2.5), dict(diameter_m=0.0),
    dict(diameter_m=float("nan")),
])
def test_filter_refuses_bad_inputs(kwargs):
    args = dict(tip_depth_m=1.0, diameter_m=1.0) | kwargs
    with pytest.raises(ValueError):
        boulanger_dejong_filtered_qc([0.0, 1.0, 2.0], [10.0, 20.0, 40.0], **args)


def test_filter_refuses_zero_or_unsorted_qc():
    with pytest.raises(ValueError):
        boulanger_dejong_filtered_qc([0.0, 1.0, 2.0], [10.0, 0.0, 40.0], tip_depth_m=0.0,
                                     diameter_m=1.0)
    with pytest.raises(ValueError):
        boulanger_dejong_filtered_qc([0.0, 2.0, 1.0], [10.0, 20.0, 40.0], tip_depth_m=1.0,
                                     diameter_m=1.0)
    with pytest.raises(ValueError):
        unified_axial_capacity([0.0, 30.0], [1.0, 1.0], [0.0, 300.0], outer_diameter_m=1.0,
                               inner_diameter_m=0.0, penetration_m=20.0, qp_method="dutch")


def test_filter_refuses_parameters_that_give_a_nonpositive_z50():
    # Codex review on #8341: z50_ref = 0.1 makes z'50 negative and the weights
    # negative, so qm left the range of qc.
    with pytest.raises(ValueError, match="z'50"):
        boulanger_dejong_filtered_qc([0.0, 1.0, 2.0], [1.0, 100.0, 1.0], tip_depth_m=1.0,
                                     diameter_m=1.0, z50_ref=0.1)


def test_filter_refuses_a_window_without_samples():
    # Codex review on #8341: samples 10 m apart with a 6 m window (d = 0.1 m).
    with pytest.raises(ValueError, match="sample"):
        boulanger_dejong_filtered_qc([0.0, 10.0], [10000.0, 10000.0], tip_depth_m=5.0,
                                     diameter_m=0.1)


def test_open_pile_filter_uses_equivalent_diameter_and_gross_base_area():
    # Lehane et al. (2020), p. 470 and Table 5 (p. 475). Are = 0.0784, d_eq = 0.28 m.
    depth = np.linspace(0.0, 40.0, 4001)
    qc = np.where(depth < 21.0, 5000.0, 25000.0)
    cap = unified_axial_capacity(depth, qc, 10 * depth, outer_diameter_m=1.0,
                                 inner_diameter_m=0.96, penetration_m=20.0,
                                 plug_length_ratio=1.0, qp_method="filtered")
    assert cap.qp_kpa == pytest.approx(5691.378, abs=0.001)
    assert cap.base_kn == pytest.approx(669.570, abs=0.001)
    assert cap.total_kn == pytest.approx(1696.903, abs=0.002)
    assert "D sqrt(Are)" in cap.limits[1]


def test_filter_window_source_and_asymmetric_weights():
    doc = boulanger_dejong_filtered_qc.__doc__
    assert "p. 30" in doc and "asymmetric" in doc
    assert _w(-4, 1, 1) == pytest.approx(0.169312, abs=1e-6)
    assert _w(4, 1, 1) == pytest.approx(0.5)
