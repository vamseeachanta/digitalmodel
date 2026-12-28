"""Hs Weibull fit from a binned histogram and Kuwashima-Hogben persistence (issue 7835).

Golden cases: the issue's table, computed from the legacy workbook's own
formulas with synthetic inputs. Relative tolerance 1e-6.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.weather_window import persistence as ps

EDGES = [0.5 * i for i in range(21)]  # 0, 0.5, ... 10 m (workbook bins)

HIST = [
    [0.07916, 0.17046, 0.19927, 0.18323, 0.14347, 0.09882, 0.0609, 0.03395,
     0.01723, 0.00801, 0.00342, 0.00135, 0.00049, 0.00017, 0.00005, 0.00002],
    [0.23582, 0.29685, 0.22012, 0.13091, 0.06685, 0.03024, 0.01233, 0.00459,
     0.00157, 0.0005, 0.00015, 0.00004, 0.00001],
    [0.01922, 0.06611, 0.11025, 0.14065, 0.15184, 0.14405, 0.1222, 0.09356,
     0.06497, 0.04104, 0.02362, 0.01239, 0.00593, 0.00259, 0.00103, 0.00037,
     0.00012, 0.00004, 0.00001],
]

# P, k_fit, lambda_fit, mean, h(P), tau_l(P) days
FIT = [
    (0.8, 1.78221724, 1.99936774, 1.778895, 2.61130348, 4.94678395),
    (0.5, 1.48794055, 1.20273347, 1.08684174, 0.94014098, 1.94112876),
    (0.9, 2.18438903, 2.9999272, 2.65676407, 4.39471638, 9.42601974),
]

# k, lam, h_t, C, A, beta, h_bar, P, tau days, alpha_g, alpha_l, C_g, C_l, cdf(0.5, 1, 1.5)
KH = [
    (1.8, 2.0, 2.5, 0.80960888, 38.8982813, 0.564711, 1.77857346, 0.77559454,
     4.46491738, 0.55072025, 0.41940778, 1.33897424, 1.57005743,
     (0.6908663, 0.79196677, 0.84449843)),
    (1.5, 1.2, 1.5, 0.85772457, 37.79149912, 0.57414566, 1.08329435, 0.75279628,
     3.95680489, 0.4561844, 0.35161274, 1.49228962, 1.75479863,
     (0.74722333, 0.82705794, 0.86783266)),
    (2.2, 3.0, 4.0, 0.7655075, 40.00306973, 0.55570556, 2.65687428, 0.84787681,
     6.53544658, 0.69184616, 0.49872179, 1.18638288, 1.41630194,
     (0.63298934, 0.75739046, 0.82337206)),
]

REL = 1e-6


def _edges(n):
    return EDGES[: n + 1]


@pytest.mark.parametrize(("hist", "row"), list(zip(HIST, FIT)))
def test_weibull_fit_golden(hist, row):
    p, k_fit, lam_fit, mean, h_p, tau_p = row
    k, lam, m, cov_ok = ps.weibull_from_binned_histogram(_edges(len(hist)), hist)
    assert k == pytest.approx(k_fit, rel=REL)
    assert lam == pytest.approx(lam_fit, rel=REL)
    assert m == pytest.approx(mean, rel=REL)
    assert cov_ok is True
    assert ps.weibull_hs_quantile(k, lam, p) == pytest.approx(h_p, rel=REL)
    assert ps.kh_mean_calm_duration_from_p(k, p) == pytest.approx(tau_p, rel=REL)


@pytest.mark.parametrize("row", KH)
def test_kh_golden(row):
    k, lam, h_t, c, a, beta, h_bar, p, tau, ag, al, cg, cl, cdf = row
    cc, aa, bb = ps.kh_coefficients(k)
    assert (cc, aa, bb) == pytest.approx((c, a, beta), rel=REL)
    assert ps.weibull_cdf(h_t, k, lam) == pytest.approx(p, rel=REL)
    assert ps.kh_mean_calm_duration(k, lam, h_t) == pytest.approx(tau, rel=REL)
    assert ps.kh_mean_calm_duration(k, lam, h_t, unit="hours") == pytest.approx(24 * tau, rel=REL)
    d = ps.kh_duration_shapes(k, lam, h_t)
    assert d.h_bar == pytest.approx(h_bar, rel=REL)
    assert (d.alpha_g, d.alpha_l, d.C_g, d.C_l) == pytest.approx((ag, al, cg, cl), rel=REL)
    got = ps.kh_calm_duration_cdf(k, lam, h_t, [0.5, 1.0, 1.5])
    assert got == pytest.approx(list(cdf), rel=REL)


def test_hs_persistence_screen_case1():
    r = ps.hs_persistence(1.8, 2.0, 2.5, x=[0.5, 1.0, 1.5])
    assert r["tau_calm_mean_days"] == pytest.approx(4.46491738, rel=REL)
    assert r["P_below"] == pytest.approx(0.77559454, rel=REL)
    assert r["calm_duration_cdf"] == pytest.approx([0.6908663, 0.79196677, 0.84449843], rel=REL)
    assert r["tau_storm_mean_days"] == pytest.approx(4.46491738 * (1 - 0.77559454) / 0.77559454, rel=REL)


def test_storm_identity():
    tau_l = ps.kh_mean_calm_duration(1.8, 2.0, 2.5)
    p = ps.weibull_cdf(2.5, 1.8, 2.0)
    assert ps.kh_mean_storm_duration(1.8, 2.0, 2.5) == pytest.approx(tau_l * (1 - p) / p, rel=1e-12)


def test_cdf_mean_one_normalisation():
    # C_l = Gamma(1 + 1/alpha_l)^alpha_l gives the normalised distribution a mean of 1.
    d = ps.kh_duration_shapes(1.8, 2.0, 2.5)
    assert d.C_l == pytest.approx(math.gamma(1 + 1 / d.alpha_l) ** d.alpha_l, rel=1e-12)


@pytest.mark.parametrize("p", [0.0, 1.0, -0.1, 1.2])
def test_rejects_singular_p(p):
    with pytest.raises(ValueError, match="P"):
        ps.kh_mean_calm_duration_from_p(1.8, p)


def test_rejects_threshold_with_p_zero():
    with pytest.raises(ValueError, match="h_t"):
        ps.kh_mean_calm_duration(1.8, 2.0, 0.0)


def test_rejects_empty_histogram():
    with pytest.raises(ValueError, match="sum"):
        ps.weibull_from_binned_histogram([0, 0.5, 1.0], [0.0, 0.0])


def test_rejects_non_contiguous_bins():
    with pytest.raises(ValueError, match="contiguous|increasing"):
        ps.weibull_from_binned_histogram([0, 1.0, 0.5], [0.5, 0.5])
    with pytest.raises(ValueError, match="edges"):
        ps.weibull_from_binned_histogram([0, 0.5], [0.5, 0.5])


def test_rejects_negative_probability():
    with pytest.raises(ValueError, match="probabilit"):
        ps.weibull_from_binned_histogram([0, 0.5, 1.0], [0.5, -0.1])


# Shape-parameter basis, assumed attribution to Kato and Nobuoka (1996), Proc. 25th ICCE, Chapter 63,
# p. 795, Eqs. (4a,b): A = 35 gamma^-0.5 [h], beta = 0.6 gamma^0.287, gamma the
# Weibull shape of Hs. Expected values from those closed forms (math only).
# (k, lam, h_t, A_h, beta, tau_calm days)
SHAPE = [
    (1.8, 2.0, 2.5, 26.087459737497547, 0.7102552610605299, 2.8244009807896124),
    (1.5, 1.2, 1.5, 28.577380332470412, 0.6740458540027287, 2.8936828867061943),
    (2.2, 3.0, 4.0, 23.596995186213473, 0.7523614933142659, 3.4039625837633647),
]


@pytest.mark.parametrize("k, lam, h_t, a_h, beta, tau", SHAPE)
def test_shape_basis_constants_and_calm_duration(k, lam, h_t, a_h, beta, tau):
    c, a, b = ps.kh_coefficients(k, basis="shape")
    assert c == pytest.approx(math.gamma(1.0 + 1.0 / k) ** k, rel=1e-12)
    assert a == pytest.approx(a_h, rel=1e-12)
    assert b == pytest.approx(beta, rel=1e-12)
    assert ps.kh_mean_calm_duration(k, lam, h_t, basis="shape") == pytest.approx(tau, rel=1e-12)


@pytest.mark.parametrize("row", KH)
def test_workbook_basis_is_the_default(row):
    k, lam, h_t = row[:3]
    assert ps.kh_coefficients(k) == ps.kh_coefficients(k, basis="workbook")
    assert ps.kh_mean_calm_duration(k, lam, h_t) == pytest.approx(row[8], rel=1e-6)


def test_constant_basis_spread_case1():
    s = ps.kh_constant_basis_spread(1.8, 2.0, 2.5)
    assert s["tau_calm_mean_days"]["workbook"] == pytest.approx(4.46491738, rel=1e-6)
    assert s["tau_calm_mean_days"]["shape"] == pytest.approx(2.8244009807896124, rel=1e-12)
    assert s["ratio_shape_over_workbook"] == pytest.approx(2.8244009807896124 / 4.46491738, rel=1e-6)
    assert "assumed" in s["reference"]
    assert s["P_below"] == pytest.approx(0.77559454, rel=1e-6)


def test_shape_basis_storm_duration_identity():
    k, lam, h_t = 1.8, 2.0, 2.5
    p = ps.weibull_cdf(h_t, k, lam)
    tau_g = ps.kh_mean_storm_duration(k, lam, h_t, unit="hours", basis="shape")
    # Assumed Eq. (1): tau_g = A [-ln Q(>= h_t)]^-beta with Q = 1 - P
    assert tau_g == pytest.approx(26.087459737497547 * (-math.log(1.0 - p)) ** -0.7102552610605299, rel=1e-12)


def test_unknown_basis_rejected():
    with pytest.raises(ValueError, match="basis"):
        ps.kh_coefficients(1.8, basis="C")


@pytest.mark.parametrize("height, days", [(6.0, 3.225788e14), (6.2, 3.527481e15)])
def test_height_preserves_weibull_upper_tail(height, days):
    # With k=2 and scale 1 m, -log(Q) = height squared, even when P rounds to 1.
    storm = 35 / math.sqrt(2) * (height**2) ** (-0.6 * 2**0.287)
    assert ps.kh_mean_storm_duration(2, 1, height, "hours", "shape") == pytest.approx(storm)
    assert ps.kh_mean_calm_duration(2, 1, height, basis="shape") == pytest.approx(days)
    spread = ps.kh_constant_basis_spread(2, 1, height)
    assert spread["tau_calm_mean_days"]["shape"] == pytest.approx(days)
    if height == 6.0:
        assert spread["ratio_shape_over_workbook"] == pytest.approx(0.33803305)
    screen = ps.hs_persistence(2, 1, height)
    assert screen["tau_calm_mean_days"] == pytest.approx(spread["tau_calm_mean_days"]["workbook"])
    assert screen["tau_storm_mean_days"] == pytest.approx(
        screen["tau_calm_mean_days"] / math.expm1(height**2))


def test_narrow_histogram_finite_calm_despite_overflowing_storm():
    k, lam, _, ok = ps.weibull_from_binned_histogram([1, 1.02, 1.04], [1, 1])
    assert ok
    # High-precision evaluation of A expm1(t) t**(-beta) / 24, t = (0.1/lam)**k.
    expected = pytest.approx(5.86677e190, rel=1e-6)
    assert ps.kh_mean_calm_duration(k, lam, 0.1, basis="shape") == expected
    p = ps.weibull_cdf(0.1, k, lam)
    assert ps.kh_mean_calm_duration_from_p(k, p, basis="shape") == expected
    spread = ps.kh_constant_basis_spread(k, lam, 0.1)
    assert spread["tau_calm_mean_days"]["shape"] == expected
    assert spread["ratio_shape_over_workbook"] == pytest.approx(8.83833e255, rel=1e-6)


@pytest.mark.parametrize("edges, presence", [([0, 1, 2], 75), ([0, 1, 2], -.1), ([-1, 0, 1, 2], 1)])
def test_histogram_domain(edges, presence):
    with pytest.raises(ValueError, match="presence|bin_edges"):
        ps.weibull_from_binned_histogram(edges, [1, 1, 2][:len(edges)-1], presence=presence)
    assert ps.weibull_from_binned_histogram([0, 1, 2], [1, 1], presence=.75)[2] == pytest.approx(.75)


@pytest.mark.parametrize("presence", [-0.2, 75])
def test_histogram_presence_is_a_fraction(presence):
    with pytest.raises(ValueError, match="presence"):
        ps.weibull_from_binned_histogram([0, 1, 2], [1, 1], presence=presence)
    for fraction in (0, 0.5, 1):
        fit = ps.weibull_from_binned_histogram([0, 1, 2], [1, 1], presence=fraction)
        assert fit[2] == pytest.approx(fraction)


def test_histogram_refuses_negative_wave_height():
    with pytest.raises(ValueError, match="bin_edges_m"):
        ps.weibull_from_binned_histogram([-1, 0, 1, 2], [1, 4, 5])
