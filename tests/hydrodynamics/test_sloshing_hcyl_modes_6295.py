# ABOUTME: #6295 - horizontal-cylinder higher sloshing modes checked against an
# ABOUTME: exact-theory Rayleigh-Ritz reference; warning outside the valid fill range.

import warnings

import numpy as np
import pytest

from digitalmodel.hydrodynamics import sloshing as s


def _ritz_kappa(fill, n_basis=16, n_quad=120):
    """Exact linear sloshing eigenvalues omega^2 R/g of a horizontal circular
    cylinder (R = 1), antisymmetric modes, by Rayleigh-Ritz with harmonic
    polynomials centred on the free surface (independent of the module)."""
    y0 = 2.0 * fill - 1.0
    c = np.sqrt(1.0 - y0 * y0)  # free-surface half-width
    gx, gw = np.polynomial.legendre.leggauss(n_quad)
    ys = (gx + 1.0) / 2.0 * (y0 + 1.0) - 1.0
    wy = gw * (y0 + 1.0) / 2.0
    half = np.sqrt(np.clip(1.0 - ys * ys, 0.0, None))
    X = (gx[None, :] * half[:, None]).ravel()
    Y = np.repeat(ys, n_quad)
    W = (gw[None, :] * (half * wy)[:, None]).ravel()

    def basis(x, y):
        z = (x + 1j * (y - y0)) / c
        out = []
        for k in range(1, n_basis + 1):
            dz = k * z ** (k - 1) / c
            if k % 2:  # Re z^k is odd in x
                out.append((dz.real, -dz.imag, (z**k).real))
            else:  # Im z^k is odd in x
                out.append((dz.imag, dz.real, (z**k).imag))
        return out

    B = basis(X, Y)
    K = np.array([[np.sum(W * (a[0] * b[0] + a[1] * b[1])) for b in B] for a in B])
    F = basis(gx * c, np.full(n_quad, y0))
    M = np.array([[np.sum(gw * c * a[2] * b[2]) for b in F] for a in F])
    mu = np.linalg.eigvals(np.linalg.solve(K, M)).real
    return np.sort(1.0 / mu[mu > 1e-12])[:4]


def _module_kappa(fill):
    periods = np.array(s.horizontal_cylinder_periods(2.0, fill, n_modes=4))
    return (2.0 * np.pi / periods) ** 2 / s.G_STD


def test_ritz_reference_matches_published_half_fill_fundamental():
    # Published exact half-full circle fundamental: omega^2 R/g = 1.3557.
    assert _ritz_kappa(0.5)[0] == pytest.approx(1.3557, abs=2e-4)


def test_ritz_reference_tends_to_shallow_water_limit():
    # Nearly empty: omega^2 R/g -> n(n+1)/2 = 1, 6, 15 for n = 1, 3, 5.
    assert _ritz_kappa(0.002)[:3] == pytest.approx([1.0, 6.0, 15.0], rel=0.03)


def test_higher_mode_rise_below_half_fill_is_physical():
    # Exact periods of modes 2-4 rise with fill below half fill, as the module's do;
    # mode 1 falls in both.
    lo, hi = 0.1, 0.4
    for kappa in (_ritz_kappa, _module_kappa):
        k_lo, k_hi = kappa(lo), kappa(hi)
        assert k_hi[0] > k_lo[0]  # mode-1 frequency up -> period down
        assert np.all(k_hi[1:] < k_lo[1:])  # modes 2-4 frequency down -> period up


@pytest.mark.parametrize("fill", [0.15, 0.2, 0.3, 0.4, 0.5])
def test_modes_1_to_4_within_stated_accuracy(fill):
    err = np.sqrt(_ritz_kappa(fill) / _module_kappa(fill)) - 1.0  # period error
    assert np.all(np.abs(err) < 0.07)


@pytest.mark.parametrize("fill", [0.02, 0.1, 0.8, 0.98, np.float32(0.1)])
def test_warns_outside_valid_fill_range(fill):
    with pytest.warns(UserWarning, match="validity range"):
        s.horizontal_cylinder_periods(1.0, fill)


@pytest.mark.parametrize("fill", [0.15, 0.5, 0.75, np.float64(0.3)])
def test_no_warning_inside_valid_fill_range(fill):
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        s.horizontal_cylinder_periods(np.int32(4), fill)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -1.0, 0.0, True])
def test_non_finite_or_non_positive_diameter_refused(bad):
    with pytest.raises(ValueError):
        s.horizontal_cylinder_periods(bad, 0.5)


def test_nan_fill_refused():
    with pytest.raises(ValueError):
        s.horizontal_cylinder_periods(1.0, float("nan"))
