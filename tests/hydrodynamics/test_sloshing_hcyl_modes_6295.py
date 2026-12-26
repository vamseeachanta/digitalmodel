# ABOUTME: #6295 - horizontal-cylinder higher sloshing modes checked against an
# ABOUTME: exact-theory Rayleigh-Ritz reference; warning outside the valid fill range.

import sys
import warnings
from numbers import Real

import numpy as np
import pytest

from digitalmodel.hydrodynamics import sloshing as s


def _ritz_kappa(fill):
    """Rayleigh-Ritz eigenvalues omega^2 R/g for a unit circular section.

    Map the strip -theta < v < 0 to the liquid by z = c tanh((u+iv)/2),
    with the origin at mid-chord. The arc becomes a flat impermeable bed.
    Odd harmonic modes sin(ku) cosh(k(v+theta)) have surface normal
    derivative k tanh(k theta) times their trace. Truncate at u = 24
    with zero end flux. Using 200 modes and length 32 changes the first
    four eigenvalues by less than 1e-8 relative at the tested fills.
    """
    if not isinstance(fill, Real) or not 0 < fill < 1:
        raise ValueError("fill must be a real fraction strictly between 0 and 1")
    theta = np.arccos(1 - 2 * float(fill))
    c = np.sin(theta)
    length = 24.0
    k = (np.arange(100) + 0.5) * np.pi / length
    # The surface mass weight dx/du = c sech^2(u/2)/2 has cosine
    # integral c*pi*q/sinh(pi*q) on u >= 0. Substituting t = exp(u)/(1+exp(u))
    # in the full Fourier integral gives 2c B(1+iq,1-iq) (scipy.special.beta).
    # Normalized sinc at imaginary argument handles q = 0 by continuity.
    difference = 1 / np.sinc(1j * (k[:, None] - k)).real
    total = 1 / np.sinc(1j * (k[:, None] + k)).real
    mass = c * (difference - total) / length
    scale = np.sqrt(k * np.tanh(k * theta))
    inverse = np.linalg.eigvalsh(mass / scale[:, None] / scale)
    return 1 / inverse[:-5:-1]


def _module_kappa(fill):
    periods = np.array(s.horizontal_cylinder_periods(2.0, fill, n_modes=4))
    return (2.0 * np.pi / periods) ** 2 / s.G_STD


def test_ritz_reference_at_half_fill():
    # Independent harmonic-polynomial Ritz check, 20 terms and 120-point
    # Gauss-Legendre quadrature on each axis of the submerged semicircle.
    assert _ritz_kappa(0.5) == pytest.approx([1.3557, 4.651, 7.820, 10.97], abs=0.002)
    assert _ritz_kappa(0.5)[0] == pytest.approx(1.3557, abs=2e-4)


def test_ritz_reference_tends_to_shallow_water_limit():
    # With x scaled by the half-chord the shallow-water equation becomes
    # -((1-x^2) phi')' = 2 kappa phi. See scipy.special.legendre for 2 kappa = n(n+1).
    assert _ritz_kappa(0.002) == pytest.approx([1.0, 6.0, 15.0, 28.0], rel=0.03)


def test_higher_mode_rise_below_half_fill_is_physical():
    lo, hi = 0.1, 0.4
    for kappa in (_ritz_kappa, _module_kappa):
        if kappa is _module_kappa:
            with pytest.warns(UserWarning, match="validity range"):
                k_lo = kappa(lo)
        else:
            k_lo = kappa(lo)
        k_hi = kappa(hi)
        assert k_hi[0] > k_lo[0]  # mode-1 frequency up -> period down
        assert np.all(k_hi[1:] < k_lo[1:])  # modes 2-4 frequency down -> period up


@pytest.mark.parametrize("fill", [0.15, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.75])
def test_modes_1_to_4_within_stated_accuracy(fill):
    err = np.sqrt(_ritz_kappa(fill) / _module_kappa(fill)) - 1.0  # period error
    assert np.all(np.abs(err) < (0.0115 if fill == 0.5 else 0.07))


@pytest.mark.parametrize("fill", [0.02, 0.1, 0.8, 0.98, np.float32(0.1)])
def test_warns_outside_valid_fill_range(fill):
    with pytest.warns(UserWarning, match="validity range"):
        s.horizontal_cylinder_periods(1.0, fill)


@pytest.mark.parametrize("fill", [0.15, 0.5, 0.75, np.float64(0.3), np.float32(0.5)])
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


@pytest.mark.parametrize("name", ["width", "height", "fill_fraction", "g"])
@pytest.mark.parametrize(
    "bad",
    [
        None, "", "0.5", [], pytest.param(10**400, id="overflow"),
        np.array([0.5]), np.complex128(0.5j + 0.5),
    ],
)
def test_oval_requires_finite_real_scalars(name, bad):
    args = dict(width=2.0, height=2.0, fill_fraction=0.5, g=s.G_STD)
    args[name] = bad
    with pytest.raises(ValueError, match=name):
        s.oval_tank_periods(**args)


def test_unrepresentable_width_refused():
    with pytest.raises(ValueError, match="width"):
        s.oval_tank_periods(5e-324, 1.0, 0.5)


@pytest.mark.parametrize("count", [sys.maxsize, pytest.param(10**400, id="overflow")])
def test_impossible_result_length_refused_before_calculation(monkeypatch, count):
    def unexpected_geometry(*args):
        pytest.fail("invalid mode count reached the period calculation")

    monkeypatch.setattr(s, "_ellipse_equivalent_rectangle", unexpected_geometry)
    with pytest.raises(ValueError, match="n_modes"):
        s.horizontal_cylinder_periods(1.0, 0.5, n_modes=count)


def test_invalid_mode_count_precedes_fill_warning():
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        with pytest.raises(ValueError, match="n_modes"):
            s.horizontal_cylinder_periods(1.0, 0.1, n_modes=True)


def test_period_error_at_fill_limits():
    # Signed percent errors relative to linear theory, for the first four modes.
    for fill, expected in [
        (0.02, [9.79, -9.28, -11.97, -11.80]),
        (0.98, [10.86, 3.73, 2.24, 1.60]),
    ]:
        with pytest.warns(UserWarning, match="validity range"):
            error = np.sqrt(_ritz_kappa(fill) / _module_kappa(fill)) - 1.0
        assert 100 * error == pytest.approx(expected, abs=0.01)


def test_higher_periods_turn_down_before_half_fill():
    # The rectangle puts the peaks later than the linear circular solution.
    for mode, fill in enumerate([0.418, 0.462, 0.474], start=1):
        for neighbour in (fill - 0.001, fill + 0.001):
            assert _ritz_kappa(fill)[mode] < _ritz_kappa(neighbour)[mode]
        assert _module_kappa(fill)[mode] > _module_kappa(fill + 0.001)[mode]
