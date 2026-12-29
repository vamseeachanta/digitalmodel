"""Checks of the tensioned-beam natural frequencies and the WKB phase-integral solver."""
import math

import pytest

from digitalmodel.subsea.viv_analysis import tensioned_beam_modes as TB


def test_mode_phases_and_factors():
    assert TB.mode_phase(2) == pytest.approx(2 * math.pi)
    assert TB.mode_phase(1, "clamped") == pytest.approx(1.5 * math.pi)
    assert TB.mode_eigenvalue_factor(1) == pytest.approx(math.pi**2)
    assert TB.mode_half_wavelength(4, 100.0) == 25.0


def test_string_and_beam_limits():
    # string: f1 = 1/(2 L) sqrt(T/m) = 1/200 * sqrt(1e6/100) = 0.5 Hz
    assert TB.taut_string_natural_frequency(1, 100.0, 1.0e6, 100.0) == pytest.approx(0.5)
    assert TB.tensioned_beam_natural_frequency(1, 100.0, 0.0, 1.0e6, 100.0) == pytest.approx(0.5)
    # pinned beam, no tension: f = pi/2 / L^2 sqrt(EI/m)
    f_beam = TB.tensioned_beam_natural_frequency(1, 10.0, 1.0e6, 0.0, 100.0)
    assert f_beam == pytest.approx(math.pi / 2 / 100 * 100.0)
    w = TB.tensioned_beam_circular_frequency(math.pi / 10, 1.0e6, 1.0e4, 100.0)
    k = math.pi / 10
    assert w == pytest.approx(k * math.sqrt(k * k * 1.0e4 + 100.0))


def test_wkb_matches_uniform_beam():
    # uniform member: the WKB phase condition reproduces the exact pinned frequency
    n, L, EI, T, m = 3, 100.0, 2.0e7, 1.5e6, 300.0
    seg = 20
    w_exact = 2 * math.pi * TB.tensioned_beam_natural_frequency(n, L, EI, T, m)
    w = TB.wkb_natural_circular_frequency(n, [L / seg] * seg, [T] * seg, EI, m)
    assert w == pytest.approx(w_exact, rel=1e-10)
    k = TB.wkb_local_wavenumber(w_exact, T, EI, m)
    assert k == pytest.approx(n * math.pi / L, rel=1e-12)
    assert TB.wkb_phase_integral(w_exact, [L / seg] * seg, [T] * seg, EI, m) == pytest.approx(n * math.pi)


def test_string_limit_of_local_wavenumber_and_tension_profile():
    assert TB.wkb_local_wavenumber(2.0, 400.0, 0.0, 100.0) == pytest.approx(1.0)
    pos, ten = TB.linear_tension_profile(1000.0, 500.0, 100.0, 4)
    assert pos == pytest.approx([12.5, 37.5, 62.5, 87.5])
    assert ten == pytest.approx([937.5, 812.5, 687.5, 562.5])


def test_pipe_mass_per_length():
    m = TB.pipe_mass_per_length(1.0, 0.8, 7850.0, 1000.0, 1025.0, 1.0)
    q = math.pi / 4
    assert m == pytest.approx(q * 0.36 * 7850 + q * 0.64 * 1000 + q * 1.0 * 1025)


@pytest.mark.parametrize("ends", ["clamped", "free"])
def test_zero_ei_string_limit_is_pinned_only(ends):
    # the beam phase 1.5 pi would turn the 0.50 Hz string into 0.75 Hz
    with pytest.raises(ValueError):
        TB.tensioned_beam_natural_frequency(1, 100.0, 0.0, 1.0e6, 100.0, ends)
    with pytest.raises(ValueError):
        TB.wkb_natural_circular_frequency(1, [50.0, 50.0], [1.0e6, 1.0e6], [0.0, 1.0e3], 100.0, ends)
    # with bending stiffness the beam phase is still available
    f = TB.tensioned_beam_natural_frequency(1, 10.0, 1.0e6, 0.0, 100.0, ends)
    assert f == pytest.approx((1.5 * math.pi / 10.0) ** 2 * math.sqrt(1.0e4) / (2 * math.pi))


def test_tension_dominated_root_keeps_its_precision():
    # omega = 1 rad/s, T = 1e8 N, EI = 0.1 N m2, m = 1 kg/m: the subtractive form returns 0
    w, t, ei, m = 1.0, 1.0e8, 0.1, 1.0
    k = TB.wkb_local_wavenumber(w, t, ei, m)
    k2_ref = 2 * m * w**2 / (t + math.sqrt(t**2 + 4 * ei * m * w**2))
    assert k == pytest.approx(math.sqrt(k2_ref), rel=1e-14)
    assert k == pytest.approx(1.0e-4, rel=1e-9)
    # the root satisfies the dispersion relation, and compression uses the direct form
    assert ei * k**4 + t * k**2 == pytest.approx(m * w**2, rel=1e-12)
    kc = TB.wkb_local_wavenumber(2.0, -50.0, 10.0, 3.0)
    assert 10.0 * kc**4 - 50.0 * kc**2 == pytest.approx(3.0 * 4.0, rel=1e-12)
    assert TB.wkb_local_wavenumber(0.0, 1.0e3, 1.0, 1.0) == 0.0


def test_wkb_with_varying_tension_matches_string_phase_sum():
    # pinned string of four segments with different tensions: omega = n pi / sum(dx sqrt(m / T))
    dx, tensions, m = [25.0] * 4, [937.5, 812.5, 687.5, 562.5], 2.0
    w_ref = 2 * math.pi / math.fsum(d * math.sqrt(m / t) for d, t in zip(dx, tensions))
    w = TB.wkb_natural_circular_frequency(2, dx, tensions, 0.0, m)
    assert w == pytest.approx(w_ref, rel=1e-11)


def test_wkb_euler_limit():
    # Pinned Euler load pi² EI / L² = 98696 N. Above it no positive root exists.
    with pytest.raises(ValueError, match="buckling"):
        TB.wkb_natural_circular_frequency(1, [10], [-120000], 1e6, 100)
    assert TB.wkb_local_wavenumber(0, -120000, 1e6, 100) == pytest.approx(math.sqrt(.12))
    expected = TB.tensioned_beam_natural_frequency(1, 10, 1e6, -90000, 100)
    assert TB.wkb_natural_circular_frequency(1, [10], [-90000], 1e6, 100) == pytest.approx(2 * math.pi * expected)
