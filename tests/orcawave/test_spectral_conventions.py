"""Band normalisation of the two spectrum libraries on shared grids (#9110).

For PM and JONSWAP, ``orcawave.wave_spectrum`` keeps the analytic amplitude, so a finite band
loses the energy outside it. ``hydrodynamics.wave_spectra`` scales the
sampled band so that its trapezoidal m0 equals Hs^2/16. For the same shape
on the same grid the second is the first times k = (Hs^2/16) / m0_analytic,
so m0, m2 and m4 all differ by the one factor k and moment ratios (Tz,
bandwidth) agree.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics import wave_spectra as band_lib
from digitalmodel.orcawave import wave_spectrum as analytic_lib

HS, TP, GAMMA = 4.0, 10.0, 3.3
TARGET_M0 = HS**2 / 16.0  # 1.0 m^2

# (freq_min, freq_max, n_points) in rad/s. omega_p = 2*pi/10 = 0.6283 rad/s.
UNIFORM = (0.05, 4.0, 400)
TRUNCATED = (0.2, 1.2, 21)  # coverage-audit grid behind issue #9110

# Analytic-library m0 (m^2) on each grid, trapezoidal rule.
EXPECTED_ANALYTIC_M0 = {
    ("PM", UNIFORM): 0.999239,
    ("JONSWAP", UNIFORM): 1.00192,
    ("PM", TRUNCATED): 0.910098,
    ("JONSWAP", TRUNCATED): 0.94209,  # audit: 0.9421 m^2
}


def test_each_library_names_its_convention():
    assert analytic_lib.SPECTRUM_NORMALIZATION == "analytic"
    basis = " ".join(band_lib.WaveSpectra.__doc__.split())
    assert "every spectrum here is band renormalised" in basis
    assert "trapezoidal m0 equals Hs^2/16" in basis


def test_two_peak_uses_band_normalization():
    assert "heuristic_two_peak" in analytic_lib.BAND_NORMALIZED_GENERATORS
    densities = []
    for n in (201, 601):
        omega = 0.05 + np.arange(n) * 0.006
        spectrum = analytic_lib.heuristic_two_peak(omega, HS, TP)
        assert analytic_lib.compute_spectral_moments(omega, spectrum).m0 == pytest.approx(TARGET_M0)
        densities.append(spectrum[100])  # Same frequency, 0.65 rad/s, in each band.
    assert densities == pytest.approx([4.698835, 4.465082], abs=1e-6)


def _pair(kind, grid):
    lo, hi, n = grid
    gen = band_lib.WaveSpectra()
    if kind == "PM":
        omega, s_band = gen.pierson_moskowitz(HS, TP, freq_min=lo, freq_max=hi, n_points=n)
        s_analytic = analytic_lib.pierson_moskowitz(omega, HS, TP)
    else:
        omega, s_band = gen.jonswap(HS, TP, GAMMA, freq_min=lo, freq_max=hi, n_points=n)
        s_analytic = analytic_lib.jonswap(omega, HS, TP, GAMMA)
    return omega, s_analytic, s_band


@pytest.mark.parametrize("grid", [UNIFORM, TRUNCATED], ids=["uniform", "truncated"])
@pytest.mark.parametrize("kind", ["PM", "JONSWAP"])
def test_moments_differ_by_one_band_factor(kind, grid):
    omega, s_analytic, s_band = _pair(kind, grid)
    m_a = analytic_lib.compute_spectral_moments(omega, s_analytic)
    m_b = analytic_lib.compute_spectral_moments(omega, s_band)

    assert m_a.m0 == pytest.approx(EXPECTED_ANALYTIC_M0[(kind, grid)], abs=5e-6)
    assert m_b.m0 == pytest.approx(TARGET_M0, rel=1e-12)

    k = TARGET_M0 / m_a.m0
    for order in ("m0", "m2", "m4"):
        assert getattr(m_b, order) == pytest.approx(k * getattr(m_a, order), rel=1e-12)

    p_a = analytic_lib.spectral_periods(m_a)
    p_b = analytic_lib.spectral_periods(m_b)
    for key in ("Tz", "T01", "epsilon"):
        assert math.isclose(p_a[key], p_b[key], rel_tol=1e-9)


def test_truncated_grid_loss_is_larger_than_uniform():
    """The analytic form loses energy outside the band; the band form does not."""
    _, s_u, _ = _pair("PM", UNIFORM)
    _, s_t, _ = _pair("PM", TRUNCATED)
    w_u = np.linspace(*UNIFORM[:2], UNIFORM[2])
    w_t = np.linspace(*TRUNCATED[:2], TRUNCATED[2])
    loss_u = 1.0 - analytic_lib.compute_spectral_moments(w_u, s_u).m0 / TARGET_M0
    loss_t = 1.0 - analytic_lib.compute_spectral_moments(w_t, s_t).m0 / TARGET_M0
    assert loss_u < 1e-3 < 0.08 < loss_t
