"""Ochi-Hubble docstring states the 1/4 factor on Hs_j^2 (#4275 item 33).

Each component integrates to Hs_j^2/16 (BOEM Metocean RP, Eq. 5-16), which
requires the Hs_j^2/4 coefficient that the implementation already uses.
"""

import numpy as np
from scipy.special import gamma as gamma_func

from digitalmodel.orcawave.wave_spectrum import ochi_hubble

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


def test_docstring_equation_has_quarter_factor():
    doc = " ".join(ochi_hubble.__doc__.split())
    assert "* Hs_j^2 / 4 / omega^(4*lam_j+1)" in doc


def test_documented_component_matches_implementation_and_integrates_to_m0():
    hs, tp, lam = 4.0, 2.0 * np.pi, 1.0
    omega_p = 2.0 * np.pi / tp
    omega = np.linspace(0.05, 60.0, 400_000)
    q = (4.0 * lam + 1.0) / 4.0
    documented = (
        (q * omega_p**4) ** lam / gamma_func(lam) * hs**2 / 4.0
        / omega ** (4.0 * lam + 1.0) * np.exp(-q * (omega_p / omega) ** 4)
    )
    # Second component with zero height contributes nothing.
    implemented = ochi_hubble(omega, hs, tp, lam, 0.0, tp, lam)
    np.testing.assert_allclose(implemented, documented, rtol=1e-12)
    # Ordinate at omega = omega_p = 1 rad/s: 1.432524 m^2 s/rad.
    at_peak = ochi_hubble(np.array([1.0]), hs, tp, lam, 0.0, tp, lam)[0]
    assert abs(at_peak - 1.432524) < 1e-6
    assert abs(_trapezoid(implemented, omega) - hs**2 / 16.0) < 1e-3
