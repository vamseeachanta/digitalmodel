"""Reeling cycle for an EPP tube: curvature history and straightener setting.

Second slice of issue #5870, built on ``moment_curvature`` (first slice).

Two independent routes
----------------------
1. ``FibreSection`` tracks the plastic strain of every fibre of the annulus
   (polar midpoint grid) through any curvature history. For 1-D perfect
   plasticity a single return-mapping step is exact for a monotone strain
   increment, so each step between listed curvatures is exact on the grid.
   One extra fibre at the outer radius (``y = r_o``, no area) gives the
   outer-fibre plastic strain without grid error.
2. Masing's rule, which is exact for a section of EPP fibres with strain
   ``kappa * y`` (a parallel set of elastic-perfectly-plastic elements): after
   a reversal at ``(kappa_p, M_p)`` the curve is
   ``M(kappa) = M_p + 2 * M_mono((kappa - kappa_p) / 2)``, with ``M_mono`` the
   monotonic curve (``epp_moment``), for ``|kappa| <= |kappa_p|``. Beyond
   that range the section is back on the monotonic curve. The section
   re-yields after a curvature
   change of ``2 kappa_y``. This is a section-level effect only: each fibre
   keeps fixed yield limits, so no material Bauschinger effect is modelled.

``straightener_curvature_for_zero_residual`` uses route 2; the tests check it
with route 1. Ovalisation, axial force, pressure and hardening are not
represented.
"""

from __future__ import annotations

import math
from typing import Iterable, List

import numpy as np
from scipy.optimize import brentq

from digitalmodel.pipelay.moment_curvature import TubeSection, epp_moment

__all__ = [
    "FibreSection",
    "masing_reverse_moment",
    "residual_curvature_after_straightener",
    "straightener_curvature_for_zero_residual",
    "straightener_sensitivity",
]


def _finite(name: str, value: float) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite; got {value!r}")
    return value


class FibreSection:
    """EPP fibre model of a ``TubeSection`` that remembers plastic strain."""

    def __init__(self, section: TubeSection, n_radial: int = 16, n_theta: int = 720):
        n_radial, n_theta = int(n_radial), int(n_theta)
        if n_radial < 1 or n_theta < 4:
            raise ValueError("n_radial must be >= 1 and n_theta >= 4")
        self.section = section
        ri, ro = section.inner_radius_m, section.outer_radius_m
        dr, dt = (ro - ri) / n_radial, 2.0 * math.pi / n_theta
        r = ri + (np.arange(n_radial) + 0.5) * dr
        th = (np.arange(n_theta) + 0.5) * dt
        rr, tt = np.meshgrid(r, th, indexing="ij")
        # Last entry: zero-area tracking fibre at the outer fibre.
        self._y = np.append((rr * np.sin(tt)).ravel(), ro)
        self._area = np.append((rr * dr * dt).ravel(), 0.0)
        self._eps_p = np.zeros_like(self._y)
        self._accum = np.zeros_like(self._y)
        self.curvature_1_per_m = 0.0
        self.bending_stiffness_nm2 = section.youngs_modulus_pa * float(
            np.sum(self._area * self._y**2)
        )

    def _trial(self, kappa: float):
        e, sy = self.section.youngs_modulus_pa, self.section.yield_stress_pa
        sigma_trial = e * (kappa * self._y - self._eps_p)
        sigma = np.clip(sigma_trial, -sy, sy)
        d_eps_p = (sigma_trial - sigma) / e
        return float(np.sum(sigma * self._y * self._area)), d_eps_p

    def bend_to(self, curvature_1_per_m: float) -> dict:
        """Move monotonically to ``curvature`` and return the state there."""
        kappa = _finite("curvature_1_per_m", curvature_1_per_m)
        moment, d_eps_p = self._trial(kappa)
        self._eps_p = self._eps_p + d_eps_p
        self._accum = self._accum + np.abs(d_eps_p)
        self.curvature_1_per_m = kappa
        return {
            "curvature_1_per_m": kappa,
            "moment_nm": moment,
            "outer_fibre_plastic_strain": float(self._eps_p[-1]),
            "outer_fibre_accumulated_plastic_strain": float(self._accum[-1]),
            "max_accumulated_plastic_strain": float(self._accum.max()),
        }

    def unload(self) -> dict:
        """Release the moment elastically; return the state at zero moment."""
        moment, _ = self._trial(self.curvature_1_per_m)
        kappa_res = self.curvature_1_per_m - moment / self.bending_stiffness_nm2
        check, d_eps_p = self._trial(kappa_res)
        if np.any(d_eps_p != 0.0) or abs(check) > 1e-9 * self.section.yield_moment_nm:
            raise ValueError("unloading is not elastic (reverse yield)")
        return self.bend_to(kappa_res)

    def history(self, curvatures: Iterable[float]) -> List[dict]:
        """Apply listed curvatures in turn; each step is a monotone segment."""
        rows = [self.bend_to(k) for k in curvatures]
        if not rows:
            raise ValueError("curvatures must not be empty")
        return rows


def masing_reverse_moment(
    section: TubeSection, peak_curvature: float, curvature: float
) -> float:
    """Moment (N m) after a reversal at ``peak_curvature`` from a virgin state.

    The doubled (Masing) branch ``M_p + 2 M_mono((k - k_p) / 2)`` holds for
    ``|k| <= |k_p|``. At ``k = -k_p`` every EPP fibre is back at its virgin
    stress for that curvature, and beyond either end (``|k| > |k_p|``) the
    section follows the monotonic curve ``epp_moment(section, k)``, so the
    moment never exceeds the fully plastic moment (MCEER-15-0002, sec.
    2.1.2.2, rules 2-3; checked by ``FibreSection``).
    """
    kp = _finite("peak_curvature", peak_curvature)
    k = _finite("curvature", curvature)
    if abs(k) >= abs(kp):
        return epp_moment(section, k)
    return epp_moment(section, kp) + 2.0 * epp_moment(section, (k - kp) / 2.0)


def straightener_curvature_for_zero_residual(
    section: TubeSection, reel_curvature: float
) -> float:
    """Reverse curvature (1/m) that leaves the pipe straight after release.

    The pipe is bent to ``reel_curvature`` from straight, then bent the other
    way to the returned curvature and released elastically. Returns ``0.0``
    when the reel bend is elastic (no straightening needed).
    """
    kr = _finite("reel_curvature", reel_curvature)
    if abs(kr) <= section.yield_curvature_1_per_m:
        return 0.0
    ei = section.youngs_modulus_pa * section.second_moment_m4

    def residual(ks: float) -> float:
        return ks - masing_reverse_moment(section, kr, ks) / ei

    # residual(kr) is the springback residual (sign of kr); residual(-kr) is
    # its negative, so the root lies between.
    return brentq(residual, -kr, kr, xtol=1e-14 * abs(kr), rtol=1e-12)


def residual_curvature_after_straightener(
    section: TubeSection, reel_curvature: float, straightener_curvature: float
) -> float:
    """Residual curvature (1/m) after reel bend, straightener bend and release.

    The pipe is bent from straight to ``reel_curvature``, then to
    ``straightener_curvature`` (the reverse moment from Masing's rule), and
    released elastically. Release is elastic because the moment change is at
    most ``M_p``, which is less than ``2 M_y`` for any tube.
    """
    kr = _finite("reel_curvature", reel_curvature)
    ks = _finite("straightener_curvature", straightener_curvature)
    ei = section.youngs_modulus_pa * section.second_moment_m4
    return ks - masing_reverse_moment(section, kr, ks) / ei


def straightener_sensitivity(
    section: TubeSection,
    reel_curvature: float,
    straightener_curvatures: Iterable[float],
) -> List[dict]:
    """Residual curvature for each straightener setting.

    ``equivalent_efficiency`` is ``1 - residual / reel_curvature``, the value
    that ``workflow.run_reel_lay`` takes as the fixed input
    ``straightener_efficiency``.
    """
    kr = _finite("reel_curvature", reel_curvature)
    if kr == 0.0:
        raise ValueError("reel_curvature must be non-zero")
    rows = []
    for ks in straightener_curvatures:
        ks = _finite("straightener_curvature", ks)
        res = residual_curvature_after_straightener(section, kr, ks)
        rows.append(
            {
                "straightener_curvature_1_per_m": ks,
                "residual_curvature_1_per_m": float(res),
                "equivalent_efficiency": float(1.0 - res / kr),
            }
        )
    if not rows:
        raise ValueError("straightener_curvatures must not be empty")
    return rows
