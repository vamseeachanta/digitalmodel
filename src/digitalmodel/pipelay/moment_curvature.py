"""Tube moment-curvature for reel-lay screening (elastic-perfectly-plastic).

First slice of issue #5870. The reel-lay screen in ``workflow.run_reel_lay``
takes the residual curvature from a fixed straightener efficiency. This module
supplies the section response that a curvature-history model needs: the
bending moment of a circular tube at a given curvature, for an
elastic-perfectly-plastic (EPP) material, and the residual curvature left by
elastic unloading (springback).

Method (closed form, no standard values)
----------------------------------------
Plane sections remain plane, so the axial strain at height ``y`` above the
neutral axis is ``eps = kappa * y``. The stress is EPP:
``sigma = E * eps`` for ``|eps| <= eps_y`` and ``sigma_y * sign(eps)`` beyond,
with ``eps_y = sigma_y / E``. Ovalisation, axial force, pressure and hardening
are not represented; they are the later steps of #5870.

Thin ring of radius ``r`` and thickness ``dr``. With ``y = r sin(theta)`` the
fibres yield where ``|sin(theta)| > 1/phi``, ``phi = kappa * r / eps_y``.
Integrating ``sigma * y`` round the ring gives, for ``phi > 1``::

    M / M_y = (2 / pi) * (phi * alpha + cos(alpha)),  alpha = arcsin(1 / phi)

and ``M / M_y = phi`` for ``phi <= 1``, where ``M_y = pi r^2 dr sigma_y`` is the
first-yield moment of the ring. The limits are ``1`` at ``phi = 1`` and
``4 / pi`` as ``phi -> infinity``, the plastic shape factor of a thin tube.

Thick tube. The annulus is a stack of thin rings, each with its own yield
curvature ``eps_y / r``. The section moment is the radial integral::

    M(kappa) = integral_{r_i}^{r_o} pi r^2 sigma_y m(kappa r / eps_y) dr

where ``m`` is the ring ratio above. The integrand is continuous and has a
continuous first derivative, so Gauss-Legendre quadrature converges quickly.
In the elastic range this reproduces ``M = E I kappa`` with
``I = pi (D^4 - D_i^4) / 64``; in the fully plastic limit it reproduces
``M_p = sigma_y (D^3 - D_i^3) / 6``, the plastic section modulus of a tube.

Springback. Unloading from moment ``M`` is elastic while the stress change at
the outer fibre, ``M r_o / I``, does not exceed ``2 sigma_y``. The residual
curvature is then ``kappa - M / (E I)``. For EPP the moment never exceeds
``M_p`` and ``M_p / M_y`` is at most ``16 / (3 pi) = 1.698`` (solid section), so
unloading from a monotonic bend stays elastic; the check is kept as a guard.

Comparator class: ``closed-form``. The tests check the ring formula against
its limits, the thick-tube integral against ``E I kappa`` and the plastic
modulus, and both against an independent fibre-grid integration of the
annulus that does not use the ring formula.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Iterable, List

import numpy as np

from digitalmodel.common import validate

__all__ = [
    "TubeSection",
    "thin_ring_moment_ratio",
    "epp_moment",
    "springback_residual_curvature",
    "moment_curvature_table",
]

_GAUSS_POINTS = 64


@dataclass(frozen=True)
class TubeSection:
    """Circular tube with an elastic-perfectly-plastic material (SI units).

    Parameters
    ----------
    outer_diameter_m:
        Outer diameter D, m.
    wall_thickness_m:
        Wall thickness t, m; ``0 < t <= D / 2`` (``t = D / 2`` is a solid bar).
    youngs_modulus_pa:
        Young's modulus E, Pa.
    yield_stress_pa:
        Yield stress sigma_y, Pa. The caller chooses the basis (for example
        SMYS or a measured yield); none is assumed here.
    """

    outer_diameter_m: float
    wall_thickness_m: float
    youngs_modulus_pa: float
    yield_stress_pa: float

    def __post_init__(self) -> None:
        for name in ("outer_diameter_m", "wall_thickness_m", "youngs_modulus_pa", "yield_stress_pa"):
            object.__setattr__(self, name, validate.positive(name, getattr(self, name)))
        d, t = self.outer_diameter_m, self.wall_thickness_m
        if t > d / 2.0:
            raise ValueError(f"wall_thickness_m {t!r} exceeds outer radius {d / 2.0!r}")

    @property
    def outer_radius_m(self) -> float:
        return self.outer_diameter_m / 2.0

    @property
    def inner_radius_m(self) -> float:
        return self.outer_radius_m - self.wall_thickness_m

    @property
    def yield_strain(self) -> float:
        return self.yield_stress_pa / self.youngs_modulus_pa

    @property
    def second_moment_m4(self) -> float:
        """I = pi (D^4 - D_i^4) / 64, m^4."""
        ro, ri = self.outer_radius_m, self.inner_radius_m
        return math.pi * (ro**4 - ri**4) / 4.0

    @property
    def yield_curvature_1_per_m(self) -> float:
        """Curvature at first yield of the outer fibre, eps_y / r_o, 1/m."""
        return self.yield_strain / self.outer_radius_m

    @property
    def yield_moment_nm(self) -> float:
        """First-yield moment M_y = sigma_y I / r_o, N m."""
        return self.yield_stress_pa * self.second_moment_m4 / self.outer_radius_m

    @property
    def plastic_moment_nm(self) -> float:
        """Fully plastic moment M_p = sigma_y (D^3 - D_i^3) / 6, N m."""
        d = self.outer_diameter_m
        di = 2.0 * self.inner_radius_m
        return self.yield_stress_pa * (d**3 - di**3) / 6.0


def thin_ring_moment_ratio(phi: float) -> float:
    """M / M_y of a thin EPP ring at curvature ratio ``phi = kappa r / eps_y``.

    Odd in ``phi``. Equal to ``phi`` up to first yield and to
    ``(2/pi)(phi*asin(1/phi) + sqrt(1 - 1/phi^2))`` beyond it.
    """
    phi = validate.finite("phi", phi)
    a = abs(phi)
    if a <= 1.0:
        return phi
    alpha = math.asin(1.0 / a)
    ratio = (2.0 / math.pi) * (a * alpha + math.cos(alpha))
    return math.copysign(ratio, phi)


def epp_moment(section: TubeSection, curvature_1_per_m: float) -> float:
    """Bending moment (N m) of the tube at a signed curvature (1/m)."""
    kappa = validate.finite("curvature_1_per_m", curvature_1_per_m)
    if kappa == 0.0:
        return 0.0
    ri, ro = section.inner_radius_m, section.outer_radius_m
    eps_y = section.yield_strain
    sigma_y = section.yield_stress_pa
    # Split the radial interval where the ring at radius r first yields
    # (r* = eps_y / |kappa|): the integrand's second derivative jumps there.
    r_star = eps_y / abs(kappa)
    edges = [ri]
    if ri < r_star < ro:
        edges.append(r_star)
    edges.append(ro)
    nodes, weights = np.polynomial.legendre.leggauss(_GAUSS_POINTS)
    total = 0.0
    for a, b in zip(edges[:-1], edges[1:]):
        half, mid = (b - a) / 2.0, (b + a) / 2.0
        for x, w in zip(nodes, weights):
            r = mid + half * x
            m = thin_ring_moment_ratio(kappa * r / eps_y)
            total += w * half * math.pi * r * r * sigma_y * m
    return total


def springback_residual_curvature(
    section: TubeSection, curvature_1_per_m: float
) -> float:
    """Residual curvature (1/m) after elastic unloading from ``curvature``.

    Raises ``ValueError`` if unloading would reverse-yield the outer fibre
    (stress change above ``2 sigma_y``); EPP monotonic bending never does.
    """
    kappa = validate.finite("curvature_1_per_m", curvature_1_per_m)
    moment = epp_moment(section, kappa)
    delta_sigma = abs(moment) * section.outer_radius_m / section.second_moment_m4
    if delta_sigma > 2.0 * section.yield_stress_pa * (1.0 + 1e-12):
        raise ValueError("elastic unloading assumption violated (reverse yield)")
    return kappa - moment / (section.youngs_modulus_pa * section.second_moment_m4)


def moment_curvature_table(
    section: TubeSection, curvature_ratios: Iterable[float]
) -> List[dict]:
    """Rows of curvature, moment and springback at ``kappa / kappa_y`` ratios."""
    rows = []
    ky = section.yield_curvature_1_per_m
    my = section.yield_moment_nm
    if isinstance(curvature_ratios, (str, bytes)):
        raise TypeError("curvature_ratios must be an iterable of real numbers")
    for ratio in curvature_ratios:
        ratio = validate.finite("curvature_ratio", ratio)
        kappa = ratio * ky
        moment = epp_moment(section, kappa)
        residual = springback_residual_curvature(section, kappa)
        rows.append(
            {
                "curvature_ratio": ratio,
                "curvature_1_per_m": kappa,
                "moment_nm": moment,
                "moment_ratio": moment / my,
                "outer_fibre_strain": kappa * section.outer_radius_m,
                "residual_curvature_1_per_m": residual,
                "residual_curvature_ratio": residual / ky,
            }
        )
    return rows
