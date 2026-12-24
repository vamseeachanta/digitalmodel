"""Ramberg-Osgood tube section for the reeling cycle (issue #5870).

Fifth slice of issue #5870. The earlier slices use an elastic-perfectly-plastic
(EPP) or bilinear material. This module gives the monotonic moment-curvature
of a circular tube for the Ramberg-Osgood curve::

    eps = sigma / E + eps_o * sign(sigma) * (|sigma| / sigma_r) ** n

with ``E``, the reference stress ``sigma_r``, the offset strain ``eps_o`` (the
plastic strain at ``sigma_r``) and the exponent ``n > 1`` all caller inputs;
no grade value is assumed. A large exponent approaches the EPP tube with
``sigma_y = sigma_r``.

Not represented: reverse bending (the reeling cycle with Masing's rule is a
follow-up), ovalisation, axial force, internal pressure and liner.
"""

from __future__ import annotations

import math
import numbers
from dataclasses import dataclass
from typing import Callable

import numpy as np

__all__ = [
    "RambergOsgood",
    "tube_moment_from_stress",
    "ro_moment",
]

_NR, _NT = 32, 96
_XR, _WR = np.polynomial.legendre.leggauss(_NR)
_XT, _WT = np.polynomial.legendre.leggauss(_NT)


def _real(name: str, value) -> float:
    """Finite real number; refuses bool, None, text and NaN/inf."""
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Real):
        raise TypeError(f"{name} must be a real number; got {value!r}")
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite; got {value!r}")
    return value


def _pos(name: str, value) -> float:
    value = _real(name, value)
    if value <= 0.0:
        raise ValueError(f"{name} must be positive; got {value!r}")
    return value


@dataclass(frozen=True)
class RambergOsgood:
    """Ramberg-Osgood material (SI units); all four parameters finite, > 0."""

    youngs_modulus_pa: float
    reference_stress_pa: float
    offset_strain: float
    exponent: float

    def __post_init__(self) -> None:
        for name in ("youngs_modulus_pa", "reference_stress_pa", "offset_strain"):
            object.__setattr__(self, name, _pos(name, getattr(self, name)))
        n = _pos("exponent", self.exponent)
        if n <= 1.0:
            raise ValueError(f"exponent must exceed 1; got {n!r}")
        object.__setattr__(self, "exponent", n)

    def strain(self, stress):
        s = np.asarray(stress, dtype=float)
        e, sr, eo, n = self.youngs_modulus_pa, self.reference_stress_pa, self.offset_strain, self.exponent
        return s / e + eo * np.sign(s) * (np.abs(s) / sr) ** n

    def stress(self, strain):
        """Stress (Pa) at finite strain; scalar in, float out."""
        raw = np.asarray(strain)
        if raw.dtype == bool or not np.issubdtype(raw.dtype, np.number):
            raise TypeError(f"strain must be numeric; got dtype {raw.dtype}")
        eps = raw.astype(float)
        if not np.all(np.isfinite(eps)):
            raise ValueError("strain must be finite")
        a = np.where(eps == 0.0, 1.0, np.abs(eps))
        e, sr, eo, n = self.youngs_modulus_pa, self.reference_stress_pa, self.offset_strain, self.exponent
        # Solve g(u) = ln(sr e^u / E + eo e^(n u)) - ln|eps| = 0 for
        # u = ln(sigma / sr). g is convex (log-sum-exp) and increasing, and
        # each term alone gives an upper bound, so Newton from the smaller
        # bound converges monotonically.
        u = np.minimum(np.log(e * a / sr), np.log(a / eo) / n)
        for _ in range(100):
            p, q = sr * np.exp(u) / e, eo * np.exp(n * u)
            g = np.log(p + q) - np.log(a)
            u = u - g * (p + q) / (p + n * q)
            if np.all(np.abs(g) <= 1e-14):
                break
        else:
            raise ArithmeticError("Ramberg-Osgood stress did not converge")
        out = np.where(eps == 0.0, 0.0, np.sign(eps) * sr * np.exp(u))
        return float(out) if out.ndim == 0 else out


def _tube(d, t):
    d, t = _pos("outer_diameter_m", d), _pos("wall_thickness_m", t)
    if t > d / 2.0:
        raise ValueError(f"wall_thickness_m {t!r} exceeds outer radius {d / 2.0!r}")
    return d / 2.0 - t, d / 2.0


def tube_moment_from_stress(
    outer_diameter_m: float,
    wall_thickness_m: float,
    stress_of_strain: Callable[[np.ndarray], np.ndarray],
    curvature_1_per_m: float,
) -> float:
    """Moment (N m) of a tube for an odd, vectorised stress function.

    ``M = 4 int_ri^ro int_0^(pi/2) sigma(kappa r sin(th)) r^2 sin(th) dth dr``
    by Gauss-Legendre (32 radial by 96 angular points).
    """
    ri, ro = _tube(outer_diameter_m, wall_thickness_m)
    k = _real("curvature_1_per_m", curvature_1_per_m)
    if k == 0.0:
        return 0.0
    r = (ro + ri) / 2.0 + (ro - ri) / 2.0 * _XR
    th = math.pi / 4.0 * (1.0 + _XT)
    y = np.outer(r, np.sin(th))
    sig = np.asarray(stress_of_strain(k * y), dtype=float)
    w = np.outer(_WR * (ro - ri) / 2.0 * r, _WT * math.pi / 4.0)
    return float(4.0 * np.sum(w * sig * y))


def ro_moment(outer_diameter_m, wall_thickness_m, material: RambergOsgood, curvature_1_per_m) -> float:
    """Monotonic moment (N m) of the Ramberg-Osgood tube at a signed curvature."""
    return tube_moment_from_stress(outer_diameter_m, wall_thickness_m, material.stress, curvature_1_per_m)
