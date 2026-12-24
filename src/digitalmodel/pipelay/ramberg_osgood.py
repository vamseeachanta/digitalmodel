"""Ramberg-Osgood tube section for the reeling cycle (issue #5870).

Fifth slice of issue #5870. The earlier slices use an elastic-perfectly-plastic
(EPP) or bilinear material. This module gives the monotonic moment-curvature
of a circular tube for the Ramberg-Osgood curve::

    eps = sigma / E + eps_o * sign(sigma) * (|sigma| / sigma_r) ** n

with ``E``, the reference stress ``sigma_r``, the offset strain ``eps_o`` (the
plastic strain at ``sigma_r``) and the exponent ``n > 1`` all caller inputs;
no grade value is assumed. A large exponent approaches the EPP tube with
``sigma_y = sigma_r``.

Reverse bending (issue #6665) uses Masing's rule at the section: after a
reversal at ``(kappa_p, M_p)`` the moment is ``M_p + 2 M((kappa - kappa_p) / 2)``.
For a tube of Ramberg-Osgood fibres with strain ``kappa * y`` every fibre
reverses at once, so the section rule follows from the fibre rule. The release
to zero moment after the straightener is a second reversal on the doubled
curve, softer than ``E I``, not an elastic unload.

Not represented: the aligner stage, ovalisation, axial force, internal
pressure and liner.
"""

from __future__ import annotations

import math
import numbers
from dataclasses import dataclass
from typing import Callable

import numpy as np
from scipy.optimize import brentq

__all__ = [
    "RambergOsgood",
    "tube_moment_from_stress",
    "ro_moment",
    "ro_masing_moment",
    "ro_residual_curvature",
    "ro_straightener_curvature_for_zero_residual",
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


def _material(material) -> RambergOsgood:
    if not isinstance(material, RambergOsgood):
        raise TypeError(f"material must be RambergOsgood; got {type(material).__name__}")
    return material


def _reverse(d, t, mat, kp, k) -> float:
    """Masing branch from a reversal at ``kp`` (inputs already checked)."""
    if kp == 0.0:
        return ro_moment(d, t, mat, k)
    return ro_moment(d, t, mat, kp) + 2.0 * ro_moment(d, t, mat, (k - kp) / 2.0)


def ro_masing_moment(
    outer_diameter_m, wall_thickness_m, material: RambergOsgood, peak_curvature, curvature
) -> float:
    """Moment (N m) after one reversal at ``peak_curvature`` from straight.

    ``M(kp) + 2 M((k - kp) / 2)`` with ``M`` the monotonic ``ro_moment``. The
    branch closes on ``-M(kp)`` at ``k = -kp``; ``curvature`` must lie in
    ``[-|kp|, |kp|]`` (ValueError otherwise).
    """
    mat = _material(material)
    kp = _real("peak_curvature", peak_curvature)
    k = _real("curvature", curvature)
    if abs(k) > abs(kp):
        raise ValueError(f"curvature {k!r} lies beyond the reversal range |{kp!r}|")
    return _reverse(outer_diameter_m, wall_thickness_m, mat, kp, k)


def ro_residual_curvature(
    outer_diameter_m,
    wall_thickness_m,
    material: RambergOsgood,
    reel_curvature,
    straightener_curvature,
) -> float:
    """Residual curvature (1/m) after reel on, straightener and release.

    The pipe is bent from straight to ``reel_curvature`` (non-zero), back to
    ``straightener_curvature`` in ``[-|kr|, |kr|]`` on the Masing branch, and
    released to zero moment. A setting equal to ``reel_curvature`` gives the
    springback residual without a straightener. The release follows the
    doubled curve: if the moment at the setting still has the sign of the
    reel bend, the release continues the reverse branch from the reel;
    otherwise it is a second reversal ``M_s + 2 M((k - ks) / 2)``, which by
    Masing closure returns to ``(kr, M_r)``. The residual therefore rises
    strictly with the setting while the moment at the setting is reversed,
    and equals the springback residual for any setting whose moment keeps the
    reel sign.
    """
    mat = _material(material)
    kr = _real("reel_curvature", reel_curvature)
    ks = _real("straightener_curvature", straightener_curvature)
    if kr == 0.0:
        raise ValueError("reel_curvature must be non-zero")
    if abs(ks) > abs(kr):
        raise ValueError(f"straightener_curvature {ks!r} lies beyond |{kr!r}|")
    d, t = outer_diameter_m, wall_thickness_m
    _tube(d, t)
    sgn = math.copysign(1.0, kr)
    kr, ks = abs(kr), sgn * ks
    ms = _reverse(d, t, mat, kr, ks)
    tol = dict(xtol=1e-13 * kr, rtol=1e-13)
    if ms == 0.0:
        res = ks
    elif ms > 0.0:
        res = brentq(lambda k: _reverse(d, t, mat, kr, k), -kr, ks, **tol)
    else:
        res = brentq(lambda k: ms + 2.0 * ro_moment(d, t, mat, (k - ks) / 2.0), ks, kr, **tol)
    return sgn * float(res)


def ro_straightener_curvature_for_zero_residual(
    outer_diameter_m, wall_thickness_m, material: RambergOsgood, reel_curvature
) -> float:
    """Straightener curvature (1/m) that leaves the pipe straight on release.

    Root of ``ro_residual_curvature`` by brentq on ``[-kr, 0]``; returns
    ``0.0`` for a zero reel curvature.
    """
    mat = _material(material)
    kr = _real("reel_curvature", reel_curvature)
    if kr == 0.0:
        return 0.0
    d, t = outer_diameter_m, wall_thickness_m
    a = abs(kr)
    ks = brentq(
        lambda s: ro_residual_curvature(d, t, mat, a, s), -a, 0.0, xtol=1e-12 * a, rtol=1e-12
    )
    return math.copysign(1.0, kr) * float(ks)
