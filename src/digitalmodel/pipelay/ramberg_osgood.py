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
    """Finite real number; refuses bool, None, text, times and NaN/inf.

    ``np.timedelta64`` subclasses ``np.signedinteger`` (so it passes
    ``numbers.Real``) and ``float()`` returns its raw count for the ``ns`` and
    generic units; it is refused as a time, as in ``_real_array``.
    """
    if isinstance(value, (bool, np.bool_, np.timedelta64)) or not isinstance(value, numbers.Real):
        raise TypeError(f"{name} must be a real number; got {value!r}")
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite; got {value!r}")
    return value


def _real_array(name: str, value) -> np.ndarray:
    """Finite float array; refuses bool, None, text, complex, dates and times.

    Only signed, unsigned and float dtypes (kinds ``i``, ``u``, ``f``) pass:
    ``timedelta64`` is an ``np.number`` but carries a time unit (and NaT reads
    as a finite -9.2e18), and complex input would silently lose its imaginary
    part in ``astype(float)``.
    """
    if np.ma.is_masked(value):
        raise TypeError(f"{name} contains masked entries")
    if isinstance(value, (tuple, list)) and any(
        isinstance(item, (bool, np.bool_)) or np.ma.is_masked(item)
        for item in np.asarray(value, dtype=object).flat
    ):
        raise TypeError(f"{name} must contain unmasked real numbers")
    raw = np.asarray(value)
    if raw.dtype.kind not in "iuf":
        raise TypeError(f"{name} must be real numbers; got dtype {raw.dtype}")
    out = raw.astype(float)
    if not np.all(np.isfinite(out)):
        raise ValueError(f"{name} must be finite")
    return out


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
        """Strain at finite stress (Pa)."""
        s = _real_array("stress", stress)
        e, sr, eo, n = self.youngs_modulus_pa, self.reference_stress_pa, self.offset_strain, self.exponent
        return s / e + eo * np.sign(s) * (np.abs(s) / sr) ** n

    def stress(self, strain):
        """Stress (Pa) at finite strain; scalar in, float out."""
        eps = _real_array("strain", strain)
        a = np.where(eps == 0.0, 1.0, np.abs(eps))
        e, sr, eo, n = self.youngs_modulus_pa, self.reference_stress_pa, self.offset_strain, self.exponent
        # Solve g(u) = ln(sr e^u / E + eo e^(n u)) - ln|eps| = 0 for
        # u = ln(sigma / sr). g is convex (log-sum-exp) and increasing, and
        # each term alone gives an upper bound, so Newton from the smaller
        # bound converges monotonically. All terms stay in log space, so no
        # strain from subnormal to the float maximum overflows.
        ln_a = np.log(a)
        ln_p0, ln_eo = math.log(sr / e), math.log(eo)
        u = np.minimum(ln_a - ln_p0, (ln_a - ln_eo) / n)
        # Rounding in g is a few ulps of the logs (|ln a|, |u|, |n u|), so a
        # fixed absolute stop such as 1e-14 cannot be met once |ln a| >= 64.
        tiny = 16.0 * np.finfo(float).eps
        done = np.zeros(u.shape, dtype=bool)
        for _ in range(100):
            ln_p, ln_q = ln_p0 + u, ln_eo + n * u
            ln_pq = np.logaddexp(ln_p, ln_q)
            g = ln_pq - ln_a
            w = np.exp(ln_q - ln_pq)  # q / (p + q), in [0, 1]
            du = g / (1.0 + (n - 1.0) * w)
            scale = np.maximum.reduce([np.ones_like(u), np.abs(ln_a), np.abs(u), np.abs(n * u)])
            u = np.where(done, u, u - du)
            done |= (np.abs(g) <= tiny * scale) | (np.abs(du) <= tiny * scale)
            if np.all(done):
                break
        else:
            raise ArithmeticError("Ramberg-Osgood stress did not converge")
        # exp(u) = sigma / sr. Where it would leave the normal float range
        # (|u| > ~708) it loses bits as a subnormal or overflows early when
        # sr < 1, so fold ln sr into the exponent there. Not everywhere: the
        # added ln sr costs ~4e-15 relative, which n amplifies in the strain.
        with np.errstate(over="ignore", under="ignore"):
            mag = np.where(np.abs(u) < 700.0, sr * np.exp(u), np.exp(u + math.log(sr)))
        if not np.all(np.isfinite(mag)):
            raise OverflowError("Ramberg-Osgood stress exceeds the float range")
        out = np.where(eps == 0.0, 0.0, np.sign(eps) * mag)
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
    stresses = stress_of_strain(k * y)
    if np.ma.is_masked(stresses):
        raise ValueError("stress_of_strain returned masked stresses")
    sig = np.asarray(stresses, dtype=float)
    if sig.shape != y.shape:
        raise ValueError(f"stress_of_strain returned shape {sig.shape}; expected {y.shape}")
    if not np.all(np.isfinite(sig)):
        raise ValueError("stress_of_strain returned a non-finite stress")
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
    ``0.0`` for a zero reel curvature (after the tube is checked).
    """
    mat = _material(material)
    kr = _real("reel_curvature", reel_curvature)
    d, t = outer_diameter_m, wall_thickness_m
    _tube(d, t)  # before the short-cut: a bad tube fails even at kr = 0
    if kr == 0.0:
        return 0.0
    a = abs(kr)
    ks = brentq(
        lambda s: ro_residual_curvature(d, t, mat, a, s), -a, 0.0, xtol=1e-12 * a, rtol=1e-12
    )
    return math.copysign(1.0, kr) * float(ks)
