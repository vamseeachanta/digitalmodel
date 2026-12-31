"""Moment and rotation profile below a riser flexible joint and stress joint.

A steel catenary riser hung off through a flexible joint has a tapered stress
joint below it. The joint and the tensioned pipe share the imposed top
rotation. This module solves the profile with a shooting method that reuses
the building blocks of :mod:`digitalmodel.riser.flex_joint_fatigue`.

Units are SI throughout: m, N, Pa, N m, rad, and N m/rad for stiffness.
``z`` is measured downward from the joint's centre of rotation.

Method:

1. :func:`march_grid` builds 306 nodes from ``z = 0``: 80 steps of ``h1``,
   121 of ``h2`` and 104 of ``h3``. A step that would cross ``L1`` or ``L``
   ends on it. The far end ``z_N`` is therefore set by the step lengths.
2. At the far end the pipe is a long tensioned beam, ``M_N = K_inf phi_N``
   with ``K_inf = sqrt(E I(z_N) T)`` (semi-infinite beam under tension; the
   slope decays as ``exp(-z/l)``, ``l = sqrt(E I / T)``). A warning is given
   when ``z_N < 2 l``, where that end condition is poor.
3. ``dM/dz = -T sin(phi)`` and ``dphi/dz = -M / (E I)`` are marched from
   ``z_N`` back to ``0`` with the predictor-corrector
   :func:`~digitalmodel.riser.flex_joint_fatigue.tensioned_pipe_step`.
4. ``phi_N`` is found by a secant solve with bracketed fallback so that
   ``phi_0 + M_0 / k_fj = theta`` to ``|residual| < 1e-9 deg``.

For a non-linear joint, :func:`static_dynamic_joint_rotation` corrects the
pseudo-static and dynamic rotations of a global analysis run with a constant
joint stiffness ``k_0`` by the series-spring factor ``(1 + k_0/K)/(1 + k/K)``.
The riser stiffness ``K`` is taken from a profile pre-run at a 10 deg total
rotation with ``k_0`` (the source workbook pre-runs at 10 deg; its joint
stiffness for that run is not established), or given by the caller; ``K``
depends only weakly on the rotation. The dynamic rotation is solved as a true fixed point.

References: semi-infinite beam under axial tension (beam-column theory, for
example Timoshenko, *Strength of Materials*; edition and section not
established). The series-spring correction is attributed by the source
workbook to a design manual that is not public.
"""

from __future__ import annotations

import math
import sys
import warnings
from dataclasses import dataclass
from typing import Sequence

from digitalmodel.common.validate import finite, positive
from digitalmodel.riser.flex_joint_fatigue import (
    interpolate_clamped,
    rotation_correction_factor,
    stress_joint_taper_limit,
    stress_joint_wall_thickness,
    tensioned_beam_rotational_stiffness,
    tensioned_pipe_step,
    tube_second_moment,
)

__all__ = [
    "StressJointProfile",
    "NonLinearJointResult",
    "march_grid",
    "stress_joint_profile",
    "static_dynamic_joint_rotation",
]

DEFAULT_COUNTS = (80, 121, 104)
_CLOSURE_TOL = 1e-9 * math.pi / 180.0  # 1e-9 deg in rad
# Bisection fallback: the smallest normal double as the absolute tolerance, so
# brentq's relative tolerance (4 eps) governs. Halving a bracket of at most
# pi rad down to that double takes about log2(pi * 2**1022) = 1024 steps, and
# the relative tolerance usually stops it far sooner; 2000 leaves room for
# Brent's interpolation steps.
_FALLBACK_XTOL = sys.float_info.min
_FALLBACK_MAXITER = 2000
_PRE_RUN_ROTATION = 10.0 * math.pi / 180.0


@dataclass(frozen=True)
class StressJointProfile:
    """Result of :func:`stress_joint_profile` (SI units, rad)."""

    stress_joint_stiffness: float  # K_sj = M_0 / phi_0
    far_end_stiffness: float  # K_inf = sqrt(E I(z_N) T)
    joint_rotation: float  # theta_fj = theta - phi_0
    top_rotation: float  # phi_0
    top_moment: float  # M_0
    moment_at_taper_end: float  # M(z = L)
    rotation_at_taper_end: float  # phi(z = L)
    residual: float  # |phi_0 + M_0/k_fj - theta|
    z: tuple[float, ...]
    moment: tuple[float, ...]
    phi: tuple[float, ...]
    shear: tuple[float, ...]  # V = T sin(phi)


@dataclass(frozen=True)
class NonLinearJointResult:
    """Result of :func:`static_dynamic_joint_rotation` (SI units, rad)."""

    riser_stiffness: float  # K from the 10 deg pre-run
    static_stiffness: float  # k_s = k(theta_n)
    static_rotation: float  # theta_s'
    static_moment: float  # k_s theta_s'
    dynamic_rotation: float  # theta_d'
    dynamic_stiffness: float  # k(theta_d')
    dynamic_moment: float  # k(theta_d') theta_d'
    joint_rotation: float  # theta_fj = theta_s' + theta_d'
    joint_moment: float  # M_fj
    secant_stiffness: float  # k_sec = M_fj / theta_fj
    pipe_rotation: float  # M_fj / K
    total_rotation: float  # theta_fj + M_fj / K
    profile: StressJointProfile  # step-5 run with (theta, k_sec)


def march_grid(L1: float, L: float, steps: Sequence[float],
               counts: Sequence[int] = DEFAULT_COUNTS) -> list[float]:
    """Nodes from the joint downward: ``counts[j]`` steps of ``steps[j]``.

    A step that would cross ``L1`` or ``L`` ends exactly on it, and the next
    step starts from there. The default counts give 306 nodes.
    """
    if len(steps) != len(counts):
        raise ValueError("steps and counts must have the same length")
    if any(h <= 0.0 for h in steps) or any(n < 0 for n in counts):
        raise ValueError("steps must be positive and counts non-negative")
    if not 0.0 < L1 < L:
        raise ValueError("require 0 < L1 < L")
    z = [0.0]
    for h, n in zip(steps, counts):
        tol = 1e-9 * h
        for _ in range(n):
            zi = z[-1]
            nxt = zi + h
            for mark in (L1, L):
                if zi < mark - tol and nxt > mark - tol:
                    nxt = mark
                    break
            z.append(nxt)
    return z


def _section_stiffness(z: float, D: float, t: float, t_top: float, L1: float, L: float,
                       k: float, E: float) -> float:
    wall = stress_joint_wall_thickness(z, t_top, t, L1, L, k)
    return E * tube_second_moment(D - 2.0 * t, wall)


def _march(phi_n: float, z: Sequence[float], ei: Sequence[float], T: float, k_inf: float):
    """March from the far end to the top; returns moment and rotation per node."""
    n = len(z)
    m = [0.0] * n
    phi = [0.0] * n
    m[-1] = k_inf * phi_n
    phi[-1] = phi_n
    for i in range(n - 2, -1, -1):
        _, _, m[i], phi[i] = tensioned_pipe_step(m[i + 1], phi[i + 1], z[i + 1] - z[i], T,
                                                 ei[i + 1], ei[i])
    return m, phi


def stress_joint_profile(D: float, t: float, t_top: float, L1: float, L: float, k: float,
                         E: float, T: float, k_fj: float, theta: float,
                         steps: Sequence[float],
                         counts: Sequence[int] = DEFAULT_COUNTS) -> StressJointProfile:
    """Shooting solve for a linear (secant) joint stiffness ``k_fj``.

    ``D`` outer diameter, ``t`` pipe wall (the bore ``D - 2t`` is constant),
    ``t_top`` stress-joint wall over ``L1``, ``L`` stress-joint length,
    ``k`` parabolic taper coefficient (1/m, 0 = linear), ``E`` Young's
    modulus, ``T`` effective tension, ``theta`` total top rotation. A very
    large ``k_fj`` models a stress joint built in at the support.

    Accepted domain: ``D``, ``t``, ``t_top``, ``L1``, ``L``, ``E``, ``T``,
    ``k_fj`` and each step are finite and positive, with ``t < D/2`` and
    ``L1 < L``; ``k`` and ``theta`` are finite. Python and NumPy real scalars
    (including int32) are accepted; booleans, None, NaN, infinities, complex,
    datetime and timedelta values and text raise ``ValueError``.
    """
    try:
        D, t, t_top, L1, L, E, T, k_fj = (
            positive(name, value) for name, value in (
                ("D", D), ("t", t), ("t_top", t_top), ("L1", L1), ("L", L), ("E", E),
                ("T", T), ("k_fj", k_fj)))
        k, theta = finite("k", k), finite("theta", theta)
        steps = [positive("steps", step) for step in steps]
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if t >= D / 2.0:
        raise ValueError("D, t, t_top, E, T and k_fj must be positive, with t < D/2")
    if not abs(k) <= stress_joint_taper_limit(t_top, t, L1, L):
        raise ValueError("k exceeds the monotone stress joint taper limit")
    z = march_grid(L1, L, steps, counts)
    ei = [_section_stiffness(zi, D, t, t_top, L1, L, k, E) for zi in z]
    k_inf = tensioned_beam_rotational_stiffness(ei[-1], T)
    if z[-1] < 2.0 * math.sqrt(ei[-1] / T):
        warnings.warn(f"far end z_N = {z[-1]:.3f} m is under 2 sqrt(EI/T) = "
                      f"{2.0 * math.sqrt(ei[-1] / T):.3f} m; the semi-infinite far-end "
                      "condition is poor", UserWarning, stacklevel=2)

    def residual(phi_n: float) -> float:
        m, phi = _march(phi_n, z, ei, T, k_inf)
        return phi[0] + m[0] / k_fj - theta

    x0, x1 = 1e-3 * theta, 1e-2 * theta
    f0, f1 = residual(x0), residual(x1)
    for _ in range(100):
        if abs(f1) < _CLOSURE_TOL or f1 == f0:
            break
        x0, x1, f0 = x1, x1 - f1 * (x1 - x0) / (f1 - f0), f1
        f1 = residual(x1)
    if not abs(f1) < _CLOSURE_TOL:
        # The physical far-end rotation lies between zero and the imposed rotation.
        # It can be many orders below theta (8.1e-13 rad on a 114 mm pipe at
        # 750 kN), so no absolute tolerance is set: the bracket closes to
        # machine relative precision, about 2 eps |x|, and the closure test
        # below decides.
        from scipy.optimize import brentq

        x1 = brentq(residual, min(0.0, theta), max(0.0, theta), xtol=_FALLBACK_XTOL,
                    maxiter=_FALLBACK_MAXITER)
        f1 = residual(x1)
    if not abs(f1) < _CLOSURE_TOL:
        raise RuntimeError(f"far-end rotation did not converge (residual {f1:.3e} rad)")
    m, phi = _march(x1, z, ei, T, k_inf)
    if theta == 0.0:
        # Propagate the tangent M/phi with sin(phi) linearized at zero.
        # Normalize to unit rotation at each step to avoid a 0/0 secant.
        stiffness = k_inf
        for i in range(len(z) - 2, -1, -1):
            dz = z[i + 1] - z[i]
            ei_m = (ei[i] + ei[i + 1]) / 2
            moment = stiffness + T * dz * (1 + stiffness * dz / (2 * ei_m))
            stiffness = moment / (1 + (stiffness + moment) * dz / (2 * ei_m))
    else:
        stiffness = m[0] / phi[0]
    i_l = z.index(L)
    return StressJointProfile(
        stress_joint_stiffness=stiffness,
        far_end_stiffness=k_inf,
        joint_rotation=theta - phi[0],
        top_rotation=phi[0],
        top_moment=m[0],
        moment_at_taper_end=m[i_l],
        rotation_at_taper_end=phi[i_l],
        residual=abs(f1),
        z=tuple(z),
        moment=tuple(m),
        phi=tuple(phi),
        shear=tuple(T * math.sin(p) for p in phi),
    )


def _table_stiffness(theta: float, rotations: Sequence[float], stiffnesses: Sequence[float]) -> float:
    """Linear interpolation that refuses rotations outside the supplier table."""
    if not rotations[0] <= theta <= rotations[-1]:
        raise ValueError(f"rotation {math.degrees(theta):.6g} deg is outside the joint "
                         f"stiffness table [{math.degrees(rotations[0]):.6g}, "
                         f"{math.degrees(rotations[-1]):.6g}] deg")
    return interpolate_clamped(theta, rotations, stiffnesses)


def static_dynamic_joint_rotation(D: float, t: float, t_top: float, L1: float, L: float,
                                  k: float, E: float, T: float, k_0: float,
                                  theta_s: float, theta_d: float,
                                  rotations: Sequence[float], stiffnesses: Sequence[float],
                                  steps: Sequence[float],
                                  counts: Sequence[int] = DEFAULT_COUNTS,
                                  max_iterations: int = 500,
                                  riser_stiffness: float | None = None,
                                  pre_run_joint_stiffness: float | None = None) -> NonLinearJointResult:
    """Pseudo-static plus dynamic split for a non-linear joint stiffness.

    ``k_0`` is the constant joint stiffness of the global analysis that gave
    the pseudo-static and dynamic rotation amplitudes ``theta_s`` and
    ``theta_d``. ``(rotations, stiffnesses)`` is the joint secant stiffness
    table, ascending in rotation; the interpolation raises ``ValueError``
    outside it. ``K`` comes from a 10 deg pre-run of
    :func:`stress_joint_profile` with joint stiffness
    ``pre_run_joint_stiffness`` (default ``k_0``) unless ``riser_stiffness``
    is given. An explicit ``K`` must be finite and positive and allows a
    pinned reference (``k_0 = 0``). The issue #7829 golden ``K`` (117.414945 and 243.976105
    kNm/deg) is reproduced to 2e-8 with a pre-run joint stiffness of 24 and
    77 kNm/deg; with ``k_0`` it differs by 6e-5. Those two values were found
    by inverting the pre-run; the workbook input that holds them is not
    established.
    """
    if len(rotations) != len(stiffnesses) or len(rotations) < 2:
        raise ValueError("the stiffness table needs at least two matching points")
    if not all(math.isfinite(s) and s > 0 for s in stiffnesses):
        raise ValueError("supplier stiffnesses must be finite and positive")
    if not math.isfinite(k_0) or k_0 < 0:
        raise ValueError("k_0 must be finite and nonnegative")
    if any(b <= a for a, b in zip(rotations, rotations[1:])):
        raise ValueError("table rotations must be strictly ascending")
    geom = dict(D=D, t=t, t_top=t_top, L1=L1, L=L, k=k, E=E, T=T, steps=steps, counts=counts)
    big_k = riser_stiffness
    if big_k is None:
        k_pre = k_0 if pre_run_joint_stiffness is None else pre_run_joint_stiffness
        if not math.isfinite(k_pre) or k_pre <= 0.0:
            raise ValueError("pre_run_joint_stiffness must be positive")
        big_k = stress_joint_profile(**geom, k_fj=k_pre,
                                     theta=_PRE_RUN_ROTATION).stress_joint_stiffness
    elif not math.isfinite(big_k) or big_k <= 0.0:
        raise ValueError("riser_stiffness must be finite and positive")
    k_s = stiffnesses[-1]
    th_s = theta_s * rotation_correction_factor(k_0, big_k, k_s)
    th_d = theta_d
    for _ in range(max_iterations):
        nxt = theta_d * rotation_correction_factor(
            k_0, big_k, _table_stiffness(th_d, rotations, stiffnesses))
        done = abs(nxt - th_d) < _CLOSURE_TOL
        th_d = nxt
        if done:
            break
    else:
        raise RuntimeError("dynamic rotation fixed point did not converge")
    k_d = _table_stiffness(th_d, rotations, stiffnesses)
    m_fj = k_s * th_s + k_d * th_d
    th_fj = th_s + th_d
    # At rest use the supplier's zero-amplitude stiffness.
    k_sec = k_d if th_s == th_d == 0 else m_fj / th_fj
    pipe = m_fj / big_k
    total = th_fj + pipe
    profile = stress_joint_profile(**geom, k_fj=k_sec, theta=total)
    return NonLinearJointResult(
        riser_stiffness=big_k, static_stiffness=k_s, static_rotation=th_s,
        static_moment=k_s * th_s, dynamic_rotation=th_d, dynamic_stiffness=k_d,
        dynamic_moment=k_d * th_d, joint_rotation=th_fj, joint_moment=m_fj,
        secant_stiffness=k_sec, pipe_rotation=pipe, total_rotation=total, profile=profile)
