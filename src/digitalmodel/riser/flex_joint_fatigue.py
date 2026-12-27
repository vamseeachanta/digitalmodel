"""Flexible-joint rotation sharing and fatigue at the top of a catenary riser.

A flexible joint (elastomeric hang-off) at the top of a steel catenary riser
shares an imposed rotation with the riser below it, which bends against its
own tension. These screening relations cover:

* the wall of a tapered stress joint below the hang-off: a constant-thickness
  top length ``L1``, then a parabolic (``k > 0``) or linear (``k = 0``) taper
  to the pipe wall at ``L``;
* the end rotational stiffness of a long tensioned beam, ``K = sqrt(E I T)``
  (semi-infinite beam under axial tension ``T``: the slope decays as
  ``theta_0 exp(-z/l)`` with ``l = sqrt(E I / T)``, so the end moment is
  ``E I theta_0 / l = sqrt(E I T) theta_0``), and the series split
  of a total rotation between the joint (stiffness ``k_fj``) and the riser,
  ``theta_fj = theta / (1 + k_fj / K)``;
* a predictor-corrector march of ``dM/dz = T sin(phi)``, ``dphi/dz = M / (E I)``
  along a pipe of varying section, used to find the moment decay below the
  joint (shooting on the far-end rotation);
* a non-linear (rotation-dependent secant) joint stiffness: rotation ranges
  from an analysis run with a constant stiffness ``k_0`` are corrected by
  ``(1 + k_0/K) / (1 + k(theta)/K)``, iterated, and the moment range is
  ``k(theta) * Delta theta``;
* the nominal stress range ``Delta T / A + Delta M / Z`` and Miner damage on a
  two-slope S-N curve (DNV-RP-C203 (2011) Sec. 2.4), with a stress
  concentration factor, thickness factor and a damage multiplier.

Any consistent units may be used unless stated (angles in radians).
"""

from __future__ import annotations

import bisect
import math
from typing import Sequence

from digitalmodel.fatigue.sn_curve_algebra import segment_cycles

__all__ = [
    "stress_joint_taper_limit",
    "stress_joint_wall_thickness",
    "tube_second_moment",
    "tensioned_beam_rotational_stiffness",
    "joint_rotation_share",
    "tensioned_pipe_step",
    "interpolate_clamped",
    "rotation_correction_factor",
    "corrected_rotation_amplitude",
    "nominal_stress_range",
    "two_slope_damage",
]


def stress_joint_taper_limit(top_thickness: float, pipe_thickness: float,
                             top_length: float, total_length: float) -> float:
    """Largest parabolic coefficient ``k = (t_top - t_pipe) / (L - L1)^2`` that keeps the wall monotonic."""
    if total_length <= top_length:
        raise ValueError("total length must exceed the constant-thickness top length")
    return (top_thickness - pipe_thickness) / (total_length - top_length) ** 2


def stress_joint_wall_thickness(z: float, top_thickness: float, pipe_thickness: float,
                                top_length: float, total_length: float, k: float = 0.0) -> float:
    """Wall thickness at distance ``z`` below the top of a tapered stress joint.

    ``t_top`` for ``z < L1``; for ``L1 <= z < L``
    ``t = k (z - L1)^2 + (t_pipe - t_top - k (L - L1)^2) / (L - L1) (z - L1) + t_top``;
    ``t_pipe`` beyond ``L``. ``k = 0`` gives a linear taper.
    """
    if z < top_length:
        return top_thickness
    if z < total_length:
        span = total_length - top_length
        u = z - top_length
        return k * u**2 + (pipe_thickness - top_thickness - k * span**2) / span * u + top_thickness
    return pipe_thickness


def tube_second_moment(inner_diameter: float, wall_thickness: float) -> float:
    """``I = pi/64 ((d + 2 t)^4 - d^4)`` for a tube given by its bore and wall."""
    return math.pi / 64.0 * ((inner_diameter + 2.0 * wall_thickness) ** 4 - inner_diameter**4)


def tensioned_beam_rotational_stiffness(bending_stiffness: float, tension: float) -> float:
    """End rotational stiffness of a long tensioned beam, ``K = sqrt(E I T)`` [moment per radian]."""
    if bending_stiffness <= 0.0 or tension <= 0.0:
        raise ValueError("bending stiffness and tension must be positive")
    return math.sqrt(bending_stiffness * tension)


def joint_rotation_share(total_rotation: float, joint_stiffness: float, riser_stiffness: float) -> float:
    """Rotation taken by the joint in series with the riser, ``theta / (1 + k_fj / K)``."""
    return total_rotation / (1.0 + joint_stiffness / riser_stiffness)


def tensioned_pipe_step(moment: float, rotation: float, dz: float, tension: float,
                        bending_stiffness_1: float, bending_stiffness_2: float) -> tuple[float, float, float, float]:
    """One predictor-corrector step of ``dM/dz = T sin(phi)``, ``dphi/dz = M / EI``.

    With the mean stiffness ``EI_m = (EI_1 + EI_2) / 2`` over the step:

    * predictor ``M* = M + T sin(phi) dz`` and ``phi* = phi + M / EI_m dz``;
    * corrector ``M' = M + T sin((phi + phi*) / 2) dz`` and
      ``phi' = phi + (M + M') / 2 / EI_m dz``.

    Returns ``(M*, phi*, M', phi')``.
    """
    ei_m = (bending_stiffness_1 + bending_stiffness_2) / 2.0
    m_pred = moment + tension * math.sin(rotation) * dz
    phi_pred = rotation + moment / ei_m * dz
    m_new = moment + tension * math.sin((rotation + phi_pred) / 2.0) * dz
    phi_new = rotation + (moment + m_new) / 2.0 / ei_m * dz
    return m_pred, phi_pred, m_new, phi_new


def interpolate_clamped(x: float, xs: Sequence[float], ys: Sequence[float]) -> float:
    """Linear interpolation in an ascending table, held at the end values outside it."""
    if len(xs) != len(ys) or len(xs) < 2:
        raise ValueError("tables must have the same length (at least 2)")
    if x <= xs[0]:
        return ys[0]
    if x >= xs[-1]:
        return ys[-1]
    i = bisect.bisect_right(xs, x) - 1
    return ys[i] + (ys[i + 1] - ys[i]) * (x - xs[i]) / (xs[i + 1] - xs[i])


def rotation_correction_factor(reference_stiffness: float, riser_stiffness: float, joint_stiffness: float) -> float:
    """``(1 + k_0/K) / (1 + k/K)``: rotation with joint stiffness ``k`` relative to one with ``k_0``."""
    return (1.0 + reference_stiffness / riser_stiffness) / (1.0 + joint_stiffness / riser_stiffness)


def corrected_rotation_amplitude(amplitude: float, reference_stiffness: float, riser_stiffness: float,
                                 rotations: Sequence[float], stiffnesses: Sequence[float],
                                 iterations: int = 4) -> tuple[float, float]:
    """Joint rotation amplitude and secant stiffness for a non-linear joint.

    Starts from ``k(theta_0)`` and repeats ``theta = theta_0 c(k)``,
    ``k = k(theta)`` with :func:`rotation_correction_factor`. Returns
    ``(theta, k(theta))``; the moment amplitude is their product.

    ``iterations`` is the number of passes (default 4, the fixed count of the
    source method); it is not a convergence test, and its accuracy depends on
    the inputs. Tested example only: ``theta_0 = 1`` rad, ``k_0 = 60``,
    ``K = 100`` and the table ``k = 100, 80, 70`` at 0, 1 and 2 rad give a
    fourth pass within 1.3e-5 relative of the fixed point (1.4e-2 after one
    pass). With ``K = 10`` and the same table the fourth pass is 2.18e-4 from
    it. Compare successive results, or raise ``iterations``, for other inputs.
    """
    if iterations < 1:
        raise ValueError("iterations must be at least 1")
    k = interpolate_clamped(amplitude, rotations, stiffnesses)
    c = rotation_correction_factor(reference_stiffness, riser_stiffness, k)
    for _ in range(iterations - 1):
        k = interpolate_clamped(amplitude * c, rotations, stiffnesses)
        c = rotation_correction_factor(reference_stiffness, riser_stiffness, k)
    theta = amplitude * c
    return theta, interpolate_clamped(theta, rotations, stiffnesses)


def nominal_stress_range(tension_range: float, area: float, moment_range: float,
                         section_modulus: float, moment_factor: float = 1.0) -> float:
    """``Delta T / A + f Delta M / Z`` (``f`` scales the moment, e.g. its decay below the joint)."""
    return tension_range / area + moment_factor * moment_range / section_modulus


def two_slope_damage(cycles: float, stress_range: float, log_a1: float, m1: float,
                     log_a2: float, m2: float, knee_stress: float, *, scf: float = 1.0,
                     thickness_factor: float = 1.0, damage_factor: float = 1.0) -> float:
    """Miner damage ``f n / N(S)`` of ``n`` cycles at ``S = scf * k_t * stress_range``.

    ``N = 10^(log a1 - m1 log S)`` above the knee stress, ``10^(log a2 - m2 log S)``
    at or below it. Zero stress gives zero damage.

    Units: ``stress_range`` and ``knee_stress`` must be in the stress unit of
    the S-N intercepts ``log a1`` and ``log a2``. The DNV-RP-C203 curves are
    in MPa, so a stress range from :func:`nominal_stress_range` in Pa must be
    divided by 1e6 first. The knee comparison uses the factored stress ``S``.
    """
    if not math.isfinite(cycles) or cycles < 0:
        raise ValueError("cycles must be finite and nonnegative")
    if stress_range == 0.0:
        return 0.0
    s = stress_range * scf * thickness_factor
    n_allow = segment_cycles(log_a1, m1, s) if s > knee_stress else segment_cycles(log_a2, m2, s)
    return damage_factor * cycles / n_allow
