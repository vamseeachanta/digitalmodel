# ABOUTME: Closed-form algebra on one- and two-slope S-N curves: knee point,
# ABOUTME: stress at a cycle count, design curve from mean, SCF/thickness/life shifts.
"""Algebra on S-N curves of the form ``log10 N = log10 a - m log10(S)``.

General helpers for building and modifying S-N curves given by their
intercepts and slopes (any code: DNV-RP-C203, BS 7608, user curves):

* :func:`two_slope_knee` - intersection of the two segments (N0, S0);
* :func:`segment_stress` / :func:`two_slope_stress` - stress range at a cycle
  count;
* :func:`design_log_a` - design intercept from the mean and the standard
  deviation of log10 N (mean minus ``n`` standard deviations);
* :func:`continuation_log_a` - intercept of a second segment of slope ``m2``
  that continues the first at a given knee cycle count (e.g. ``m + 2`` beyond
  1e7 cycles in BS 7608);
* :func:`shifted_log_a` - intercept after multiplying the stress by a factor
  (SCF, thickness factor, bending stress ratio) and dividing the life by a
  factor (design fatigue factor or knock-down);
* :func:`thickness_factor` and :func:`dnv_t_curve_thickness_exponent`.

Stresses are in MPa and thicknesses in mm. Nothing here changes the curve
tables in :mod:`digitalmodel.fatigue.c203_sn_tables` or
:mod:`digitalmodel.fatigue.sn_library`.
"""

from __future__ import annotations

import math

from digitalmodel.common.validate import finite, non_negative, positive

__all__ = [
    "two_slope_knee",
    "segment_cycles",
    "segment_stress",
    "two_slope_stress",
    "design_log_a",
    "continuation_log_a",
    "shifted_log_a",
    "thickness_factor",
    "dnv_t_curve_thickness_exponent",
    "bending_stress_factor",
]


def two_slope_knee(log_a1: float, m1: float, log_a2: float, m2: float) -> tuple[float, float]:
    """Knee point (N0, S0) where the two segments of an S-N curve meet.

    Equating ``log a1 - m1 log S = log a2 - m2 log S``::

        log S0 = (log a2 - log a1) / (m2 - m1)
        log N0 = (m2 log a1 - m1 log a2) / (m2 - m1)

    Example: DNV-RP-C203 (2011) Table 2-1 curve D in air (log a1 12.164,
    m1 3, log a2 15.606, m2 5) gives S0 = 10^1.721 = 52.60 MPa and
    N0 = 10^7.001 = 1.0023e7 cycles.
    """
    log_a1 = finite("log_a1", log_a1)
    m1 = positive("m1", m1)
    log_a2 = finite("log_a2", log_a2)
    m2 = positive("m2", m2)
    if m1 == m2:
        raise ValueError("a single-slope curve has no knee (m1 == m2)")
    n0 = 10.0 ** ((m2 * log_a1 - m1 * log_a2) / (m2 - m1))
    s0 = 10.0 ** ((log_a2 - log_a1) / (m2 - m1))
    return n0, s0


def segment_cycles(log_a: float, m: float, stress_range: float) -> float:
    """Cycles on one segment, ``N = 10^(log a - m log10 S)``."""
    log_a = finite("log_a", log_a)
    m = positive("m", m)
    stress_range = positive("stress_range", stress_range)
    return 10.0 ** (log_a - m * math.log10(stress_range))


def segment_stress(log_a: float, m: float, cycles: float) -> float:
    """Stress range on one segment at ``cycles``, ``S = 10^((log a - log10 N)/m)``."""
    log_a = finite("log_a", log_a)
    m = positive("m", m)
    cycles = positive("cycles", cycles)
    return 10.0 ** ((log_a - math.log10(cycles)) / m)


def two_slope_stress(
    cycles: float,
    log_a1: float,
    m1: float,
    log_a2: float | None = None,
    m2: float | None = None,
) -> float:
    """Stress range at ``cycles`` on a one- or two-slope curve.

    The first segment holds up to the knee cycle count N0 of
    :func:`two_slope_knee` (inclusive), the second beyond it. With no second
    segment the curve is single slope.
    """
    if (log_a2 is None) != (m2 is None):
        raise ValueError("log_a2 and m2 must be supplied together")
    if log_a2 is None:
        return segment_stress(log_a1, m1, cycles)
    log_a2 = finite("log_a2", log_a2)
    m2 = positive("m2", m2)
    if m2 == m1:
        return segment_stress(log_a1, m1, cycles)
    n0, _ = two_slope_knee(log_a1, m1, log_a2, m2)
    if cycles <= n0:
        return segment_stress(log_a1, m1, cycles)
    return segment_stress(log_a2, m2, cycles)


def design_log_a(log_a_mean: float, sd_log_n: float, n_sd: float = 2.0) -> float:
    """Design intercept ``log a_d = log a_mean - n_sd * SD(log10 N)``.

    Mean minus two standard deviations (``n_sd = 2``) is the basis of the
    BS 7608 and DNV-RP-C203 design curves (about 97.7 % survival).
    """
    log_a_mean = finite("log_a_mean", log_a_mean)
    sd_log_n = non_negative("sd_log_n", sd_log_n)
    n_sd = finite("n_sd", n_sd)
    return log_a_mean - n_sd * sd_log_n


def continuation_log_a(log_a1: float, m1: float, m2: float, knee_cycles: float) -> float:
    """Intercept of a second segment of slope ``m2`` continuing the first at ``knee_cycles``.

    With ``S0`` the first-segment stress at ``knee_cycles``::

        log a2 = log a1 + (m2 - m1) log10(S0)

    Example: BS 7608 class D design curve (log a 12.18, m 3) with ``m + 2``
    beyond 1e7 cycles: S0 = 10^((12.18 - 7)/3) = 53.29 MPa and
    log a2 = 12.18 + 2 * 1.72667 = 15.63333.
    """
    m2 = positive("m2", m2)
    s0 = segment_stress(log_a1, m1, knee_cycles)
    return log_a1 + (m2 - m1) * math.log10(s0)


def shifted_log_a(
    log_a: float, m: float, stress_factor: float = 1.0, life_factor: float = 1.0,
) -> float:
    """Intercept of a segment after scaling stress and life.

    A curve used with nominal stress ``S`` when the governing stress is
    ``f * S`` (SCF, thickness correction, ratio of stresses at two points) and
    the allowable life is divided by ``L`` (design fatigue factor or
    knock-down)::

        log a' = log a - m log10(f) - log10(L)
    """
    log_a = finite("log_a", log_a)
    m = positive("m", m)
    stress_factor = positive("stress_factor", stress_factor)
    life_factor = positive("life_factor", life_factor)
    return log_a - m * math.log10(stress_factor) - math.log10(life_factor)


def thickness_factor(t: float, t_ref: float = 25.0, k: float = 0.25) -> float:
    """Thickness effect on stress, ``max(1, (t/t_ref)^k)`` (DNV-RP-C203 (2011) 2.4.3).

    The same factor as :func:`digitalmodel.fatigue.damage.thickness_correction`
    applied to a unit stress, returned as a float.
    """
    t = positive("t", t)
    t_ref = positive("t_ref", t_ref)
    k = non_negative("k", k)
    ratio = t / t_ref
    return 1.0 if ratio < 1.0 else ratio**k


def dnv_t_curve_thickness_exponent(scf: float) -> float:
    """Thickness exponent of the DNV-RP-C203 (2011) T curve (tubular joints).

    ``k = 0.25`` for ``SCF <= 10`` and ``0.30`` for ``SCF > 10`` (Table 2-1).
    """
    scf = positive("scf", scf)
    return 0.25 if scf <= 10.0 else 0.30


def bending_stress_factor(diameter_at_point: float, reference_outer_diameter: float) -> float:
    """Bending stress at a point relative to the outer fibre of a reference pipe.

    Pipes with the same curvature have bending stress proportional to the
    distance from the axis, so the stress at a fibre of diameter ``d`` is
    ``d / D_ref`` of the stress at the outer fibre of diameter ``D_ref``. For
    the inner wall of one pipe use ``d = D - 2 t`` and ``D_ref = D``.
    """
    diameter_at_point = positive("diameter_at_point", diameter_at_point)
    reference_outer_diameter = positive("reference_outer_diameter", reference_outer_diameter)
    return diameter_at_point / reference_outer_diameter
