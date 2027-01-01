# ABOUTME: Level-2 FAD assessment of crack-like flaws: the repo's single BS 7910
# ABOUTME: Option 1 curve, the API 579 Level 2 (Level 2A) curve, Kr-Lr vs envelope.
"""Crack-like flaw assessment on the Failure Assessment Diagram (#1270).

Activates the fracture tier behind :mod:`level3_escalation`: a surface
(semi-elliptical) flaw in a plate-like section is assessed as a single point
``(Lr, Kr)`` against the BS 7910:2013 **Option 1** failure-assessment curve.
The API 579-1/ASME FFS-1 Part 9 Level 2 curve (the BS 7910 Level 2A generic
curve) is a *different* curve and is provided alongside as
:func:`fad_curve_api579_level2`; the two are not equivalent (at Lr = 1.721
the Level 2 curve gives 0.1756 for any material while Option 1 gives a
material-dependent value around 0.16-0.17).

This module holds the repo's **only** implementation of the Option 1 curve
(#2160): ``asset_integrity/common/fad.py`` and
``asset_integrity/common/BS7910_critical_flaw_limits.py`` delegate to
:func:`fad_curve_option1`.

Pieces, each anchored to its published source:

- **FAD curve** — BS 7910:2013 Clause 7.3.3 Option 1 (equations 26-28):
  ``f(Lr) = (1 + 0.5 Lr^2)^-0.5 * (0.3 + 0.7 exp(-mu Lr^6))`` for Lr <= 1,
  ``f(1) * Lr^((N-1)/(2N))`` for 1 < Lr <= Lr_max, with
  ``mu = min(0.001 E/sigma_y, 0.6)``, ``N = 0.3 (1 - sigma_y/sigma_u)`` and
  cutoff ``Lr_max = (sigma_y + sigma_u) / (2 sigma_y)`` (Clause 7.3.2,
  equation 25).  Pinned to hand-computed closed-form values in ``tests/asset_integrity/
  test_fad_curves.py``; the legacy table builder in
  ``asset_integrity/common/fad.py`` (used in prior class-society-reviewed
  work) now calls this function.
- **API 579 Level 2 curve** — API 579-1/ASME FFS-1 Part 9 Level 2 (2016)
  = BS 7910 Level 2A generic curve = original R6 Option 1 curve:
  ``f(Lr) = (1 - 0.14 Lr^2)(0.3 + 0.7 exp(-0.65 Lr^6))`` with the same
  Lr_max cutoff (open-literature citation on the #2157 plan, PR #2194).
- **Stress intensity** — Newman-Raju (1981) semi-elliptical surface flaw in a
  finite plate under membrane + bending stress (deepest point and surface
  point), the standard engineering K-solution for this geometry.
- **Reference stress** — BS 7910 Annex P flat-plate surface-flaw solution
  (normal bending restraint).
- **Toughness fallback** — BS 7910 Annex J lower-bound Charpy correlation
  for the transition region, for when no fracture-toughness test exists.

Scope (tracer): flat-plate surface flaws under membrane + bending.  A thin
cylinder is assessed on its wall as a plate (supply the membrane/bending
stresses at the flaw); cylinder-specific K-solutions, embedded flaws and the
fatigue-growth clock are follow-ups.  Units: MPa, mm, MPa*sqrt(m).
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Optional

from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v


# ---------------------------------------------------------------------------
# FAD curves — BS 7910:2013 Option 1 (canonical, single implementation) and
# API 579-1 Part 9 Level 2 (BS 7910 Level 2A generic).  Not the same curve.
# ---------------------------------------------------------------------------
def lr_max(sigma_y_mpa: float, sigma_u_mpa: float) -> float:
    """Plastic-collapse cutoff Lr_max = flow/yield (BS 7910 Cl. 7.3.2)."""
    sigma_y_mpa = _v.positive("sigma_y_mpa", sigma_y_mpa)
    sigma_u_mpa = _v.positive("sigma_u_mpa", sigma_u_mpa)
    if sigma_u_mpa < sigma_y_mpa:
        raise ValueError("sigma_u_mpa cannot be below sigma_y_mpa.")
    return (sigma_y_mpa + sigma_u_mpa) / (2.0 * sigma_y_mpa)


def fad_curve_option1(
    lr: float, sigma_y_mpa: float, sigma_u_mpa: float, e_mpa: float = 207_000.0
) -> float:
    """f(Lr) on the BS 7910:2013 Option 1 failure-assessment curve.

    BS 7910:2013+A1:2015 Clause 7.3.3 Option 1 (material-specific through
    ``mu`` and ``N``); see the module docstring for the equation form.  This
    is the repo's one implementation of the curve (#2160); the legacy
    ``common.fad.FAD`` table and ``common.BS7910_critical_flaw_limits``
    delegate here.  Not the API 579 Level 2 curve — that is
    :func:`fad_curve_api579_level2`.

    Returns 0.0 beyond the Lr_max cutoff.  ``e_mpa`` must be in the same
    units as ``sigma_y_mpa`` (only the ratio enters).
    """
    lr = _require_finite(lr, "lr")
    if lr < 0:
        raise ValueError("Lr must be >= 0.")
    cutoff = lr_max(sigma_y_mpa, sigma_u_mpa)
    e_mpa = _v.positive("e_mpa", e_mpa)
    if lr > cutoff:
        return 0.0
    mu = min(0.001 * e_mpa / sigma_y_mpa, 0.6)
    if lr <= 1.0:
        return (1.0 + 0.5 * lr**2) ** -0.5 * (0.3 + 0.7 * math.exp(-mu * lr**6))
    f1 = (1.5) ** -0.5 * (0.3 + 0.7 * math.exp(-mu))
    n_exp = 0.3 * (1.0 - sigma_y_mpa / sigma_u_mpa)
    return f1 * lr ** ((n_exp - 1.0) / (2.0 * n_exp))


def fad_curve_api579_level2(
    lr: float, sigma_y_mpa: float, sigma_u_mpa: float
) -> float:
    """f(Lr) on the API 579-1/ASME FFS-1 Part 9 Level 2 failure-assessment curve.

    ``f(Lr) = (1 - 0.14 Lr^2) (0.3 + 0.7 exp(-0.65 Lr^6))`` for
    ``0 <= Lr <= Lr_max``; 0.0 beyond the same plastic-collapse cutoff as
    :func:`fad_curve_option1`, ``Lr_max = (sigma_y + sigma_u) / (2 sigma_y)``.

    Source: API 579-1/ASME FFS-1 Part 9 Level 2 (2016) = BS 7910 Level 2A
    generic curve; also the original R6 Option 1 curve; see open-literature
    citation on #2157 plan (PR #2194).  The curve itself is
    material-independent (only the cutoff depends on sigma_y, sigma_u); it is
    NOT the BS 7910:2013 Option 1 curve.
    """
    lr = _require_finite(lr, "lr")
    if lr < 0:
        raise ValueError("Lr must be >= 0.")
    if lr > lr_max(sigma_y_mpa, sigma_u_mpa):
        return 0.0
    return (1.0 - 0.14 * lr**2) * (0.3 + 0.7 * math.exp(-0.65 * lr**6))


# ---------------------------------------------------------------------------
# Newman-Raju (1981) surface flaw K — membrane + bending, finite plate
# ---------------------------------------------------------------------------
def _plate_inputs(a_mm, c_mm, t_mm, sigma_m_mpa, sigma_b_mpa):
    a = _require_positive(a_mm, "a_mm")
    c = _require_positive(c_mm, "c_mm")
    t = _require_positive(t_mm, "t_mm")
    if a >= t:
        raise ValueError("require 0 < a < t.")
    return (a, c, t, _require_finite(sigma_m_mpa, "sigma_m_mpa"),
            _require_finite(sigma_b_mpa, "sigma_b_mpa"))


def newman_raju_k(
    a_mm: float,
    c_mm: float,
    t_mm: float,
    sigma_m_mpa: float,
    sigma_b_mpa: float = 0.0,
    *,
    width_mm: float = 1.0e6,
    phi_deg: float = 90.0,
) -> float:
    """K (MPa*sqrt(m)) for a semi-elliptical surface flaw in a plate.

    Newman & Raju (1981) empirical solution, tension (membrane) + bending.
    ``phi_deg`` = 90 is the deepest point; 0 is the surface point.
    Validity (Newman & Raju 1981): 0 < a/c <= 1.0 (a <= c form), a/t < 1.0,
    c/width < 0.5.

    Args:
        a_mm: flaw depth. c_mm: flaw HALF-length. t_mm: wall thickness.
        sigma_m_mpa: membrane stress. sigma_b_mpa: outer-fibre bending stress.
        width_mm: plate half-width b (finite-width correction; default ~inf).
        phi_deg: parametric angle around the crack front.
    """
    a_mm, c_mm, t_mm, sigma_m_mpa, sigma_b_mpa = _plate_inputs(
        a_mm, c_mm, t_mm, sigma_m_mpa, sigma_b_mpa)
    width_mm = _require_positive(width_mm, "width_mm")
    phi_deg = _require_finite(phi_deg, "phi_deg")
    if not 0 <= phi_deg <= 180:
        raise ValueError("phi_deg must lie on the surface half-ellipse [0, 180].")
    if a_mm / c_mm > 1.0 + 1e-9:
        raise ValueError("this form requires a/c <= 1 (a <= c).")
    if c_mm / width_mm >= 0.5:
        raise ValueError("Newman-Raju validity: c/b < 0.5.")

    aoc = a_mm / c_mm
    aot = a_mm / t_mm
    phi = math.radians(phi_deg)

    q = 1.0 + 1.464 * aoc**1.65
    m1 = 1.13 - 0.09 * aoc
    m2 = -0.54 + 0.89 / (0.2 + aoc)
    m3 = 0.5 - 1.0 / (0.65 + aoc) + 14.0 * (1.0 - aoc) ** 24
    g = 1.0 + (0.1 + 0.35 * aot**2) * (1.0 - math.sin(phi)) ** 2
    f_phi = (aoc**2 * math.cos(phi) ** 2 + math.sin(phi) ** 2) ** 0.25
    fw = math.sqrt(
        1.0 / math.cos(math.pi * c_mm / (2.0 * width_mm) * math.sqrt(aot))
    )
    f_factor = (m1 + m2 * aot**2 + m3 * aot**4) * g * f_phi * fw

    # bending multiplier H
    p_exp = 0.2 + aoc + 0.6 * aot
    h1 = 1.0 - 0.34 * aot - 0.11 * aoc * aot
    g1 = -1.22 - 0.12 * aoc
    g2 = 0.55 - 1.05 * aoc**0.75 + 0.47 * aoc**1.5
    h2 = 1.0 + g1 * aot + g2 * aot**2
    h = h1 + (h2 - h1) * math.sin(phi) ** p_exp

    a_m = a_mm / 1000.0  # -> metres for MPa*sqrt(m)
    return (sigma_m_mpa + h * sigma_b_mpa) * f_factor * math.sqrt(
        math.pi * a_m / q
    )


# ---------------------------------------------------------------------------
# Reference stress — BS 7910 Annex P, flat plate surface flaw
# ---------------------------------------------------------------------------
def reference_stress_surface_flaw(
    a_mm: float,
    c_mm: float,
    t_mm: float,
    sigma_m_mpa: float,
    sigma_b_mpa: float = 0.0,
) -> float:
    """Reference stress (MPa), BS 7910 Annex P flat-plate surface flaw.

    sigma_ref = [Pb + sqrt(Pb^2 + 9 Pm^2 (1-alpha)^2)] / [3 (1-alpha)^2],
    alpha'' = (a/t) / (1 + t/c)  (wide-plate form).
    Pb = 0 reduces to the net-section membrane amplification Pm / (1-alpha).
    """
    a_mm, c_mm, t_mm, sigma_m_mpa, sigma_b_mpa = _plate_inputs(
        a_mm, c_mm, t_mm, sigma_m_mpa, sigma_b_mpa)
    # This branch assumes opening bending. Reverse pure bending would
    # cancel Pb against sqrt(Pb**2) and erase the entire collapse load.
    if sigma_b_mpa < 0:
        raise ValueError("sigma_b_mpa must be nonnegative for this reference stress.")
    alpha = (a_mm / t_mm) / (1.0 + t_mm / c_mm)
    one_minus = 1.0 - alpha
    return (
        sigma_b_mpa
        + math.sqrt(sigma_b_mpa**2 + 9.0 * sigma_m_mpa**2 * one_minus**2)
    ) / (3.0 * one_minus**2)


# ---------------------------------------------------------------------------
# Toughness fallback — BS 7910 Annex J Charpy correlation
# ---------------------------------------------------------------------------
def kmat_from_charpy(
    cvn_joules: float, thickness_mm: float = 25.0
) -> float:
    """Lower-bound K_mat (MPa*sqrt(m)) from Charpy energy, BS 7910 Annex J.

    K_mat = (12 sqrt(CVN) - 20) (25/B)^0.25 + 20 — the transition-region
    lower-bound correlation.  Use measured toughness whenever available.
    """
    cvn_joules = _require_positive(cvn_joules, "cvn_joules")
    thickness_mm = _require_positive(thickness_mm, "thickness_mm")
    k_mat = (12.0 * math.sqrt(cvn_joules) - 20.0) * (
        25.0 / thickness_mm
    ) ** 0.25 + 20.0
    return _require_positive(k_mat, "k_mat (Annex J correlation)")


# ---------------------------------------------------------------------------
# Level-2 FAD assessment
# ---------------------------------------------------------------------------
@dataclass
class CrackFlawAssessment:
    """One crack-like flaw assessed on the Option-1 FAD."""

    a_mm: float
    c_mm: float
    t_mm: float
    kr: float
    lr: float
    f_lr: float
    lr_max: float
    acceptable: bool
    margin: float          # f(Lr)/Kr along the load line (>1 = inside)
    k_applied: float       # MPa*sqrt(m)
    k_mat: float           # MPa*sqrt(m)
    sigma_ref_mpa: float
    notes: list = field(default_factory=list)


def assess_crack_like_flaw(
    *,
    a_mm: float,
    c_mm: float,
    t_mm: float,
    sigma_m_mpa: float,
    sigma_b_mpa: float = 0.0,
    sigma_y_mpa: float,
    sigma_u_mpa: float,
    k_mat: Optional[float] = None,
    cvn_joules: Optional[float] = None,
    e_mpa: float = 207_000.0,
    width_mm: float = 1.0e6,
) -> CrackFlawAssessment:
    """Assess a surface flaw at both crack-front points on the Option-1 FAD.

    Toughness: pass measured ``k_mat`` (MPa*sqrt(m)), or ``cvn_joules`` for
    the Annex J lower-bound fallback.  The governing (max) K of the deepest
    and surface points is used.

    Raises ``ValueError`` before the FAD is evaluated when toughness, yield,
    tensile strength (must exceed yield), modulus, width or the flaw
    dimensions are not finite and positive, a stress is non-finite, bending
    is negative, or the governing K is not positive (unsupported load signs)
    (#3279 A26).
    """
    for name, value in (("a_mm", a_mm), ("c_mm", c_mm), ("t_mm", t_mm),
                        ("sigma_y_mpa", sigma_y_mpa), ("sigma_u_mpa", sigma_u_mpa),
                        ("e_mpa", e_mpa), ("width_mm", width_mm)):
        _require_positive(value, name)
    for name, value in (("sigma_m_mpa", sigma_m_mpa), ("sigma_b_mpa", sigma_b_mpa)):
        _require_finite(value, name)
    if sigma_u_mpa <= sigma_y_mpa:
        raise ValueError("sigma_u_mpa must exceed sigma_y_mpa for the Option-1 curve.")
    if k_mat is not None:
        _require_positive(k_mat, "k_mat")
    notes: list = []
    if k_mat is None:
        if cvn_joules is None:
            raise ValueError("supply k_mat or cvn_joules.")
        _require_positive(cvn_joules, "cvn_joules")
        k_mat = kmat_from_charpy(cvn_joules, thickness_mm=t_mm)
        notes.append(
            f"K_mat={k_mat:.1f} MPa*sqrt(m) from CVN={cvn_joules:.0f} J "
            "(BS 7910 Annex J lower bound)."
        )

    k_deep = newman_raju_k(a_mm, c_mm, t_mm, sigma_m_mpa, sigma_b_mpa,
                           width_mm=width_mm, phi_deg=90.0)
    k_surf = newman_raju_k(a_mm, c_mm, t_mm, sigma_m_mpa, sigma_b_mpa,
                           width_mm=width_mm, phi_deg=0.0)
    k_applied = max(k_deep, k_surf)
    if not math.isfinite(k_applied) or k_applied <= 0.0:
        raise _NonPositiveK(
            "The governing stress intensity is not positive; compressive or "
            "unsupported load signs are outside this FAD assessment."
        )
    if k_surf > k_deep:
        notes.append("surface point governs (shallow/long flaw regime).")

    sigma_ref = reference_stress_surface_flaw(
        a_mm, c_mm, t_mm, sigma_m_mpa, sigma_b_mpa)
    lr = sigma_ref / sigma_y_mpa
    kr = k_applied / k_mat
    cutoff = lr_max(sigma_y_mpa, sigma_u_mpa)
    # The curve drops to zero beyond the cutoff; rounding must not push Lr over it.
    at_cutoff = within_limit(lr, cutoff)
    f_lr = fad_curve_option1(min(lr, cutoff) if at_cutoff else lr,
                             sigma_y_mpa, sigma_u_mpa, e_mpa)
    acceptable = at_cutoff and within_limit(kr, f_lr)
    margin = f_lr / kr  # kr > 0 is guaranteed by the checks above
    if not at_cutoff:
        notes.append(f"Lr={lr:.3f} beyond cutoff Lr_max={cutoff:.3f} "
                     "(plastic collapse governs).")
        margin = 0.0

    return CrackFlawAssessment(
        a_mm=a_mm, c_mm=c_mm, t_mm=t_mm,
        kr=kr, lr=lr, f_lr=f_lr, lr_max=cutoff,
        acceptable=acceptable, margin=margin,
        k_applied=k_applied, k_mat=k_mat, sigma_ref_mpa=sigma_ref,
        notes=notes,
    )


def inside_fad(result: CrackFlawAssessment) -> bool:
    """Plain comparison for flaw-size searches.

    A search that bisects on the verdict would return a size 1e-9 relative beyond
    the curve; ``result.acceptable`` is the verdict of a single flaw.
    """
    _v.non_negative("result.lr", result.lr)
    _v.non_negative("result.kr", result.kr)
    _v.positive("result.lr_max", result.lr_max)
    _v.non_negative("result.f_lr", result.f_lr)
    return result.lr <= result.lr_max and result.kr <= result.f_lr


def critical_flaw_depth_mm(
    *,
    length_mm: float,
    t_mm: float,
    sigma_m_mpa: float,
    sigma_b_mpa: float = 0.0,
    sigma_y_mpa: float,
    sigma_u_mpa: float,
    k_mat: Optional[float] = None,
    cvn_joules: Optional[float] = None,
    e_mpa: float = 207_000.0,
    max_depth_fraction: float = 0.85,
    tol_mm: float = 0.01,
) -> float:
    """Deepest acceptable depth for a surface flaw of the given total length.

    Test the inclusive Newman-Raju cap, then search deeper intervals first.
    Return a tested depth inside the FAD within ``tol_mm`` of the upper
    boundary (or at float resolution), or zero if none is resolved. A
    nonpositive K excludes that depth. Loads with no opening raise ValueError.

    Inputs are finite real scalars. Length, thickness, tolerance, modulus
    and strengths are positive, with ultimate above yield. Total length must
    be below the default plate half-width. Membrane stress is signed,
    bending nonnegative and the depth fraction strictly between zero and one.
    Supply positive measured toughness or positive Charpy energy giving
    positive toughness. None denotes an omitted alternative only. Measured
    toughness takes precedence. Boolean, masked, nonfinite, complex, text
    and date/time values raise ValueError.
    """
    try:
        length_mm = _v.positive("length_mm", length_mm)
        t_mm = _v.positive("t_mm", t_mm)
        tol_mm = _v.positive("tol_mm", tol_mm)
        sigma_m_mpa = _v.finite("sigma_m_mpa", sigma_m_mpa)
        sigma_b_mpa = _v.non_negative("sigma_b_mpa", sigma_b_mpa)
        sigma_y_mpa = _v.positive("sigma_y_mpa", sigma_y_mpa)
        sigma_u_mpa = _v.positive("sigma_u_mpa", sigma_u_mpa)
        e_mpa = _v.positive("e_mpa", e_mpa)
        if k_mat is not None:
            k_mat = _v.positive("k_mat", k_mat)
        if cvn_joules is not None:
            cvn_joules = _v.positive("cvn_joules", cvn_joules)
        max_depth_fraction = _v.in_range("max_depth_fraction", max_depth_fraction,
                                         0.0, 1.0, low_inclusive=False,
                                         high_inclusive=False)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    c_mm = length_mm / 2.0
    cap = min(max_depth_fraction * t_mm, c_mm)  # a <= c validity

    def trial(a: float) -> Optional[CrackFlawAssessment]:
        try:
            return assess_crack_like_flaw(
                a_mm=a, c_mm=c_mm, t_mm=t_mm, sigma_m_mpa=sigma_m_mpa,
                sigma_b_mpa=sigma_b_mpa, sigma_y_mpa=sigma_y_mpa,
                sigma_u_mpa=sigma_u_mpa, k_mat=k_mat,
                cvn_joules=cvn_joules, e_mpa=e_mpa,
            )
        except _NonPositiveK:
            if sigma_m_mpa + sigma_b_mpa <= 0:
                raise  # Neither front point opens even at vanishing depth.
            return None

    upper = trial(cap)
    if upper is not None and inside_fad(upper):
        return cap

    # Kr can fall back inside the FAD. Keep both halves until a bound
    # excludes one, visiting the deeper half first. Zero is a sentinel.
    pending = [(0.0, cap, None, upper)]
    while pending:
        lo, hi, left, right = pending.pop()
        # For x=a/c, y=a/t in (0,1], Kr/a**6 decreases wherever K>0.
        # In Newman-Raju, H1 and H2 decrease and Q increases. For the
        # positive factor M=m1+m2*y²+m3*y⁴, a*M'-4*M <= -4*1.13+3*.09
        # + x/(.65+x)² < 0. Each of g, f_phi, fw and sqrt(a) grows at
        # most as sqrt(a) (a*fw'/fw = z*tan(z)/4, z < pi/4).
        # Thus the right endpoint bounds Kr below throughout the interval,
        # while increasing reference stress bounds FAD height above at lo.
        if (left is not None and right is not None
                and right.kr * (lo / hi) ** 6 > left.f_lr):
            continue
        # A small interval with two rejected ends may still contain a
        # passing depth. Stop only on a tested lower bound or adjacent floats.
        mid = 0.5 * (lo + hi)
        adjacent = mid == lo or mid == hi
        if hi - lo <= tol_mm or adjacent:
            if left is None or inside_fad(left):
                return lo
            if adjacent:
                continue

        point = trial(mid)
        pending.append((lo, mid, left, point))
        # Closure and plastic collapse, unlike fracture rejection, persist
        # at all greater depths.
        if point is not None and point.lr <= point.lr_max:
            pending.append((mid, hi, point, right))
    return 0.0


class _NonPositiveK(ValueError):
    """The governing stress intensity is not positive at the trial depth."""


def _require_finite(value, name: str) -> float:
    # digitalmodel.common.validate refuses bool, NumPy bool, None, text,
    # complex, datetime and timedelta; this module reports them as ValueError.
    try:
        return _v.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _require_positive(value, name: str) -> float:
    try:
        return _v.positive(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
