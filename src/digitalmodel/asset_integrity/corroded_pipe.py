# ABOUTME: Corroded-pipe remaining-strength — ASME B31G, Modified B31G (0.85dL)
# ABOUTME: and RSTRENG effective-area failure-pressure methods (FFS Level 1/2).
"""Corroded-pipeline remaining-strength assessment.

Implements the three classic remaining-strength methods for a blunt metal-loss
defect in a pressurised pipe, all of the common form

    P_f = (2 * S_flow * t / D) * (1 - A/A0) / (1 - (A/A0) / M)

where ``S_flow`` is the flow stress, ``A/A0`` the fractional metal-loss area in
the longitudinal plane and ``M`` the Folias (bulging) factor:

* **Original B31G** — parabolic area ``A/A0 = (2/3)(d/t)``,
  ``S_flow = 1.1*SMYS``, ``M = sqrt(1 + 0.8 z)`` for ``z = L^2/(D t) <= 20``;
  for longer flaws the defect is treated as infinitely long
  (``P_f = 2 S_flow t/D * (1 - d/t)``).
* **Modified B31G (0.85 dL)** — ``A/A0 = 0.85(d/t)``,
  ``S_flow = SMYS + 10 ksi``, two-part ``M``
  (``sqrt(1 + 0.6275 z - 0.003375 z^2)`` for ``z <= 50`` else ``0.032 z + 3.3``).
* **RSTRENG effective-area** — same flow stress and ``M`` as Modified B31G but
  ``A`` is the *measured* metal-loss area from a river-bottom thickness profile;
  the governing (lowest failure pressure) sub-segment of the profile is
  searched and returned.

Formula constants confirmed against ASME B31G-2012 / the ``pipenostics``
reference. Units are US customary: lengths in inches, pressures and stresses in
psi.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from fractions import Fraction
from typing import Optional, Sequence

import numpy as np

from digitalmodel.asset_integrity.applicability import (
    B31G_RELATIVE_DEPTH_FLAG,
    Applicability,
    check_upper_limit,
    merge,
)
from digitalmodel.codes import ASME_B31G
from digitalmodel.materials import legacy_smys_psi_dict
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite_values, non_negative_values, positive

# Flow-stress adder for Modified B31G / RSTRENG: SMYS + 10 ksi (= 68.95 MPa).
_FLOW_ADDER_PSI = 10_000.0
# ---------------------------------------------------------------------------
# Safety factor on the predicted failure pressure (finding #1094-7).
#
# The customary B31G safe pressure is P_safe = P_f / 1.39, and 1.39 is simply
# 1 / 0.72 (rounded as in B31G practice), where 0.72 is the ASME B31.8
# LOCATION-CLASS-1 DESIGN FACTOR for onshore gas transmission pipelines.  It
# is not a B31G-derived margin: it couples the safe pressure to an assumed
# 72 %-of-SMYS design basis.  Pipelines designed to location class 2/3/4
# (F = 0.60 / 0.50 / 0.40) should pass ``safety_factor=1/F`` (see
# :func:`safety_factor_for_location_class`); the class-1 value is kept as the
# default only so every validated golden reproduces unchanged.
# ---------------------------------------------------------------------------
ASME_B318_DESIGN_FACTOR_BY_LOCATION_CLASS = {1: 0.72, 2: 0.60, 3: 0.50, 4: 0.40}
ASME_B318_CLASS1_DESIGN_FACTOR = ASME_B318_DESIGN_FACTOR_BY_LOCATION_CLASS[1]
# 1 / 0.72 = 1.3889, quoted as 1.39 throughout B31G practice.
ASME_B318_CLASS1_SAFETY_FACTOR = 1.39
_SAFETY_FACTOR_BASIS = (
    "1/F with F = 0.72 (ASME B31.8 location-class-1 design factor); "
    "not a DNV or B31G-calibrated margin"
)
# Module default: the ASME B31.8 class-1 value, by name.
_DEFAULT_SAFETY_FACTOR = ASME_B318_CLASS1_SAFETY_FACTOR
# ASME B31G / Modified B31G validity limit on relative defect depth.  The
# methods are calibrated for d/t up to 0.80; deeper defects fall outside the
# qualified range and should be assessed by repair/replace criteria.
_B31G_MAX_DT = 0.80

# API 5L specified minimum yield strength (psi) — grade number is SMYS in ksi.
# Sourced from the canonical grade matrix (issue #1089); the matrix reproduces
# these values exactly via the grade-ksi convention (X52 -> 52,000 psi).
SMYS_PSI = legacy_smys_psi_dict()


@dataclass
class CorrodedPipeResult:
    """Remaining-strength result for a corroded pipe defect."""

    method: str                  # B31G | Modified_B31G | RSTRENG
    failure_pressure_psi: float  # predicted burst pressure of the defect
    intact_pressure_psi: float   # flow-stress pressure of the undamaged pipe
    flow_stress_psi: float
    folias_factor: float
    area_ratio: float            # A/A0 (fraction of wall area lost)
    rsf: float                   # failure_pressure / intact_pressure
    safe_pressure_psi: float     # failure_pressure / safety_factor
    acceptable: Optional[bool] = None   # safe_pressure >= MAOP (if given)
    details: dict = field(default_factory=dict)
    code_reference: str = ""            # governing code, e.g. "ASME B31G (2012)"
    # Validity record (#1094): ok=False with a flag when d/t exceeds 0.80.  The
    # numbers above are still computed; the flag travels next to them.
    applicability: Applicability = field(default_factory=Applicability)


# ---------------------------------------------------------------------------
# Folias bulging factors
# ---------------------------------------------------------------------------
def folias_original(z: float) -> Optional[float]:
    """Original B31G Folias factor; ``None`` signals the infinite-length regime."""
    if not _is_finite_number(z) or z < 0:
        raise ValueError("z must be finite and non-negative.")
    if z <= 20.0:
        return math.sqrt(1.0 + 0.8 * z)
    return None


def folias_modified(z: float) -> float:
    """Modified B31G / RSTRENG two-part Folias factor."""
    if not _is_finite_number(z) or z < 0:
        raise ValueError("z must be finite and non-negative.")
    if z <= 50.0:
        return math.sqrt(1.0 + 0.6275 * z - 0.003375 * z * z)
    return 0.032 * z + 3.3


def _failure_pressure(flow: float, t: float, D: float, ar: float, M: float) -> float:
    """Common B31G failure-pressure form; 0 for a through-wall loss (A/A0 >= 1).

    #6035: with M > 1 the form is 0 at A/A0 = 1 (denominator 1 - 1/M > 0); the
    old 0.999 clamp returned a small positive pressure for a hole.
    """
    if ar >= 1.0 or ar >= M:
        return 0.0
    return (2.0 * flow * t / D) * (1.0 - ar) / (1.0 - ar / M)


def _folias_modified_minus_one(z: float) -> float:
    """``folias_modified(z) - 1`` without cancellation for short windows."""
    if z <= 50.0:
        q = 0.6275 * z - 0.003375 * z * z
        return q / (math.sqrt(1.0 + q) + 1.0)
    return 0.032 * z + 2.3


def _failure_pressure_remaining(flow: float, t: float, D: float, rem: float,
                                M: float, z: float) -> float:
    """:func:`_failure_pressure` written with the remaining fraction ``1 - A/A0``.

    (1 - ar)/(1 - ar/M) = rem M / ((M - 1) + rem).  Used near full loss, where
    forming ``ar`` first and subtracting it from 1 loses the small ``rem``.
    ``M - 1`` is taken from :func:`_folias_modified_minus_one` so that a short
    window (M -> 1) does not lose it either.
    """
    if rem <= 0.0:
        return 0.0
    return (2.0 * flow * t / D) * rem * M / (_folias_modified_minus_one(z) + rem)


def _finalise(method, pf, intact, flow, M, ar, *, maop_psi, safety_factor, details,
              d_over_t=None):
    _validate_demand(maop_psi, safety_factor)
    safe = pf / safety_factor
    applicability = Applicability()
    if d_over_t is not None:
        applicability = check_upper_limit(
            d_over_t, _B31G_MAX_DT, flag=B31G_RELATIVE_DEPTH_FLAG,
            quantity="d/t", method="ASME B31G")
        # legacy keys kept in step with the dataclass record
        details = {**details, **applicability.legacy_details()}
    details = {**details,
               "safety_factor": safety_factor,
               "safety_factor_basis": (
                   _SAFETY_FACTOR_BASIS
                   if safety_factor == ASME_B318_CLASS1_SAFETY_FACTOR
                   else "caller-supplied")}
    # #3279 A41: acceptance is gated by the applicability record.  Outside the
    # qualified range a numeric pass is not established (acceptable=None); a
    # numeric failure is preserved (acceptable=False).
    if maop_psi is None:
        acceptable, status = None, "not_evaluated_no_maop"
    elif not applicability.ok:
        acceptable = False if not within_limit(maop_psi, safe) else None
        status = "not_evaluated_outside_applicability"
    else:
        acceptable = bool(within_limit(maop_psi, safe))
        status = "evaluated"
    details["acceptance_status"] = status
    return CorrodedPipeResult(
        method=method,
        failure_pressure_psi=pf,
        intact_pressure_psi=intact,
        flow_stress_psi=flow,
        folias_factor=M,
        area_ratio=ar,
        rsf=(pf / intact) if intact > 0 else float("nan"),
        safe_pressure_psi=safe,
        acceptable=acceptable,
        details=details,
        code_reference=ASME_B31G.label,
        applicability=applicability,
    )


def safety_factor_for_location_class(location_class: int) -> float:
    """Safety factor ``1/F`` for an ASME B31.8 location class (1-4).

    Class 1 returns the customary 1.39 (1/0.72 as quoted in B31G practice);
    classes 2/3/4 return 1/0.60, 1/0.50, 1/0.40.
    """
    if not _is_finite_number(location_class):
        raise ValueError("location_class must be a number from 1 to 4.")
    if location_class == 1:
        return ASME_B318_CLASS1_SAFETY_FACTOR
    try:
        return 1.0 / ASME_B318_DESIGN_FACTOR_BY_LOCATION_CLASS[location_class]
    except KeyError:
        raise ValueError(
            f"location_class must be 1-4 (ASME B31.8), got {location_class!r}."
        ) from None


# ---------------------------------------------------------------------------
# Methods
# ---------------------------------------------------------------------------
def _capped_flow(flow: float, smys: float, smts_psi: Optional[float]) -> float:
    """Tensile ceiling for B31G flow stress (PRCI PR-244-18702-R01 §4.2.1)."""
    if smts_psi is None:
        return flow
    if not _is_finite_number(smts_psi) or smts_psi < smys:
        raise ValueError("smts_psi must be finite and at least smys_psi")
    return min(flow, smts_psi)


def b31g_original(
    D: float, t: float, d: float, L: float, smys_psi: float,
    *, maop_psi: Optional[float] = None, safety_factor: float = _DEFAULT_SAFETY_FACTOR,
    smts_psi: Optional[float] = None,
) -> CorrodedPipeResult:
    """Original ASME B31G remaining-strength failure pressure.

    Args:
        D: Pipe outside diameter (in). t: nominal wall thickness (in).
        d: maximum defect depth (in). L: axial defect length (in).
        smys_psi: specified minimum yield strength (psi).
        smts_psi: optional specified minimum tensile strength (psi) limiting flow stress.
        maop_psi: maximum allowable operating pressure for an accept/reject flag.
        safety_factor: applied to failure pressure for the safe pressure.

    Accepts finite real numbers (NumPy scalars too) with 0 < 2t < D,
    0 <= d <= t, L >= 0 (L > 0 when d > 0) and smys_psi > 0; NaN, None,
    booleans and text raise ValueError.
    A through-wall defect (d = t) returns a failure pressure of 0.
    """
    D, t, d, L = _validate(D, t, d, L)
    _validate_flaw_length(d, L)
    _validate_strength(smys_psi)
    flow = _capped_flow(1.1 * smys_psi, smys_psi, smts_psi)
    intact = 2.0 * flow * t / D
    z = L * L / (D * t)
    # The pressure jumps at 20. Resolve decimal equality without admitting
    # longer flaws just because their ratios are close to the boundary.
    if math.isclose(z, 20.0, rel_tol=1e-15):
        if Fraction(str(L)) ** 2 == 20 * Fraction(str(D)) * Fraction(str(t)):
            z = 20.0
    M = folias_original(z)
    if M is None:  # infinitely long flaw
        ar = d / t
        pf = 2.0 * flow * t / D * (1.0 - ar)
        M_report, regime = float("inf"), "infinite_length"
    else:
        ar = (2.0 / 3.0) * (d / t)
        pf = _failure_pressure(flow, t, D, ar, M)
        M_report, regime = M, "parabolic"
    if d >= t:  # #6406: a through-wall defect leaks; it has no burst capacity
        pf = 0.0
    return _finalise(
        "B31G", pf, intact, flow, M_report, ar,
        maop_psi=maop_psi, safety_factor=safety_factor,
        details={"z": z, "regime": regime, "d_over_t": d / t},
        d_over_t=d / t,
    )


def modified_b31g(
    D: float, t: float, d: float, L: float, smys_psi: float,
    *, maop_psi: Optional[float] = None, safety_factor: float = _DEFAULT_SAFETY_FACTOR,
    smts_psi: Optional[float] = None,
) -> CorrodedPipeResult:
    """Modified B31G (0.85 dL) remaining-strength failure pressure.

    Same arguments and input domain as :func:`b31g_original`; a through-wall
    defect (d = t) returns a failure pressure of 0.
    """
    D, t, d, L = _validate(D, t, d, L)
    _validate_flaw_length(d, L)
    _validate_strength(smys_psi)
    flow = _capped_flow(smys_psi + _FLOW_ADDER_PSI, smys_psi, smts_psi)
    intact = 2.0 * flow * t / D
    z = L * L / (D * t)
    M = folias_modified(z)
    ar = 0.85 * (d / t)
    # #6406: at d >= t the 0.85 area keeps a ligament that is not there.
    pf = 0.0 if d >= t else _failure_pressure(flow, t, D, ar, M)
    return _finalise(
        "Modified_B31G", pf, intact, flow, M, ar,
        maop_psi=maop_psi, safety_factor=safety_factor,
        details={"z": z, "d_over_t": d / t},
        d_over_t=d / t,
    )


# Above this A/A0 an RSTRENG window is re-integrated from the wall
# ligaments (#6035); below it the cancellation error is negligible.
_NEAR_FULL_LOSS = 0.99


def rstreng_effective_area(
    D: float, t: float, positions_in: Sequence[float], depths_in: Sequence[float],
    smys_psi: float, *, maop_psi: Optional[float] = None,
    safety_factor: float = _DEFAULT_SAFETY_FACTOR,
) -> CorrodedPipeResult:
    """RSTRENG effective-area method from a river-bottom metal-loss profile.

    Measurements must be finite and real. Diameter D and wall thickness t
    (in) satisfy 0 < 2t < D. The two vectors have equal length of at least
    two, with strictly increasing positions_in (in) and metal-loss depths_in
    in [0, t] (in). Yield strength smys_psi and optional pressure maop_psi
    are positive (psi). Omit MAOP for no pressure check. The safety_factor
    is at least one.

    The governing sub-segment (lowest predicted failure pressure) is returned.
    """
    try:
        D, t = _validate_geometry(positive("D", D), positive("t", t))
        smys_psi = positive("smys_psi", smys_psi)
        safety_factor = positive("safety_factor", safety_factor)
        if maop_psi is not None:
            maop_psi = positive("maop_psi", maop_psi)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    _validate_demand(maop_psi, safety_factor)

    # Validate the original dtype before a cast can discard imaginary parts or time units.
    x = finite_values("positions_in", positions_in)
    d = non_negative_values("depths_in", depths_in)
    if x.ndim != 1 or x.shape != d.shape or x.size < 2:
        raise ValueError("positions_in and depths_in must be equal-length vectors (>=2).")
    if np.any(np.diff(x) <= 0):
        raise ValueError("positions_in must be strictly increasing.")
    if np.any(d > t):
        raise ValueError("depths_in must be within [0, t].")

    flow = smys_psi + _FLOW_ADDER_PSI
    intact = 2.0 * flow * t / D
    # Trapezoidal metal-loss and remaining-wall (ligament t - d) areas of each
    # interval.  #6035: window areas are summed from each window's own start,
    # not taken as a prefix difference cum[j] - cum[i], which cancels for a
    # short window after a long profile and can hide a full-depth window.
    dx = np.diff(x)
    seg = dx * 0.5 * (d[:-1] + d[1:])
    lig = t - d                                          # exact for d in [t/2, t]
    lig_seg = dx * 0.5 * (lig[:-1] + lig[1:])

    n = x.size
    worst_pf = math.inf
    worst = None
    for i in range(n - 1):
        A_from_i = np.cumsum(seg[i:])
        R_from_i = np.cumsum(lig_seg[i:])
        for j in range(i + 1, n):
            L = x[j] - x[i]
            if L <= 0:
                continue
            A = A_from_i[j - i - 1]        # effective metal-loss area
            A0 = t * L
            ar = A / A0 if A0 > 0 else 0.0
            z = L * L / (D * t)
            M = folias_modified(z)
            if ar > _NEAR_FULL_LOSS:
                rem = max(float(R_from_i[j - i - 1]), 0.0) / A0  # 1 - A/A0
                ar = 1.0 - rem
                pf = _failure_pressure_remaining(flow, t, D, rem, M, z)
            else:
                pf = _failure_pressure(flow, t, D, ar, M)
            if pf < worst_pf:
                worst_pf = pf
                worst = {"L": float(L), "ar": float(ar), "M": float(M),
                         "i": i, "j": j}
    max_dt = float(np.max(d)) / t
    return _finalise(
        "RSTRENG", worst_pf, intact, flow, worst["M"], worst["ar"],
        maop_psi=maop_psi, safety_factor=safety_factor,
        details={"critical_length_in": worst["L"],
                 "critical_segment": (worst["i"], worst["j"]),
                 "d_over_t": max_dt},
        d_over_t=max_dt,
    )


def allowable_flaw_length_checked(
    D: float, t: float, d: float, smys_psi: float, design_pressure_psi: float,
    *, method: str = "modified", safety_factor: float = _DEFAULT_SAFETY_FACTOR,
    max_length_in: float = 1000.0,
) -> dict:
    """:func:`allowable_flaw_length` with its status and applicability record.

    Returns:
        dict with ``length_in`` (float, or ``None`` when not evaluated),
        ``status`` (``"EVALUATED"`` or ``"NOT_EVALUATED_OUTSIDE_APPLICABILITY"``)
        and ``applicability`` (the merged :class:`Applicability` of every
        evaluated length) -- the cell pattern of
        :func:`~digitalmodel.asset_integrity.ffs_acceptance_curves.pipe_acceptance_curve`
        (#3279 A48).

    Raises:
        ValueError: ``design_pressure_psi`` or ``max_length_in`` is not finite
            and positive, or the geometry/strength inputs are invalid.
    """
    if not _is_finite_number(design_pressure_psi) or design_pressure_psi <= 0:
        raise ValueError(
            f"design_pressure_psi={design_pressure_psi!r} must be finite and > 0; "
            "a missing demand is not a zero demand.")
    if not _is_finite_number(max_length_in) or max_length_in <= 0:
        raise ValueError(f"max_length_in={max_length_in!r} must be finite and > 0.")
    key = method.strip().lower().replace(" ", "_") if isinstance(method, str) else ""
    if key in {"modified", "modified_b31g", "mod", "mod_b31g"}:
        fn = modified_b31g
    elif key in {"original", "b31g", "b31g_original", "original_b31g"}:
        fn = b31g_original
    else:
        raise ValueError("method must identify original or modified B31G.")
    records = []

    def safe(L: float) -> float:
        r = fn(D, t, d, L, smys_psi, safety_factor=safety_factor)
        records.append(r.applicability)
        return r.safe_pressure_psi

    # Zero denotes no admissible positive length if even the intact pipe fails.
    lo, hi = 0.0, max_length_in
    if within_limit(design_pressure_psi, safe(hi)):
        length = max_length_in
    else:
        for _ in range(80):
            mid = 0.5 * (lo + hi)
            if within_limit(design_pressure_psi, safe(mid)):
                lo = mid
            else:
                hi = mid
        length = lo
    applicability = merge(*records)
    if not applicability.ok:
        return {"length_in": None, "status": "NOT_EVALUATED_OUTSIDE_APPLICABILITY",
                "applicability": applicability}
    return {"length_in": length, "status": "EVALUATED",
            "applicability": applicability}


def allowable_flaw_length(
    D: float, t: float, d: float, smys_psi: float, design_pressure_psi: float,
    *, method: str = "modified", safety_factor: float = _DEFAULT_SAFETY_FACTOR,
    max_length_in: float = 1000.0,
) -> Optional[float]:
    """Maximum axial flaw length (in) acceptable at the design pressure.

    Reconstructs the ASME B31G "allowable defect length" relationship by
    bisecting the failure-pressure curve for the chosen method.

    Returns zero when no positive length meets the design pressure.
    Returns ``None`` (not evaluated) when the flaw depth is outside the
    method's applicability range, never an extrapolated positive length; use
    :func:`allowable_flaw_length_checked` for the status and flags
    (#3279 A48). ``design_pressure_psi`` must be finite and positive.
    """
    return allowable_flaw_length_checked(
        D, t, d, smys_psi, design_pressure_psi, method=method,
        safety_factor=safety_factor, max_length_in=max_length_in,
    )["length_in"]


def b31g_original_allowable_length(D: float, t: float, d: float) -> float:
    """Original ASME B31G maximum allowable longitudinal defect length (in).

    The canonical B31G acceptance chart (e.g. ASME B31G-2012 page 26):

        L_allow = 1.12 * B * sqrt(D * t)
        B = sqrt( (dt / (1.1*dt - 0.15))^2 - 1 ),  capped at 4.0,

    where ``dt = d/t``. ``B`` is taken as 4.0 for shallow defects (where the
    bracket is <= 0 or would exceed 4.0). Defects deeper than 80 % of the wall
    are not acceptable (returns 0.0 — repair/replace).

    Unlike :func:`allowable_flaw_length` (a pressure-based Modified-B31G
    inversion), this is the pressure-independent geometric B31G chart and
    reproduces the published ASME table for a given diameter.
    """
    D, t, d, _ = _validate(D, t, d, 0.0)
    dt = d / t
    if not within_limit(dt, _B31G_MAX_DT):
        return 0.0
    denom = 1.1 * dt - 0.15
    if denom <= 0.0:
        B = 4.0
    else:
        bracket = (dt / denom) ** 2 - 1.0
        B = 4.0 if bracket < 0.0 else min(4.0, math.sqrt(bracket))
    return 1.12 * B * math.sqrt(D * t)


# ---------------------------------------------------------------------------
def _is_finite_number(value) -> bool:
    if isinstance(value, np.generic):
        return value.dtype.kind in "iuf" and math.isfinite(value)
    return (not isinstance(value, bool) and isinstance(value, (int, float))
            and math.isfinite(value))


def _validate_strength(smys_psi: float) -> None:
    """#3279 A39: material strength must be finite and positive."""
    if not _is_finite_number(smys_psi) or smys_psi <= 0:
        raise ValueError(f"smys_psi={smys_psi!r} must be finite and > 0.")


def _validate_demand(maop_psi: Optional[float], safety_factor: float) -> None:
    """#3279 A39: safety factor finite and >= 1; MAOP (if given) finite and > 0."""
    if not _is_finite_number(safety_factor) or safety_factor < 1.0:
        raise ValueError(
            f"safety_factor={safety_factor!r} must be finite and >= 1.0.")
    if maop_psi is not None and (not _is_finite_number(maop_psi) or maop_psi <= 0):
        raise ValueError(f"maop_psi={maop_psi!r} must be finite and > 0 when given.")


def _validate_flaw_length(d: float, L: float) -> None:
    """#3279 A40: a nonzero-depth flaw needs a positive measured length."""
    if d > 0 and L <= 0:
        raise ValueError(
            f"defect length L={L} must be > 0 for a nonzero-depth flaw (d={d}); "
            "an unmeasured length is not a no-defect condition.")


def _validate_geometry(D: float, t: float) -> tuple[float, float]:
    """Promote narrow NumPy inputs before forming products such as D * t."""
    if not (_is_finite_number(D) and _is_finite_number(t)):
        raise ValueError(f"Invalid geometry: D={D}, t={t} must be finite.")
    D, t = float(D), float(t)
    if D <= 0 or t <= 0 or 2.0 * t >= D:
        raise ValueError(f"Invalid geometry: D={D}, t={t}.")
    return D, t


def _validate(D: float, t: float, d: float, L: float) -> tuple[float, float, float, float]:
    D, t = _validate_geometry(D, t)
    if not (_is_finite_number(d) and 0.0 <= d <= t):
        raise ValueError(f"defect depth d={d} must be in [0, t={t}].")
    if not _is_finite_number(L) or L < 0:
        raise ValueError(f"defect length L={L} must be >= 0.")
    return D, t, float(d), float(L)
