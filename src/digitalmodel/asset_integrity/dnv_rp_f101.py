# ABOUTME: DNV-RP-F101 corroded-pipeline remaining-strength for a single
# ABOUTME: longitudinal metal-loss defect (allowable-stress + PSF) and interacting defects.
"""DNV-RP-F101 corroded-pipeline burst-capacity assessment.

Implements DNV-RP-F101 (Recommended Practice, Corroded Pipelines) for a single
longitudinal corrosion defect under internal pressure, plus the standard's
defect-interaction rule for colonies of defects.

Two formats are provided:

* **Allowable-stress design (Part B / "Calibrated Safety Factor" simplified
  form)** — the capacity (burst) pressure of a single defect:

      P_cap = (2 * t * f_u / (D - t)) * (1 - (d/t)) / (1 - (d/t) / Q)
      Q     = sqrt(1 + 0.31 * (L / sqrt(D * t))**2)

  where ``f_u`` is the ultimate tensile strength (SMTS), ``d`` the defect depth,
  ``t`` the wall thickness, ``L`` the axial defect length and ``D`` the outside
  diameter.  ``Q`` is the DNV length-correction (bulging) factor.  The allowable
  operating pressure applies a usage factor ``F``:

      P_allow = F * P_cap

* **Partial-safety-factor design (Part A / LRFD)** — the same geometry with
  DNV partial safety factors and a measurement-tolerance allowance on the
  relative depth:

      (d/t)*  = (d/t) + epsilon_d * StD
      P_corr  = gamma_m * (2 t f_u / (D - t))
                * (1 - gamma_d*(d/t)*) / (1 - gamma_d*(d/t)*/Q)

  with ``gamma_m`` the partial safety factor on the model/capacity,
  ``gamma_d`` the factor on the corrected defect depth, ``epsilon_d`` the depth
  factor on the measurement standard deviation and ``StD`` the relative-depth
  measurement standard deviation (fraction of ``t``).  ``gamma_m``, ``gamma_d``
  and ``epsilon_d`` are selected from the DNV-RP-F101 Part-A tables by
  **edition**, **safety class** and the **sizing-accuracy band**
  ``StD[d/t]`` (see
  :func:`gamma_m_factor`, :func:`gamma_d_factor`, :func:`epsilon_d_fractile`);
  any factor may still be overridden explicitly.

Interacting-defect colonies (:func:`dnv_f101_interacting`) follow DNV-RP-F101
Sec. 3.8.2: for a run of adjacent interacting defects the combined defect takes
the total length ``L_comb`` (defect lengths + interior spacings) and an
**area-averaged combined depth** ``d_comb = sum(d_i l_i)/L_comb`` — total
metal-loss area over the total combined length (gaps included), not the maximum
depth — and is then assessed as a single defect.

Units are US customary throughout: lengths in inches, stresses and pressures in
psi.  All formula constants follow DNV-RP-F101 (2015/2017) Sections 2 (PSF) and
3 (allowable-stress).  The default factors below are documented at their point
of use; callers may override every factor.

.. note::
   Part B safe working pressure uses total usage factor F = F1 x F2,
   with modelling factor F1 = 0.9 and operational factor F2 based on the
   original design factor (DNV-RP-F101, October 2010, Sec. 8.2).  With no usage
   input, F2 defaults to the design factor 0.72 that Appendix B Example 6
   assumes, so the default total F is 0.648 (#5154; it was 0.72 before, which
   left out F1).  The deprecated ``usage_factor`` alias still means total F.
   Part A is the separate PSF format (:func:`dnv_f101_psf`).
"""

from __future__ import annotations

import math
import warnings
from dataclasses import dataclass, field
from typing import List, Optional, Sequence, Tuple

import numpy as np

from digitalmodel.asset_integrity.applicability import (
    DNV_F101_GRADE_FLAG,
    DNV_F101_RELATIVE_DEPTH_FLAG,
    DNV_F101_SIZING_STD_FLAG,
    Applicability,
    check_upper_limit,
    flagged,
    merge,
)
from digitalmodel.asset_integrity.corroded_pipe import (
    ASME_B318_CLASS1_DESIGN_FACTOR,
)
from digitalmodel.codes import DNV_RP_F101
from digitalmodel.materials import legacy_smts_psi_dict
from digitalmodel.common import validate as _v

# ---------------------------------------------------------------------------
# Material — API 5L specified minimum TENSILE strength (SMTS), psi.
# DNV-RP-F101 capacity uses f_u = SMTS (not SMYS).  Values are the API 5L /
# ISO 3183 PSL2 minimum UTS for each grade (rounded from MPa): X52 = 460 MPa,
# X60 = 520 MPa, X65 = 535 MPa, X70 = 570 MPa, X80 = 625 MPa.
# Sourced from the canonical grade matrix (issue #1089), which reproduces these
# psi values exactly (PSL2 SMTS MPa -> psi, rounded to the nearest 100 psi).
# ---------------------------------------------------------------------------
SMTS_PSI = legacy_smts_psi_dict()

# Part B total usage factor, DNV-RP-F101 (October 2010) Sec. 8.2: F = F1 F2.
# F1 = 0.9 is the modelling factor.  F2 is the operational usage factor,
# "normally taken as equal to the Design Factor".  With no usage input the
# function takes F2 = 0.72, the design factor assumed in Appendix B Example 6
# (B.1.1); the value is bound to the ASME B31.8 class 1 design factor constant.
PART_B_MODELLING_FACTOR = 0.9

# DNV-RP-F101 (October 2010) Sec. 1.8 excludes line pipe grades above X80. The
# SMTS of X80 is 625 MPa = 90 649 psi (API 5L PSL2); X90 starts at 695 MPa.
MAX_SMTS_PSI = 90_650.0
# Sec. 2.6: the tensile strength is reduced for temperature above 50 degC. The
# reduction depends on the material, so the caller supplies it.
DERATING_START_C = 50.0
PART_B_DEFAULT_OPERATIONAL_FACTOR = ASME_B318_CLASS1_DESIGN_FACTOR  # 0.72
PART_B_BASIS = "DNV-RP-F101 (October 2010) Sec. 8.2: F = F1 F2, F1 = 0.9"

# Editions of the Part A factor tables below.  The October 2010 tables were read
# in the published text.  The January 2015 text is not held, so its values are
# unchecked: they give a pressure but no acceptance (#5204).
PSF_TABLE_EDITIONS = {
    "2010": "DNV-RP-F101 (October 2010) Tables 3-2 and 3-8",
    "2015": (
        "DNV-RP-F101 (January 2015) Tables 3-2 and 3-8, as transcribed in this "
        "module; not checked against a held copy of that edition"
    ),
}
_CHECKED_EDITIONS = frozenset({"2010"})

DNV_F101_FACTORED_DEPTH_FLAG = "DNV_F101_FACTORED_DEPTH_GE_1"
"""Part A PSF: gamma_d*(d/t)* >= 1, no pressure capacity (allowable 0)."""

FACTORED_DEPTH_LIMIT_TOL = 1e-9
"""Absolute tolerance on gamma_d*(d/t)* at the limit of 1 (#5749 round 3).

A decimal adjusted depth of exactly 1 can evaluate to 0.9999999999999999
(e.g. 0.3/0.4 + 2*0.125).  A factored depth within this tolerance of 1 is
treated as at the limit, so the boundary decision falls on the side of no
capacity.
"""


def factored_depth_at_limit(factored_depth: float) -> bool:
    """True when gamma_d*(d/t)* is at or above 1, within FACTORED_DEPTH_LIMIT_TOL.

    The single boundary decision for DNV-RP-F101 Part A: ``dnv_f101_psf`` and
    ``dnv_f101_combined_loading`` both use it.  At the limit the allowable
    pressure is zero, the depth flag is set and acceptance is False.
    """
    if not _is_finite_number(factored_depth) or factored_depth < 0:
        raise ValueError("factored_depth must be finite and nonnegative")
    return factored_depth >= 1.0 - FACTORED_DEPTH_LIMIT_TOL

# ---------------------------------------------------------------------------
# DNV-RP-F101 Part-A partial-safety-factor (LRFD) tables.
#
# The Part-A factored capacity for a single longitudinal defect is
#
#     (d/t)*  = (d/t) + epsilon_d * StD[d/t]
#     P_corr  = gamma_m * (2 t f_u/(D-t)) * (1 - gamma_d (d/t)*)
#                                          / (1 - gamma_d (d/t)*/Q)
#
# with the factors selected by SAFETY CLASS and by the relative measurement
# accuracy band StD[d/t] (the sizing standard deviation as a fraction of t).
#
# gamma_m (model factor) is Table 3-2, by safety class and by whether the
# inspection sizes depth RELATIVE to t (e.g. MFL) or ABSOLUTE (e.g. UT).  The two
# editions have different class names and values, so neither is a default.
# ---------------------------------------------------------------------------
_GAMMA_M_TABLES = {
    # edition: {safety_class: {sizing_method: gamma_m}}
    "2010": {
        "low": {"relative": 0.79, "absolute": 0.82},
        "normal": {"relative": 0.74, "absolute": 0.77},
        "high": {"relative": 0.70, "absolute": 0.72},
    },
    "2015": {
        "low": {"relative": 0.90, "absolute": 0.94},
        "medium": {"relative": 0.85, "absolute": 0.88},
        "high": {"relative": 0.80, "absolute": 0.82},
        "very high": {"relative": 0.76, "absolute": 0.77},
    },
}


def _normalise_edition(edition: Optional[str]) -> str:
    key = str(edition).strip()
    if key not in _GAMMA_M_TABLES:
        raise ValueError(
            f"edition {edition!r} must be '2010' or '2015': the DNV-RP-F101 factor "
            "tables differ by edition and none is assumed. Or pass gamma_m, "
            "gamma_d and epsilon_d."
        )
    return key


def _normalise_safety_class(safety_class: Optional[str], edition: str) -> str:
    classes = _GAMMA_M_TABLES[edition]
    sc = " ".join(str(safety_class).lower().replace("_", " ").split())
    if sc not in classes:
        raise ValueError(
            f"safety_class {safety_class!r} must be one of {' / '.join(classes)} "
            f"for the {edition} edition; none is assumed."
        )
    return sc


# The Part-A gamma_d / epsilon_d tables are calibrated over StD[d/t] in [0, 0.16].
_DNV_F101_MAX_STD = 0.16

# DNV-RP-F101 validity limit on relative defect depth.  The capacity equation is
# calibrated for d/t up to 0.85; deeper defects are outside the qualified range
# and should be assessed by repair/replace criteria rather than extrapolated.
_DNV_F101_MAX_DT = 0.85


def gamma_m_factor(
    safety_class: str, measurement_method: str, *, edition: str
) -> float:
    """DNV-RP-F101 Table 3-2 model partial safety factor ``gamma_m``.

    ``edition`` is ``"2010"`` (classes low / normal / high) or ``"2015"`` (low /
    medium / high / very high, not checked against a held copy).
    ``measurement_method`` is ``relative`` (depth sized as a fraction of t, e.g.
    MFL) or ``absolute`` (e.g. UT).  All three must be stated.
    """
    ed = _normalise_edition(edition)
    sc = _normalise_safety_class(safety_class, ed)
    mm = str(measurement_method).strip().lower()
    if mm not in ("relative", "absolute"):
        raise ValueError(
            f"measurement_method {measurement_method!r} must be 'relative' or 'absolute'."
        )
    return _GAMMA_M_TABLES[ed][sc][mm]


def epsilon_d_fractile(std_rel_depth: float) -> float:
    """DNV-RP-F101 Part-A fractile factor ``epsilon_d`` for the corrosion depth.

    The corrected relative depth is ``(d/t)* = (d/t) + epsilon_d * StD[d/t]``.
    Per the DNV-RP-F101 table (StD[d/t] denoted ``a``):

        a <= 0.04        -> epsilon_d = 0
        0.04 < a <= 0.16 -> epsilon_d = -1.33 + 37.5 a - 104.2 a**2

    (The quadratic gives epsilon_d ~ 0, 1.0, 2.0 at a = 0.04, 0.08, 0.16 — so
    the legacy scalar default epsilon_d = 1.0 corresponds to StD[d/t] = 0.08.)
    For ``a`` above the calibrated 0.16 the value is clamped at the 0.16 point.
    """
    _v.non_negative("std_rel_depth", std_rel_depth)
    a = std_rel_depth
    if a <= 0.04:
        return 0.0
    a = min(a, _DNV_F101_MAX_STD)
    return -1.33 + 37.5 * a - 104.2 * a * a


def gamma_d_factor(std_rel_depth: float, safety_class: str, *, edition: str) -> float:
    """DNV-RP-F101 Table 3-8 depth partial safety factor ``gamma_d``.

    Tabulated as a function of the sizing standard deviation ``a = StD[d/t]``
    and the safety class:

        Low       : a < 0.04         -> 1.0 + 4.0 a
                    0.04 <= a < 0.08  -> 1.0 + 5.5 a - 37.5 a**2
                    0.08 <= a <= 0.16 -> 1.2
        Normal (2010) / Medium (2015)
                  : a <= 0.16         -> 1.0 + 4.6 a - 13.9 a**2
        High      : a <= 0.16         -> 1.0 + 4.3 a - 4.1 a**2
        Very High (2015 only)
                  : a < 0.03          -> 1.0 + 4.0 a
                    0.03 <= a <= 0.16  -> 0.92 + 7.1 a - 8.3 a**2

    Larger StD and higher safety class both
    raise ``gamma_d`` (more conservative); e.g. at a = 0.08 gamma_d is 1.20
    (Low) / 1.279 (Normal, Medium) / 1.318 (High) / 1.435 (Very High), matching the
    Table 3-7 tabulated points.  ``a`` above 0.16 is clamped to the 0.16 point.
    """
    _v.non_negative("std_rel_depth", std_rel_depth)
    a = min(max(std_rel_depth, 0.0), _DNV_F101_MAX_STD)
    sc = _normalise_safety_class(safety_class, _normalise_edition(edition))
    if sc == "low":
        if a < 0.04:
            return 1.0 + 4.0 * a
        if a < 0.08:
            return 1.0 + 5.5 * a - 37.5 * a * a
        return 1.2
    if sc in ("normal", "medium"):
        return 1.0 + 4.6 * a - 13.9 * a * a
    if sc == "high":
        return 1.0 + 4.3 * a - 4.1 * a * a
    # very high
    if a < 0.03:
        return 1.0 + 4.0 * a
    return 0.92 + 7.1 * a - 8.3 * a * a


@dataclass
class DNVF101Result:
    """DNV-RP-F101 remaining-strength result for a corroded pipe defect."""

    method: str  # DNV-F101-AS | DNV-F101-PSF | ...-interacting
    capacity_pressure_psi: float  # predicted burst (capacity) pressure
    allowable_pressure_psi: float  # F * capacity (AS) or P_corr (PSF)
    Q: float  # length-correction factor
    d_over_t: float  # governing relative depth
    intact_pressure_psi: float  # 2 t f_u / (D - t) (defect-free)
    acceptable: Optional[bool] = None  # allowable >= MAOP (if maop_psi given)
    details: dict = field(default_factory=dict)
    code_reference: str = DNV_RP_F101.label  # governing code (all formats)
    # Validity record (#1094): d/t > 0.85 and (PSF) StD[d/t] > 0.16 are flagged;
    # the pressures above are still computed and returned alongside.
    applicability: Applicability = field(default_factory=Applicability)


# ---------------------------------------------------------------------------
# Core factors
# ---------------------------------------------------------------------------
def length_correction_factor(D: float, t: float, L: float) -> float:
    """DNV-RP-F101 length-correction (bulging) factor Q.

    ``Q = sqrt(1 + 0.31 * (L / sqrt(D*t))**2)``.
    """
    _validate_geometry(D, t)
    _v.non_negative("L", L)
    return math.sqrt(1.0 + 0.31 * (L / math.sqrt(float(D) * float(t))) ** 2)


def _intact_pressure(t: float, f_u: float, D: float) -> float:
    """Defect-free hoop capacity ``2 t f_u / (D - t)``."""
    return 2.0 * t * f_u / (D - t)


def _depth_applicability(dt: float) -> Applicability:
    """Flag ``d/t`` beyond the DNV-RP-F101 0.85 validity limit (#1094-3)."""
    return check_upper_limit(
        dt,
        _DNV_F101_MAX_DT,
        flag=DNV_F101_RELATIVE_DEPTH_FLAG,
        quantity="d/t",
        method="DNV-RP-F101",
    )


def _grade_applicability(smts_psi: float) -> Applicability:
    """Flag a strength above grade X80, outside DNV-RP-F101 (2010) Sec. 1.8."""
    return check_upper_limit(
        smts_psi,
        MAX_SMTS_PSI,
        flag=DNV_F101_GRADE_FLAG,
        quantity="SMTS [psi]",
        method="DNV-RP-F101 grade X80",
        advice="the method is not validated for this grade",
    )


def _reduced_smts(smts_psi: float, temperature_c, smts_derating_psi) -> float:
    """f_u = SMTS - f_u,temp, DNV-RP-F101 (2010) Sec. 2.6."""
    if temperature_c is not None and not _is_finite_number(temperature_c):
        raise ValueError(f"temperature_c={temperature_c!r} must be finite when given.")
    if temperature_c is not None and temperature_c < -273.15:
        raise ValueError("temperature_c cannot be below absolute zero (-273.15 degC).")
    if smts_derating_psi is None:
        if temperature_c is not None and temperature_c > DERATING_START_C:
            raise ValueError(
                "smts_derating_psi is required above 50 degC: the tensile strength "
                "is reduced for temperature (DNV-RP-F101 Sec. 2.6)."
            )
        return smts_psi
    if not _is_finite_number(smts_derating_psi) or not 0 <= smts_derating_psi < smts_psi:
        raise ValueError("smts_derating_psi must be >= 0 and below smts_psi.")
    if temperature_c is not None and temperature_c > DERATING_START_C and smts_derating_psi == 0:
        raise ValueError("smts_derating_psi must be above 0 for a temperature above 50 degC.")
    return smts_psi - smts_derating_psi


def _capacity(t: float, f_u: float, D: float, d: float, L: float, Q: float) -> float:
    """DNV-RP-F101 single-defect capacity for depth ``d`` and length ``L``.

    ``P0 (1 - d/t)/(1 - (d/t)/Q)``.  #6035: a through-wall defect (d >= t) has
    no burst capacity.  Above d/t = 0.99 the same form is evaluated as
    ``P0 u Q / (u + q/(Q + 1))`` with ``u = (t - d)/t`` and
    ``q = 0.31 L^2/(D t)``, because forming d/t and subtracting it from 1, or
    Q - 1 from a rounded Q, cancels for a very short, nearly full-depth flaw.
    At or below 0.99 the direct form is kept, so those values are unchanged.
    """
    # Keep the caller's double precision even when d is a narrow NumPy scalar.
    d = float(d)
    if d >= t:
        return 0.0
    dt = d / t
    if dt <= _NEAR_FULL_DEPTH:
        return _intact_pressure(t, f_u, D) * (1.0 - dt) / (1.0 - dt / Q)
    u = (t - d) / t
    L = float(L)
    q = 0.31 * L * L / (float(D) * t)
    return _intact_pressure(t, f_u, D) * u * Q / (u + q / (Q + 1.0))


# Above this d/t the capacity is evaluated from the remaining wall (#6035).
_NEAR_FULL_DEPTH = 0.99


# ---------------------------------------------------------------------------
# Single defect — allowable-stress format
# ---------------------------------------------------------------------------
def dnv_f101_single_defect(
    D: float,
    t: float,
    d: float,
    L: float,
    smts_psi: float,
    *,
    maop_psi: Optional[float] = None,
    usage_factor: Optional[float] = None,
    modelling_factor: Optional[float] = None,
    operational_usage_factor: Optional[float] = None,
    temperature_c: Optional[float] = None,
    smts_derating_psi: Optional[float] = None,
) -> DNVF101Result:
    """DNV-RP-F101 Part B capacity and safe working pressure (F1 x F2).

    Args:
        D: pipe outside diameter (in).
        t: nominal wall thickness (in).
        d: maximum defect depth (in).
        L: axial defect length (in).
        smts_psi: ultimate tensile strength f_u = SMTS (psi).
        maop_psi: maximum allowable operating pressure for an accept/reject flag.
        usage_factor: deprecated total-F alias; omitted legacy calls retain F=0.72.
            Cannot be combined with operational_usage_factor.
        modelling_factor: Part B F1 (resolved default 0.9); requires explicit F2.
        operational_usage_factor: Part B F2 in (0, 1], based on original design.
            Safe working pressure is modelling_factor * operational_usage_factor
            * capacity.  With no usage input, F1 = 0.9 and F2 = 0.72 (total
            F = 0.648, the basis of DNV-RP-F101 October 2010 Appendix B
            Example 6); ``details["operational_usage_factor_basis"]`` records
            whether F2 was given or defaulted.
        temperature_c: pipe temperature at the defect (degC). Above 50 degC
            smts_derating_psi is required. Not checked when omitted.
        smts_derating_psi: reduction of SMTS for temperature (psi), subtracted
            before the capacity is calculated (2010 edition, Sec. 2.6).

    An SMTS above grade X80 is outside Sec. 1.8: the result is flagged and
    cannot be accepted, as for a relative depth above 0.85.
    """
    _validate(D, t, d, L)
    _validate_strength_and_demand(smts_psi, maop_psi)
    f_u = _reduced_smts(smts_psi, temperature_c, smts_derating_psi)
    t = float(t)  # Promote before both d/t and the intact pressure product.
    dt = float(d) / t
    Q = length_correction_factor(D, t, L)
    p_cap = _capacity(t, f_u, D, d, L, Q)
    f2_basis = None
    if usage_factor is None and operational_usage_factor is None:
        if modelling_factor is not None:
            raise ValueError("modelling_factor requires operational_usage_factor F2")
        operational_usage_factor = PART_B_DEFAULT_OPERATIONAL_FACTOR
        f2_basis = (
            "default: design factor 0.72 assumed, as in DNV-RP-F101 "
            "(October 2010) Appendix B Example 6"
        )
    elif operational_usage_factor is not None:
        f2_basis = "given"
    if operational_usage_factor is not None and modelling_factor is None:
        modelling_factor = PART_B_MODELLING_FACTOR
    total_factor = _single_defect_usage_factor(
        usage_factor, modelling_factor, operational_usage_factor
    )
    p_allow = total_factor * p_cap
    applicability = merge(_depth_applicability(dt), _grade_applicability(smts_psi))
    return DNVF101Result(
        method="DNV-F101-AS",
        capacity_pressure_psi=p_cap,
        allowable_pressure_psi=p_allow,
        Q=Q,
        d_over_t=dt,
        intact_pressure_psi=_intact_pressure(t, f_u, D),
        acceptable=_gated_acceptance(p_allow, maop_psi, applicability),
        details={
            "acceptance_status": _acceptance_status(maop_psi, applicability),
            "usage_factor": total_factor,
            "total_usage_factor": total_factor,
            "modelling_factor": (
                modelling_factor if operational_usage_factor is not None else None
            ),
            "operational_usage_factor": operational_usage_factor,
            "operational_usage_factor_basis": f2_basis,
            "part_b_basis": (
                PART_B_BASIS if operational_usage_factor is not None
                else "deprecated total F alias (usage_factor)"
            ),
            "L_in": L,
            "smts_psi": smts_psi,
            "temperature_c": temperature_c,
            "smts_derating_psi": smts_derating_psi,
            "f_u_psi": f_u,
            "format": "allowable_stress",
            **applicability.legacy_details(),
        },
        applicability=applicability,
    )


def _single_defect_usage_factor(total_alias, modelling_factor, operational_factor):
    if operational_factor is None:
        if modelling_factor is not None:
            raise ValueError("modelling_factor requires operational_usage_factor F2")
        if total_alias is not None:
            warnings.warn(
                "usage_factor is a deprecated total F alias; use modelling_factor and "
                "operational_usage_factor for Part B F1 x F2",
                DeprecationWarning,
                stacklevel=3,
            )
        # #3279 A44: the legacy total-F alias gets the same (0, 1] domain check
        # as explicit F1/F2.
        if not _finite_in(total_alias, 0.0, 1.0, lo_open=True):
            raise ValueError("usage_factor must be finite and in (0, 1]")
        return total_alias
    if total_alias is not None:
        raise ValueError("Specify either legacy total F or operational F2, not both")
    for name, value in (
        ("operational_usage_factor", operational_factor),
        ("modelling_factor", modelling_factor),
    ):
        if (
            isinstance(value, bool)
            or not isinstance(value, (int, float))
            or not math.isfinite(value)
            or not 0 < value <= 1
        ):
            raise ValueError(f"{name} must be finite and in (0, 1]")
    return modelling_factor * operational_factor


# ---------------------------------------------------------------------------
# Single defect — partial-safety-factor (LRFD) format
# ---------------------------------------------------------------------------
def dnv_f101_psf(
    D: float,
    t: float,
    d: float,
    L: float,
    smts_psi: float,
    *,
    maop_psi: Optional[float] = None,
    std_rel_depth: float,
    edition: Optional[str] = None,
    safety_class: Optional[str] = None,
    measurement_method: Optional[str] = None,
    gamma_m: Optional[float] = None,
    gamma_d: Optional[float] = None,
    epsilon_d: Optional[float] = None,
) -> DNVF101Result:
    """DNV-RP-F101 partial-safety-factor (Part A / LRFD) corroded capacity.

    ``(d/t)* = (d/t) + epsilon_d * StD`` and

        P_corr = gamma_m * (2 t f_u/(D-t)) * (1 - gamma_d*(d/t)*)
                 / (1 - gamma_d*(d/t)*/Q).

    ``std_rel_depth`` (StD[d/t], a fraction of ``t``) must be stated.  Factors not
    passed explicitly come from the Part-A tables of the stated ``edition``:
    ``gamma_m`` from :func:`gamma_m_factor` (needs ``safety_class`` and
    ``measurement_method``), ``gamma_d`` from :func:`gamma_d_factor` (needs
    ``safety_class``) and ``epsilon_d`` from :func:`epsilon_d_fractile`.  An
    input that is needed and not stated is refused (#5204).

    The 2015 tables are not checked against a held copy.  A result that uses them
    gives the pressure but no pass: where the pressure reaches the MAOP,
    ``acceptable`` is None, as it is outside the applicability range.

    The PSF pressure is reported as the allowable pressure; the un-factored mean
    capacity is also returned for reference.
    """
    _validate(D, t, d, L)
    _validate_strength_and_demand(smts_psi, maop_psi)
    # #3279 A45: sizing uncertainty must be finite and nonnegative.  Values
    # above the 0.16 calibration are still flagged by the applicability record.
    if not _finite_in(std_rel_depth, 0.0, math.inf):
        raise ValueError(
            f"std_rel_depth={std_rel_depth!r} must be finite and >= 0 "
            "(StD[d/t], fraction of t).")
    # #3279 A44: explicit overrides must stay in the qualified factor domain.
    if gamma_m is not None and not _finite_in(gamma_m, 0.0, 1.0, lo_open=True):
        raise ValueError(f"gamma_m={gamma_m!r} must be finite and in (0, 1].")
    if gamma_d is not None and not _finite_in(gamma_d, 1.0, math.inf):
        raise ValueError(
            f"gamma_d={gamma_d!r} must be finite and >= 1.0; a depth factor "
            "below 1 removes the calibrated depth penalty.")
    if epsilon_d is not None and not _finite_in(epsilon_d, 0.0, math.inf):
        raise ValueError(f"epsilon_d={epsilon_d!r} must be finite and >= 0.")
    f_u = smts_psi
    t = float(t)
    dt = float(d) / t
    from_table = [
        name for name, value in
        (("gamma_m", gamma_m), ("gamma_d", gamma_d), ("epsilon_d", epsilon_d))
        if value is None
    ]
    basis = "gamma_m, gamma_d and epsilon_d given by the caller"
    checked = True
    if from_table:
        edition = _normalise_edition(edition)
        basis = PSF_TABLE_EDITIONS[edition]
        checked = edition in _CHECKED_EDITIONS
    if gamma_m is None:
        gamma_m = gamma_m_factor(safety_class, measurement_method, edition=edition)
    if gamma_d is None:
        gamma_d = gamma_d_factor(std_rel_depth, safety_class, edition=edition)
    if epsilon_d is None:
        epsilon_d = epsilon_d_fractile(std_rel_depth)
    # #5749 review: the guard uses the adjusted depth as calculated.  The old
    # 0.999 clip ran first, so gamma_d = 1 with (d/t)* >= 1 was tested as
    # 0.999 and returned a positive allowable with no depth flag.  Below the
    # guard gamma_d (d/t)* < 1 with gamma_d >= 1, so no clip is needed.
    dt_star = dt + epsilon_d * std_rel_depth
    Q = length_correction_factor(D, t, L)
    intact = _intact_pressure(t, f_u, D)
    # #1146 follow-up: guard the factored depth before the division.  At
    # gamma_d (d/t)* >= 1 the numerator is <= 0.  At gamma_d (d/t)* = Q the
    # denominator is zero (ZeroDivisionError); above Q both terms are
    # negative and the ratio was a positive (false) capacity.  Excessive
    # factored depth leaves no capacity (BSEE TAP 265AH Sec. 3.3).
    factored_depth = gamma_d * dt_star
    depth_limit = factored_depth_at_limit(factored_depth)
    if depth_limit:
        p_corr = 0.0
    else:
        p_corr = gamma_m * intact * (1.0 - factored_depth) / (1.0 - factored_depth / Q)
        p_corr = max(p_corr, 0.0)
    p_cap = _capacity(t, f_u, D, d, L, Q)  # un-factored mean capacity, for reference
    applicability = merge(
        flagged(
            DNV_F101_FACTORED_DEPTH_FLAG,
            f"gamma_d*(d/t)* = {factored_depth!r} >= 1 (within "
            f"{FACTORED_DEPTH_LIMIT_TOL:g}): no Part A pressure "
            "capacity (allowable set to 0)",
        ) if depth_limit else None,
        _depth_applicability(dt),
        _grade_applicability(smts_psi),
        check_upper_limit(
            std_rel_depth,
            _DNV_F101_MAX_STD,
            flag=DNV_F101_SIZING_STD_FLAG,
            quantity="StD[d/t]",
            method="DNV-RP-F101 Part-A PSF calibration",
            advice="gamma_d/epsilon_d clamped at the 0.16 point",
        ),
    )
    acceptable = _gated_acceptance(p_corr, maop_psi, applicability)
    status = _acceptance_status(maop_psi, applicability)
    return DNVF101Result(
        method="DNV-F101-PSF",
        capacity_pressure_psi=p_cap,
        allowable_pressure_psi=p_corr,
        Q=Q,
        d_over_t=dt,
        intact_pressure_psi=intact,
        acceptable=None if acceptable and not checked else acceptable,
        code_reference=(
            f"DNV-RP-F101 ({edition})" if from_table
            else "DNV-RP-F101 Part A, factors given by the caller"
        ),
        details={
            "acceptance_status": (
                "not_evaluated_factors_not_checked" if status == "evaluated" and not checked
                else status
            ),
            "gamma_m": gamma_m,
            "gamma_d": gamma_d,
            "epsilon_d": epsilon_d,
            "std_rel_depth": std_rel_depth,
            "d_over_t_star": dt_star,
            "factored_depth": factored_depth,
            "safety_class": (
                _normalise_safety_class(safety_class, edition)
                if {"gamma_m", "gamma_d"} & set(from_table) else None
            ),
            "measurement_method": (
                measurement_method.strip().lower() if "gamma_m" in from_table else None
            ),
            "factors_from_table": from_table,
            "L_in": L,
            "smts_psi": f_u,
            "format": "partial_safety_factor",
            "psf_table_edition": basis,
            **applicability.legacy_details(),
        },
        applicability=applicability,
    )


# ---------------------------------------------------------------------------
# Interacting defects
# ---------------------------------------------------------------------------
def interaction_spacing_limit(D: float, t: float) -> float:
    """DNV-RP-F101 axial interaction limit: defects interact if the gap between
    them is shorter than ``2 * sqrt(D * t)``."""
    _validate_geometry(D, t)
    return 2.0 * math.sqrt(float(D) * float(t))


def dnv_f101_interacting(
    D: float,
    t: float,
    defects: Sequence[Tuple[float, float, float]],
    smts_psi: float,
    *,
    maop_psi: Optional[float] = None,
    usage_factor: Optional[float] = None,
) -> DNVF101Result:
    """Assess a colony of longitudinal defects with the DNV-RP-F101 interaction rule.

    Args:
        defects: list of ``(position_in, length_in, depth_in)`` tuples, where
            ``position_in`` is the axial start coordinate of each defect.
            Axial intervals may touch but must not overlap.
        usage_factor: deprecated total F alias, as for
            :func:`dnv_f101_single_defect`. Omitted or None uses the legacy
            default F = 0.72 without a deprecation warning; an explicit numeric
            value is forwarded and emits a DeprecationWarning.
        maop_psi: as for :func:`dnv_f101_single_defect`.

    Adjacent defects whose axial gap is smaller than ``2*sqrt(D*t)`` are merged
    into a composite defect per DNV-RP-F101 Sec. 3.8.2 (combined-defect rule):

        L_comb (Step 7) = l_m + sum_{i=n..m-1} (l_i + s_i)  = total span from the
            first start to the last end, INCLUDING the inter-defect spacings s_i.
        d_comb (Step 8) = sum(d_i * l_i) / L_comb           = total metal-loss
            area divided by the TOTAL combined length (gaps included, so the
            spacings dilute the average depth).

    The composite is assessed as a single defect with ``(L_comb, d_comb)``.
    Because the same total span feeds both Q (length correction) and the depth
    average, the two are consistent.  Every individual defect and every
    interacting composite (each contiguous sub-run) is evaluated; the governing
    (lowest-capacity) case is returned.  This area-averaging replaces the earlier
    max-depth grouping, which was conservative but mislabelled as the DNV method.
    Equal-depth members reduce to the max depth only when they are touching
    (zero spacing); a non-zero gap dilutes the combined depth below the members'.
    """
    _validate_geometry(D, t)
    _validate_strength_and_demand(smts_psi, maop_psi)
    if not defects:
        raise ValueError("defects must be a non-empty sequence.")

    items = []
    for defect in defects:
        try:
            pos, length, depth = defect
        except (TypeError, ValueError) as exc:
            raise ValueError("Each defect needs a position, length and depth") from exc
        if not _is_finite_number(pos):
            raise ValueError(f"defect position {pos!r} must be finite.")
        if not _is_finite_number(length) or length < 0:
            raise ValueError(f"defect length {length} must be >= 0.")
        if not _is_finite_number(depth) or not (0.0 <= depth <= t):
            raise ValueError(f"defect depth {depth} must be in [0, t={t}].")
        items.append((float(pos), float(length), float(depth)))
    # Sort by axial start position.
    items.sort(key=lambda it: it[0])
    starts = np.array([it[0] for it in items], dtype=float)
    lengths = np.array([it[1] for it in items], dtype=float)
    depths = np.array([it[2] for it in items], dtype=float)
    ends = starts + lengths
    # The area sum counts each interval in full. Allow one rounding step
    # at a shared endpoint (e.g. 0.1 + 0.2 versus 0.3).
    if np.any(starts[1:] < np.nextafter(ends[:-1], -np.inf)):
        raise ValueError("Axial defect intervals overlap; supply disjoint intervals.")
    limit = interaction_spacing_limit(D, t)

    candidates: List[dict] = []
    usage_kwargs = {} if usage_factor is None else {"usage_factor": usage_factor}

    # 1) Every individual defect on its own.
    for k in range(len(items)):
        res = dnv_f101_single_defect(
            D, t, depths[k], lengths[k], smts_psi, **usage_kwargs
        )
        candidates.append({"res": res, "kind": "single", "members": [k]})

    # 2) Every maximal run of consecutive interacting defects, and each
    #    contiguous sub-run within it, merged into a composite.
    n = len(items)
    for i in range(n):
        for j in range(i + 1, n):
            # gap between defect (j-1) and defect j along the run
            gap = starts[j] - ends[j - 1]
            if gap >= limit:
                break  # run broken; no further j interacts with i..
            comp_length = float(ends[j] - starts[i])
            # DNV-RP-F101 Sec. 3.8.2 Step 8 area-averaged combined depth:
            # total metal-loss area (sum d_i*l_i) divided by the TOTAL combined
            # length L_comb (== comp_length, which INCLUDES the interior gaps).
            # The same span feeds Q above, keeping length and depth consistent.
            member_lengths = lengths[i : j + 1]
            member_depths = depths[i : j + 1]
            if comp_length > 0.0:
                comp_depth = float(np.sum(member_depths * member_lengths) / comp_length)
            else:  # degenerate zero-length span; fall back to mean depth
                comp_depth = float(np.mean(member_depths))
            res = dnv_f101_single_defect(
                D, t, comp_depth, comp_length, smts_psi, **usage_kwargs
            )
            candidates.append(
                {
                    "res": res,
                    "kind": "composite",
                    "members": list(range(i, j + 1)),
                    "comp_length_in": comp_length,
                    "comp_depth_in": comp_depth,
                }
            )

    governing = min(candidates, key=lambda c: c["res"].capacity_pressure_psi)
    gres = governing["res"]
    # #3279 A41: the colony is assessed only when every candidate (each member
    # and each composite) lies inside the method range.  The governing
    # candidate alone can be inside while a deeper member is outside it.
    applicability = _merge_candidate_applicability(
        [c["res"].applicability for c in candidates]
    )
    gov_details = {
        "interaction_limit_in": limit,
        "governing_kind": governing["kind"],
        "governing_members": governing["members"],
        "n_defects": int(n),
        "usage_factor": gres.details["usage_factor"],
        "n_candidates": int(len(candidates)),
        "acceptance_status": _acceptance_status(maop_psi, applicability),
        **applicability.legacy_details(),
    }
    if governing["kind"] == "composite":
        gov_details["comp_length_in"] = governing["comp_length_in"]
        gov_details["comp_depth_in"] = governing["comp_depth_in"]
    return DNVF101Result(
        method="DNV-F101-interacting",
        capacity_pressure_psi=gres.capacity_pressure_psi,
        allowable_pressure_psi=gres.allowable_pressure_psi,
        Q=gres.Q,
        d_over_t=gres.d_over_t,
        intact_pressure_psi=gres.intact_pressure_psi,
        acceptable=_gated_acceptance(
            gres.allowable_pressure_psi, maop_psi, applicability
        ),
        details=gov_details,
        applicability=applicability,
    )


def _merge_candidate_applicability(records: Sequence[Applicability]) -> Applicability:
    """Merge candidate records, dropping repeated identical (flag, note) pairs."""
    merged = merge(*records)
    seen = set()
    flags: List[str] = []
    notes: List[str] = []
    for flag, note in zip(merged.flags, merged.notes):
        if (flag, note) in seen:
            continue
        seen.add((flag, note))
        flags.append(flag)
        notes.append(note)
    return Applicability(ok=merged.ok, flags=flags, notes=notes)


# ---------------------------------------------------------------------------
# Validation
# ---------------------------------------------------------------------------
def _is_finite_number(value) -> bool:
    return (
        not isinstance(value, bool)
        and isinstance(value, (int, float, np.number))
        and math.isfinite(value)
    )


def _finite_in(value, lo: float, hi: float, *, lo_open: bool = False) -> bool:
    if not _is_finite_number(value):
        return False
    return (lo < value if lo_open else lo <= value) and value <= hi


def _validate_strength_and_demand(smts_psi, maop_psi) -> None:
    """#3279 A39/A44: finite positive strength and (if given) MAOP."""
    if not _is_finite_number(smts_psi) or smts_psi <= 0:
        raise ValueError(f"smts_psi={smts_psi!r} must be finite and > 0.")
    if maop_psi is not None and (not _is_finite_number(maop_psi) or maop_psi <= 0):
        raise ValueError(f"maop_psi={maop_psi!r} must be finite and > 0 when given.")


def _gated_acceptance(pressure: float, maop_psi, applicability) -> Optional[bool]:
    """#3279 A41: no numeric pass outside the applicability range.

    Outside the qualified range a numeric failure is preserved (False) but a
    numeric pass is reported as not evaluated (None).
    """
    if maop_psi is None:
        return None
    if not applicability.ok:
        return False if pressure < maop_psi else None
    return bool(pressure >= maop_psi)


def _acceptance_status(maop_psi, applicability) -> str:
    if maop_psi is None:
        return "not_evaluated_no_maop"
    if not applicability.ok:
        return "not_evaluated_outside_applicability"
    return "evaluated"


def _validate_geometry(D: float, t: float) -> None:
    if not (_is_finite_number(D) and _is_finite_number(t)):
        raise ValueError(f"Invalid geometry: D={D}, t={t} must be finite.")
    if D <= 0 or t <= 0 or 2 * t >= D:  # #6250: 2t >= D leaves no pipe bore
        raise ValueError(f"Invalid geometry: D={D}, t={t} (need t > 0 and 2t < D, else no pipe bore).")


def _validate(D: float, t: float, d: float, L: float) -> None:
    _validate_geometry(D, t)
    if not (_is_finite_number(d) and 0.0 <= d <= t):
        raise ValueError(f"defect depth d={d} must be in [0, t={t}].")
    if not _is_finite_number(L) or L < 0:
        raise ValueError(f"defect length L={L} must be finite and >= 0.")
    # #3279 A40: a nonzero-depth flaw needs a positive measured length.
    if d > 0 and L <= 0:
        raise ValueError(
            f"defect length L={L} must be > 0 for a nonzero-depth flaw (d={d}); "
            "an unmeasured length is not a no-defect condition."
        )
