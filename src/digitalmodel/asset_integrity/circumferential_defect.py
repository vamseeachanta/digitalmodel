# ABOUTME: API 579-1 Part 5 metal-loss RSF — longitudinal LTA (cylinder Folias Mt)
# ABOUTME: + circumferential extent net-section membrane; DNV-RP-F101 Part A combined loading (H1).
"""Circumferential / combined-loading metal-loss fitness-for-service.

Extends the corroded-pipe (B31G / DNV-RP-F101) and longitudinal LTA work with
the two metal-loss assessments that govern a *circumferentially* extensive or
axially-loaded flaw, plus DNV-RP-F101 Part A combined loading.

Three methods are provided:

1. **API 579-1/ASME FFS-1 Part 5 longitudinal LTA — Remaining Strength Factor.**
   The Level-1/Level-2 cylindrical-shell metal-loss screen.  With the Part 5
   shell parameter

       lambda = 1.285 * s / sqrt(D * Tc)

   (``s`` axial flaw length, ``D`` inside diameter, ``Tc`` corroded wall away
   from the LTA) and the Part 5 *cylinder* Folias bulging factor ``M_t`` from
   the implemented 10th-order polynomial, checked against repository lookup
   values through ``lambda = 10``, the remaining-thickness ratio ``Rt = (t - FCA)/Tc`` gives

       RSF = Rt / (1 - (1/M_t)*(1 - Rt))

   The implementation cutoff is ``lambda = 20``; ``10 < lambda <= 20`` is
   an unqualified implementation range. Edition-specific source verification
   remains open; these results establish repository arithmetic only.

   The flaw is acceptable if ``RSF >= RSF_a`` (default 0.90); otherwise the
   MAWP is reduced to ``MAWP_r = MAWP * RSF/RSF_a`` (Part 5 para. 5.4.2.2).

2. **API 579-1 Part 5 circumferential extent — net-section membrane RSF.**
   This is the *net-section / screening* solution for the axial (longitudinal-
   stress) capacity of a circumferentially extensive flaw — it is **NOT** a
   "circumferential Folias" and deliberately does not reuse ``M_t`` above.  A
   Level-1 circumferential extent screen ``c <= 2*s*(E_L/E_C)`` is checked and
   the net-section membrane RSF is

       RSF_circ = 1 - (d/t) * (c / (pi * Dm))

   (``c`` circumferential flaw width, ``Dm`` mean diameter, ``d`` flaw depth).
   The allowable axial membrane stress is ``RSF_circ * sigma_flow``.

3. **DNV-RP-F101 combined loading (Sec. 3.7.4), Part A.**
   Internal pressure plus superimposed longitudinal compressive stress reduces
   the Part A pressure-only allowable by a factor ``H1``; see
   :func:`dnv_f101_combined_loading`.  The closed form reproduces the DNV
   Sesam RP-F101 worked example (171.6 and 163.31 bar) recorded in
   ``docs/domains/circumferential-defect-validation-2026-06-29.md``, but is
   not verified against an edition, so it never reports a pass (#1146).

Units are US customary throughout (inches, psi) unless noted.
"""

from __future__ import annotations

import math
import numbers

from dataclasses import dataclass, field
from typing import Optional

from digitalmodel.asset_integrity.applicability import Applicability, flagged, merge

from digitalmodel.asset_integrity.dnv_rp_f101 import (  # noqa: F401 - re-exported
    dnv_f101_psf,
    dnv_f101_single_defect,
    factored_depth_at_limit,
    length_correction_factor,
)
from digitalmodel.codes import API_579, DNV_RP_F101
from digitalmodel.common.limits import within_limit

# ---------------------------------------------------------------------------
# API 579-1/ASME FFS-1 Part 5 — cylinder (longitudinal) Folias factor M_t.
# Cylinder polynomial: M_t = sum_{i=0..10} a_i * lambda^i.
# Repository lookup checks cover 0 <= lambda <= 10; source qualification is open.
# The implementation permits an unqualified upper interval through lambda=20.
# ---------------------------------------------------------------------------
_PART5_MT_COEFFS = (
    1.0010,  # a0
    -0.014195,  # a1
    0.29090,  # a2
    -0.096420,  # a3
    0.020890,  # a4
    -0.0030540,  # a5
    2.9570e-4,  # a6
    -1.8462e-5,  # a7
    7.1553e-7,  # a8
    -1.5631e-8,  # a9
    1.4656e-10,  # a10
)

# Part 5 shell-parameter coefficient: lambda = 1.285 * s / sqrt(D*Tc).
_PART5_LAMBDA_COEFF = 1.285
# Implementation cutoff, not an edition-qualified Part 5 validity limit.
_PART5_LAMBDA_MAX = 20.0
# Default allowable Remaining Strength Factor (API 579-1 Part 2, RSF_a).
_DEFAULT_RSF_A = 0.90


def _is_finite_number(value) -> bool:
    return (
        not isinstance(value, bool)
        and isinstance(value, numbers.Real)
        and math.isfinite(value)
    )


# ---------------------------------------------------------------------------
# Result containers
# ---------------------------------------------------------------------------
@dataclass
class Part5LongitudinalRSFResult:
    """Longitudinal LTA arithmetic; results above lambda 10 are unqualified."""

    method: str  # "API579-Part5-longitudinal"
    rsf: float  # Remaining Strength Factor
    rsf_allowable: float  # RSF_a (acceptance threshold)
    acceptable: bool  # RSF >= RSF_a
    folias_Mt: float  # Part 5 cylinder Folias factor M_t
    shell_parameter: float  # lambda = 1.285 s / sqrt(D Tc)
    Rt: float  # remaining-thickness ratio (t-FCA)/Tc
    mawp_psi: Optional[float] = None  # supplied MAWP (intact)
    mawp_reduced_psi: Optional[float] = None  # MAWP * RSF/RSF_a when RSF < RSF_a
    details: dict = field(default_factory=dict)
    code_reference: str = API_579.label


@dataclass
class NetSectionCircumferentialResult:
    """API 579-1 Part 5 circumferential-extent net-section membrane result."""

    method: str  # "API579-Part5-circumferential-net-section"
    rsf_netsection: float  # net-section membrane RSF
    sigma_flow_psi: float  # flow stress used
    allowable_axial_stress_psi: float  # RSF_netsection * sigma_flow
    level1_screen_ok: Optional[bool] = None  # c <= 2 s (E_L/E_C) if s given
    details: dict = field(default_factory=dict)
    code_reference: str = API_579.label
    applicability: Applicability = field(default_factory=Applicability)


# ---------------------------------------------------------------------------
# 1) API 579-1 Part 5 — cylinder Folias factor and longitudinal LTA RSF
# ---------------------------------------------------------------------------
def part5_folias_mt(lam: float) -> float:
    """API 579-1 Part 5 cylinder (longitudinal) Folias factor ``M_t``.

    The cylinder polynomial gives ``M_t = sum_i a_i * lambda^i`` directly
    for ``0 <= lambda <= 20`` (the implementation cutoff). Repository lookup
    agreement covers only ``0 <= lambda <= 10``; ``10 < lambda <= 20`` is an
    unqualified implementation range. Edition-specific qualification is open.
    The endpoint test verifies arithmetic, not a sourced validity limit.
    """
    if lam < 0:
        raise ValueError(f"shell parameter lambda={lam} must be >= 0.")
    if lam > _PART5_LAMBDA_MAX:
        raise ValueError(
            f"lambda={lam:.3f} exceeds the M_t polynomial implementation "
            f"cutoff {_PART5_LAMBDA_MAX:.0f}; source qualification is open."
        )
    poly = sum(c * lam**i for i, c in enumerate(_PART5_MT_COEFFS))
    if poly <= 0:
        raise ValueError(f"non-physical M_t polynomial value {poly} at lambda={lam}.")
    return poly


def part5_shell_parameter(D: float, Tc: float, s: float) -> float:
    """API 579-1 Part 5 shell parameter ``lambda = 1.285 s / sqrt(D Tc)``."""
    if D <= 0 or Tc <= 0:
        raise ValueError(f"Invalid geometry: D={D}, Tc={Tc} (need both > 0).")
    if s < 0:
        raise ValueError(f"axial flaw length s={s} must be >= 0.")
    return _PART5_LAMBDA_COEFF * s / math.sqrt(D * Tc)


def api579_part5_longitudinal_rsf(
    D: float,
    Tc: float,
    s: float,
    tmm: float,
    *,
    FCA: float = 0.0,
    rsf_allowable: float = _DEFAULT_RSF_A,
    MAWP_psi: Optional[float] = None,
) -> Part5LongitudinalRSFResult:
    """API 579-1/ASME FFS-1 Part 5 longitudinal LTA Remaining Strength Factor.

    Args:
        D: inside diameter of the cylinder (in).
        Tc: corroded wall thickness away from the LTA (in) — the reference wall
            used for ``lambda`` and ``Rt``.
        s: axial (meridional) length of the flaw (in).
        tmm: minimum measured remaining thickness within the LTA (in).
        FCA: future corrosion allowance (in), subtracted from ``tmm`` for ``Rt``.
        rsf_allowable: acceptance threshold ``RSF_a`` (default 0.90).
        MAWP_psi: intact maximum allowable working pressure; if given and the
            flaw fails (``RSF < RSF_a``), the reduced ``MAWP_r`` is returned.

    Returns:
        :class:`Part5LongitudinalRSFResult` with ``RSF``, ``M_t``, ``lambda``,
        ``Rt``, the accept/reject flag and (on failure) the reduced MAWP.
        Results with ``10 < lambda <= 20`` are unqualified;
        ``within_lambda_limit`` records only the implementation cutoff.
    """
    for name, value in (("D", D), ("Tc", Tc), ("s", s), ("tmm", tmm), ("FCA", FCA)):
        if not _is_finite_number(value):
            raise ValueError(f"{name}={value!r} must be a finite number.")
    if Tc <= 0 or D <= 0:
        raise ValueError(f"Invalid geometry: D={D}, Tc={Tc} (need both > 0).")
    if tmm < 0:
        raise ValueError(f"measured thickness tmm={tmm} must be >= 0.")
    if FCA < 0:
        raise ValueError(f"FCA={FCA} must be >= 0.")
    # #3279 A46: fail closed on unsupported geometry and acceptance inputs.
    if tmm > Tc:
        raise ValueError(
            f"measured LTA thickness tmm={tmm} exceeds the reference wall Tc={Tc}.")
    if tmm - FCA <= 0:
        raise ValueError(
            f"effective remaining ligament tmm - FCA = {tmm - FCA} must be > 0; "
            "a consumed ligament is a through-wall / repair condition.")
    if tmm - FCA < Tc and s <= 0:
        raise ValueError(
            f"axial flaw length s={s} must be > 0 for a real metal-loss flaw "
            f"(tmm - FCA = {tmm - FCA} < Tc = {Tc}).")
    if not _is_finite_number(rsf_allowable) or not 0 < rsf_allowable <= 1:
        raise ValueError(
            f"rsf_allowable={rsf_allowable!r} must be finite and in (0, 1].")
    if MAWP_psi is not None and (not _is_finite_number(MAWP_psi) or MAWP_psi <= 0):
        raise ValueError(f"MAWP_psi={MAWP_psi!r} must be finite and > 0 when given.")

    lam = part5_shell_parameter(D, Tc, s)
    Mt = part5_folias_mt(lam)
    Rt = (tmm - FCA) / Tc
    # Part 5 Level-1/2 longitudinal-extent RSF.
    rsf = Rt / (1.0 - (1.0 / Mt) * (1.0 - Rt))
    acceptable = within_limit(rsf_allowable, rsf)

    mawp_reduced = None
    if MAWP_psi is not None and not acceptable:
        mawp_reduced = MAWP_psi * (rsf / rsf_allowable)

    return Part5LongitudinalRSFResult(
        method="API579-Part5-longitudinal",
        rsf=rsf,
        rsf_allowable=rsf_allowable,
        acceptable=bool(acceptable),
        folias_Mt=Mt,
        shell_parameter=lam,
        Rt=Rt,
        mawp_psi=MAWP_psi,
        mawp_reduced_psi=mawp_reduced,
        details={
            "D_in": D,
            "Tc_in": Tc,
            "s_in": s,
            "tmm_in": tmm,
            "FCA_in": FCA,
            "within_lambda_limit": bool(lam <= _PART5_LAMBDA_MAX),
        },
        code_reference=API_579.label,
    )


# ---------------------------------------------------------------------------
# 2) API 579-1 Part 5 — circumferential extent, net-section membrane RSF
# ---------------------------------------------------------------------------
def api579_part5_circumferential_netsection(
    Dm: float,
    t: float,
    d: float,
    c: float,
    sigma_flow_psi: float,
    *,
    s: Optional[float] = None,
    E_L: float = 1.0,
    E_C: float = 1.0,
) -> NetSectionCircumferentialResult:
    """API 579-1 Part 5 circumferential-extent **net-section membrane** RSF.

    Net-section (screening) axial capacity of a circumferentially extensive
    metal-loss flaw under longitudinal membrane stress.  This is **not** a
    "circumferential Folias" solution — it is the net-section membrane balance

        RSF_circ = 1 - (d/t) * (c / (pi * Dm))

    and the allowable axial membrane stress ``RSF_circ * sigma_flow``.

    Args:
        Dm: mean pipe diameter (in).
        t: nominal/corroded wall thickness (in).
        d: flaw depth (in), ``0 <= d <= t``.
        c: circumferential flaw width measured along the arc (in).
        sigma_flow_psi: flow stress (psi).
        s: optional axial flaw length (in) for the Level-1 circumferential
            extent screen ``c <= 2 s (E_L/E_C)``.
        E_L, E_C: longitudinal / circumferential weld joint efficiencies
            (default 1.0 for seamless).
    """
    for name, value in (
        ("Dm", Dm), ("t", t), ("d", d), ("c", c), ("sigma_flow_psi", sigma_flow_psi),
        ("E_L", E_L), ("E_C", E_C),
    ):
        if not _is_finite_number(value):
            raise ValueError(f"{name}={value!r} must be a finite number.")
    if Dm <= 0 or t <= 0:
        raise ValueError(f"Invalid geometry: Dm={Dm}, t={t} (need both > 0).")
    if not (0.0 <= d <= t):
        raise ValueError(f"flaw depth d={d} must be in [0, t={t}].")
    if c < 0:
        raise ValueError(f"circumferential width c={c} must be >= 0.")
    # #3279 A47: a real (nonzero-depth) flaw needs a measured positive extent.
    if d > 0 and c <= 0:
        raise ValueError(
            f"circumferential width c={c} must be > 0 for a nonzero-depth flaw "
            f"(d={d}); an unmeasured extent is not a no-defect condition.")
    if sigma_flow_psi <= 0:
        raise ValueError(f"sigma_flow_psi={sigma_flow_psi} must be > 0.")
    if not 0 < E_L <= 1:
        raise ValueError(f"E_L={E_L} must be in (0, 1].")
    if not 0 < E_C <= 1:
        raise ValueError(f"E_C={E_C} must be in (0, 1].")
    circ = math.pi * Dm
    if c > circ:
        raise ValueError(
            f"circumferential width c={c} exceeds circumference " f"pi*Dm={circ:.3f}."
        )

    rsf_circ = 1.0 - (d / t) * (c / circ)
    allowable_axial = rsf_circ * sigma_flow_psi

    screen_ok: Optional[bool] = None
    screen_limit = None
    if s is not None:
        if not _is_finite_number(s) or s < 0:
            raise ValueError(f"axial flaw length s={s} must be finite and >= 0.")
        screen_limit = 2.0 * s * (E_L / E_C)
        screen_ok = within_limit(c, screen_limit)

    # #3279 A47: a missing axial extent leaves the Level-1 extent screen
    # unevaluated; record it and withhold eligibility via the applicability flag.
    applicability = (
        flagged("CIRCUMFERENTIAL_THROUGH_WALL",
                "Through-wall loss requires leak/repair assessment")
        if d >= t else Applicability()
    )
    if s is None and d > 0:
        applicability = merge(
            applicability,
            flagged(
                "CIRCUMFERENTIAL_LEVEL1_SCREEN_NOT_EVALUATED",
                "Axial flaw length s not supplied; the Level-1 circumferential "
                "extent screen was not evaluated",
            ),
        )

    return NetSectionCircumferentialResult(
        method="API579-Part5-circumferential-net-section",
        rsf_netsection=rsf_circ,
        sigma_flow_psi=sigma_flow_psi,
        allowable_axial_stress_psi=allowable_axial,
        level1_screen_ok=(None if screen_ok is None else bool(screen_ok)),
        # A failed Level-1 extent screen triggers this net-section check;
        # it does not invalidate the net-section calculation already performed.
        applicability=applicability,
        details={
            "Dm_in": Dm,
            "t_in": t,
            "d_in": d,
            "c_in": c,
            "d_over_t": d / t,
            "circumference_in": circ,
            "theta_fraction": c / circ,
            "screen_limit_in": screen_limit,
            "level1_screen_status": (
                "evaluated" if screen_ok is not None else "not_evaluated"
            ),
            "E_L": E_L,
            "E_C": E_C,
            "solution_type": "net-section membrane (not circumferential Folias)",
        },
        code_reference=API_579.label,
    )


# ---------------------------------------------------------------------------
# 3) DNV-RP-F101 Sec. 3.7.4 combined loading (Part A, longitudinal compression)
# ---------------------------------------------------------------------------
DNV_F101_COMBINED_UNVERIFIED_FLAG = "DNV_F101_COMBINED_H1_UNVERIFIED"
"""The H1 closed form is not verified against an edition (#1146): no pass."""

DNV_F101_COMPRESSION_LIMIT_FLAG = "DNV_F101_COMPRESSION_LIMIT"
"""Longitudinal compression at or beyond xi*f_u*A_r: allowable is zero."""

DNV_F101_H1_DENOMINATOR_FLAG = "DNV_F101_H1_DENOMINATOR_LE_0"
"""H1 denominator <= 0 (low xi for this defect): H1 is not defined."""

DNV_F101_COMBINED_GEOMETRY_FLAG = "DNV_F101_COMBINED_WIDTH_GT_LENGTH"
"""Circumferential width c > axial length L: outside the longitudinal-defect case."""

H1_VERIFICATION_STATUS = (
    "not verified for acceptance: the H1 closed form is reproduced from one "
    "worked example (DNV Sesam RP-F101 user manual); the Sec. 3.7.4 edition "
    "text, area ratio, limits and H2 scope are not checked (#1146)"
)


@dataclass
class DNVF101CombinedLoadingResult:
    """Part A corroded capacity with superimposed longitudinal compression.

    ``acceptable`` is never True: the H1 method is not verified for
    acceptance (#1146).  It is False when the computed allowable is below the
    MAOP and None otherwise.
    """

    method: str  # "DNV-F101-PSF-combined-compression"
    p_corr_psi: float  # Part A pressure-only allowable, P_corr
    p_corr_comp_psi: float  # P_corr * H1, the compressive-stress allowable
    allowable_pressure_psi: float  # governing: min(P_corr, P_corr,comp)
    H1: float  # longitudinal-compression reduction factor
    A_r: float  # circumferential area-reduction factor 1 - (d/t) theta
    theta: float  # c / (pi D)
    # "pressure_only" | "longitudinal_compression" | "compression_limit"
    # | "factored_depth_limit" | "h1_denominator"
    governing: str
    acceptable: Optional[bool] = None  # False below MAOP; never True (#1146)
    applicability: Applicability = field(default_factory=Applicability)
    details: dict = field(default_factory=dict)
    code_reference: str = DNV_RP_F101.label


def dnv_f101_combined_loading(
    D: float,
    t: float,
    d: float,
    L: float,
    c: float,
    smts_psi: float,
    sigma_L_psi: float,
    *,
    xi: float,
    std_rel_depth: float,
    maop_psi: Optional[float] = None,
    edition: Optional[str] = None,
    safety_class: Optional[str] = None,
    measurement_method: Optional[str] = None,
    gamma_m: Optional[float] = None,
    gamma_d: Optional[float] = None,
    epsilon_d: Optional[float] = None,
) -> DNVF101CombinedLoadingResult:
    """DNV-RP-F101 Part A single defect with longitudinal compression (Sec. 3.7.4 form).

    **Not verified for acceptance (#1146).**  The H1 closed form below is
    reproduced from one worked example only; the edition text of Sec. 3.7.4,
    the area ratio, the limits and the scope of H2 are not checked.  The
    result therefore never reports a pass: ``acceptable`` is False when the
    computed allowable is below ``maop_psi`` and None otherwise, and the
    record carries ``DNV_F101_COMBINED_H1_UNVERIFIED``.

    The pressure-only Part A allowable ``P_corr`` comes from
    :func:`digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_psf` (same
    ``gamma_m``, ``gamma_d``, ``epsilon_d`` and ``std_rel_depth`` inputs).  With
    ``theta = c/(pi D)`` and ``A_r = 1 - (d/t) theta``:

        H1 = (1 + sigma_L / (xi f_u A_r))
             / (1 - gamma_m / (2 xi A_r) * (1 - gamma_d (d/t)*) / (1 - gamma_d (d/t)*/Q))

        P_corr,comp = P_corr * H1

    ``sigma_L`` is negative in compression; ``xi`` is the usage factor for
    longitudinal stress and must be stated (its table is not held here).
    The governing allowable is ``min(P_corr, P_corr,comp)``.

    Checks are made before any division, each with its own outcome:

    - ``A_r <= 0`` (no remaining section) is invalid geometry: ValueError.
    - ``gamma_d (d/t)* >= 1``: no Part A capacity; allowable 0, governing
      ``factored_depth_limit``, flag ``DNV_F101_FACTORED_DEPTH_GE_1`` (from
      ``dnv_f101_psf``).
    - Tensile or zero ``sigma_L``: ``H1 = 1``.
    - H1 denominator ``<= 0``: H1 is not defined; allowable 0, governing
      ``h1_denominator``, flag ``DNV_F101_H1_DENOMINATOR_LE_0``.
    - Compression at or beyond ``xi f_u A_r`` (numerator ``<= 0``): allowable
      0, governing ``compression_limit``, flag ``DNV_F101_COMPRESSION_LIMIT``.
    - ``c > L`` (wider than long) is flagged ``DNV_F101_COMBINED_WIDTH_GT_LENGTH``.

    Check: DNV Sesam RP-F101 user manual, Part A "combined loading" example
    (D 812.8 mm, t 19.1 mm, d 4.78 mm, L 200 mm, c 50.00 mm, StD 0.078,
    epsilon_d 0.964, gamma_m 0.85, gamma_d 1.275, xi 0.85, sigma_L -190 MPa,
    f_u (530.90 - 15.00) x 0.960 = 495.264 MPa) prints 171.6 bar and
    163.31 bar; this code gives 171.642 bar and 163.306 bar
    (tests/asset_integrity/test_circumferential_defect.py).

    ``code_reference`` keeps the factor basis of ``dnv_f101_psf`` (selected
    edition, or "factors given by the caller").

    Units: inches and psi.  ``smts_psi`` is f_u as used by ``dnv_f101_psf``.
    """
    for name, value in (("c", c), ("sigma_L_psi", sigma_L_psi), ("xi", xi)):
        if not _is_finite_number(value):
            raise ValueError(f"{name}={value!r} must be a finite number.")
    if not 0.0 < xi <= 1.0:
        raise ValueError(f"xi={xi!r} (usage factor for longitudinal stress) must be in (0, 1].")
    if c < 0:
        raise ValueError(f"c={c!r} (circumferential defect length) must be >= 0.")
    if _is_finite_number(D) and c > math.pi * D:
        raise ValueError(f"c={c!r} exceeds the pipe circumference pi*D.")

    psf = dnv_f101_psf(
        D, t, d, L, smts_psi,
        maop_psi=maop_psi,
        std_rel_depth=std_rel_depth,
        edition=edition,
        safety_class=safety_class,
        measurement_method=measurement_method,
        gamma_m=gamma_m,
        gamma_d=gamma_d,
        epsilon_d=epsilon_d,
    )
    g_m = psf.details["gamma_m"]
    g_d = psf.details["gamma_d"]
    # #5749 review: take the unclipped adjusted depth and the factored depth
    # that dnv_f101_psf guarded, so both functions test the same value.
    dt_star = psf.details["d_over_t_star"]
    factored_depth = psf.details["factored_depth"]
    f_u = smts_psi
    Q = psf.Q
    theta = c / (math.pi * D)
    dt = d / t
    A_r = 1.0 - dt * theta
    if A_r <= 0.0:
        raise ValueError(
            f"A_r = 1 - (d/t) theta = {A_r!r}: no remaining cross-section "
            "(invalid geometry for Sec. 3.7.4)."
        )
    p_corr = psf.allowable_pressure_psi

    applicability = merge(
        psf.applicability,
        flagged(
            DNV_F101_COMBINED_UNVERIFIED_FLAG,
            "DNV-RP-F101 Sec. 3.7.4 H1 form not verified against an edition "
            "(#1146): no pass is reported",
        ),
        flagged(
            DNV_F101_COMBINED_GEOMETRY_FLAG,
            f"circumferential width c = {c:.6g} in exceeds axial length "
            f"L = {L:.6g} in: outside the longitudinal-defect case",
        ) if c > L else None,
    )
    numerator = denominator = None
    governing = None
    if factored_depth_at_limit(factored_depth):
        # dnv_f101_psf has already returned 0 and raised its flag; the H1
        # ratio below would divide through the same singularity.
        H1 = 0.0
        governing = "factored_depth_limit"
        h1_basis = "gamma_d (d/t)* >= 1: no Part A pressure capacity"
    elif sigma_L_psi >= 0.0:
        H1 = 1.0
        h1_basis = "tensile or zero longitudinal stress: no Sec. 3.7.4 reduction"
    else:
        # Q >= 1 > factored_depth (below the limit tolerance), so this
        # ratio's denominator is positive.
        ratio = (1.0 - factored_depth) / (1.0 - factored_depth / Q)
        numerator = 1.0 + sigma_L_psi / (xi * f_u * A_r)
        denominator = 1.0 - g_m / (2.0 * xi * A_r) * ratio
        if denominator <= 0.0:
            H1 = 0.0
            governing = "h1_denominator"
            h1_basis = "H1 denominator <= 0: H1 not defined for this xi and defect"
            applicability = merge(
                applicability,
                flagged(
                    DNV_F101_H1_DENOMINATOR_FLAG,
                    f"H1 denominator 1 - gamma_m/(2 xi A_r) R = {denominator:.6g} <= 0 "
                    "(DNV-RP-F101 Sec. 3.7.4 form); allowable pressure set to zero",
                ),
            )
        elif numerator <= 0.0:
            H1 = 0.0
            governing = "compression_limit"
            h1_basis = (
                "longitudinal compression reaches xi f_u A_r: no pressure capacity left"
            )
            applicability = merge(
                applicability,
                flagged(
                    DNV_F101_COMPRESSION_LIMIT_FLAG,
                    "Longitudinal compression at or beyond xi*f_u*A_r "
                    "(DNV-RP-F101 Sec. 3.7.4); allowable pressure is zero",
                ),
            )
        else:
            H1 = numerator / denominator
            h1_basis = "DNV-RP-F101 Sec. 3.7.4 H1 form (not verified, #1146)"
    p_comp = max(p_corr * H1, 0.0)
    allowable = min(p_corr, p_comp)
    if governing is None:
        governing = "longitudinal_compression" if p_comp < p_corr else "pressure_only"

    # #1146: no pass until the method is verified; a shortfall stays a failure.
    if maop_psi is None:
        acceptable = None
        acceptance_status = "not_evaluated_no_maop"
    elif not within_limit(maop_psi, allowable):
        acceptable = False
        acceptance_status = "fails_computed_allowable"
    else:
        acceptable = None
        acceptance_status = "not_evaluated_method_not_verified"

    return DNVF101CombinedLoadingResult(
        method="DNV-F101-PSF-combined-compression",
        p_corr_psi=p_corr,
        p_corr_comp_psi=p_comp,
        allowable_pressure_psi=allowable,
        H1=H1,
        A_r=A_r,
        theta=theta,
        governing=governing,
        acceptable=acceptable,
        applicability=applicability,
        details={
            "sigma_L_psi": sigma_L_psi,
            "xi": xi,
            "xi_basis": "given by the caller",
            "gamma_m": g_m,
            "gamma_d": g_d,
            "epsilon_d": psf.details["epsilon_d"],
            "std_rel_depth": std_rel_depth,
            "d_over_t": dt,
            "d_over_t_star": dt_star,
            "factored_depth": factored_depth,
            "Q": Q,
            "c_in": c,
            "f_u_psi": f_u,
            "H1_numerator": numerator,
            "H1_denominator": denominator,
            "H1_basis": h1_basis,
            "verification": H1_VERIFICATION_STATUS,
            "acceptance_status": acceptance_status,
            "psf_code_reference": psf.code_reference,
            "psf_acceptance_status": psf.details["acceptance_status"],
            "psf_table_edition": psf.details["psf_table_edition"],
        },
        code_reference=(
            f"{psf.code_reference}; Sec. 3.7.4 H1 form not verified for acceptance (#1146)"
        ),
    )
