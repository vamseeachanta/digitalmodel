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
   :func:`dnv_f101_combined_loading`.  The closed form is checked against the
   DNV Sesam RP-F101 worked example (H1 = 0.9517) recorded in
   ``docs/domains/circumferential-defect-validation-2026-06-29.md``.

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
@dataclass
class DNVF101CombinedLoadingResult:
    """Part A corroded capacity with superimposed longitudinal compression."""

    method: str  # "DNV-F101-PSF-combined-compression"
    p_corr_psi: float  # Part A pressure-only allowable, P_corr
    p_corr_comp_psi: float  # P_corr * H1, the compressive-stress allowable
    allowable_pressure_psi: float  # governing: min(P_corr, P_corr,comp)
    H1: float  # longitudinal-compression reduction factor
    A_r: float  # circumferential area-reduction factor 1 - (d/t) theta
    theta: float  # c / (pi D)
    governing: str  # "pressure_only" | "longitudinal_compression" | "compression_limit"
    acceptable: Optional[bool] = None  # allowable >= MAOP (if maop_psi given)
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
    """DNV-RP-F101 Part A single defect with longitudinal compression (Sec. 3.7.4).

    The pressure-only Part A allowable ``P_corr`` comes from
    :func:`digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_psf` (same
    ``gamma_m``, ``gamma_d``, ``epsilon_d`` and ``std_rel_depth`` inputs).  With
    ``theta = c/(pi D)`` and ``A_r = 1 - (d/t) theta``:

        H1 = (1 + sigma_L / (xi f_u A_r))
             / (1 - gamma_m / (2 xi A_r) * (1 - gamma_d (d/t)*) / (1 - gamma_d (d/t)*/Q))

        P_corr,comp = P_corr * H1

    ``sigma_L`` is negative in compression; ``xi`` is the usage factor for
    longitudinal stress and must be stated (its table is not held here).
    The governing allowable is ``min(P_corr, P_corr,comp)``: the compression
    check is in addition to the pressure-only check.  A tensile or zero
    ``sigma_L`` is outside Sec. 3.7.4 and gives ``H1 = 1``.  Compression at or
    beyond ``xi f_u A_r`` (numerator <= 0) leaves no pressure capacity: the
    allowable is 0 and the result is flagged.

    Check: DNV Sesam RP-F101 user manual, Part A "combined loading" example
    (sigma_L -190 MPa, theta 0.02, d/t 0.25, gamma_m 0.85, gamma_d 1.275,
    f_u 495.26 MPa) gives 171.6 bar reduced to 163.31 bar, H1 = 0.9517; this
    closed form with xi = 0.85 reproduces H1 = 0.9517
    (tests/asset_integrity/test_circumferential_defect.py).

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
    dt_star = psf.details["d_over_t_star"]
    f_u = smts_psi
    Q = length_correction_factor(D, t, L)
    theta = c / (math.pi * D)
    dt = d / t
    A_r = 1.0 - dt * theta
    p_corr = psf.allowable_pressure_psi

    applicability = psf.applicability
    if sigma_L_psi >= 0.0:
        H1 = 1.0
        h1_basis = "tensile or zero longitudinal stress: no Sec. 3.7.4 reduction"
    else:
        ratio = (1.0 - g_d * dt_star) / (1.0 - g_d * dt_star / Q)
        numerator = 1.0 + sigma_L_psi / (xi * f_u * A_r)
        denominator = 1.0 - g_m / (2.0 * xi * A_r) * ratio
        if numerator <= 0.0 or denominator <= 0.0:
            H1 = 0.0
            h1_basis = (
                "longitudinal compression reaches xi f_u A_r: no pressure capacity left"
            )
            applicability = merge(
                applicability,
                flagged(
                    "DNV_F101_COMPRESSION_LIMIT",
                    "Longitudinal compression at or beyond xi*f_u*A_r "
                    "(DNV-RP-F101 Sec. 3.7.4); allowable pressure is zero",
                ),
            )
        else:
            H1 = numerator / denominator
            h1_basis = "DNV-RP-F101 Sec. 3.7.4 H1"
    p_comp = max(p_corr * H1, 0.0)
    allowable = min(p_corr, p_comp)
    if H1 == 0.0:
        governing = "compression_limit"
    elif p_comp < p_corr:
        governing = "longitudinal_compression"
    else:
        governing = "pressure_only"

    if maop_psi is None:
        acceptable = None
    elif H1 == 0.0:
        acceptable = False
    elif psf.acceptable is None and within_limit(maop_psi, allowable):
        # Applicability or unchecked factor tables withhold a pass.
        acceptable = None
    else:
        acceptable = within_limit(maop_psi, allowable)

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
            "Q": Q,
            "c_in": c,
            "f_u_psi": f_u,
            "H1_basis": h1_basis,
            "psf_code_reference": psf.code_reference,
            "psf_acceptance_status": psf.details["acceptance_status"],
        },
        code_reference=f"{DNV_RP_F101.label} Sec. 3.7.4",
    )
