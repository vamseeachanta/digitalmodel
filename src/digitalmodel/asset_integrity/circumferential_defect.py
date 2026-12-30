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

3. **DNV-RP-F101 (October 2010) Sec. 4.3 combined loading, Part A.**
   Internal pressure plus superimposed longitudinal compressive stress reduces
   the Part A pressure-only allowable by a factor ``H1``; see
   :func:`dnv_f101_combined_loading`.  The form is checked against the
   October 2010 edition text and its Appendix A Example 3 (#1146).

Units are US customary throughout (inches, psi) unless noted.
"""

from __future__ import annotations

import math
import numbers
import sys

from dataclasses import dataclass, field
from typing import Optional

from digitalmodel.asset_integrity.applicability import Applicability, flagged, merge

from digitalmodel.asset_integrity.dnv_rp_f101 import (  # noqa: F401 - re-exported
    PSF_TABLE_EDITIONS,
    dnv_f101_psf,
    dnv_f101_single_defect,
    factored_depth_at_limit,
    length_correction_factor,
)
from digitalmodel.codes import API_579, DNV_RP_F101
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, in_range, non_negative, positive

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


def _part5_number(name: str, value: float) -> float:
    """Evaluate the screen in Python floats even for half-precision readings."""
    if not isinstance(value, numbers.Real):
        raise ValueError(f"{name} must be a finite number.")
    try:
        return finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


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
    lam = non_negative("lambda", lam)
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
    D, Tc = positive("D", D), positive("Tc", Tc)
    s = non_negative("s", s)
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
    D, Tc, s = _part5_number("D", D), _part5_number("Tc", Tc), _part5_number("s", s)
    tmm, FCA = _part5_number("tmm", tmm), _part5_number("FCA", FCA)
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
    # Unsigned readings can wrap a consumed ligament to a positive thickness.
    ligament = tmm - FCA
    if ligament <= 0:
        raise ValueError(
            f"effective remaining ligament tmm - FCA = {ligament} must be > 0; "
            "a consumed ligament is a through-wall / repair condition.")
    if ligament < Tc and s <= 0:
        raise ValueError(
            f"axial flaw length s={s} must be > 0 for a real metal-loss flaw "
            f"(tmm - FCA = {ligament} < Tc = {Tc}).")
    rsf_allowable = _part5_number("rsf_allowable", rsf_allowable)
    if not 0 < rsf_allowable <= 1:
        raise ValueError(
            f"rsf_allowable={rsf_allowable!r} must be finite and in (0, 1].")
    if MAWP_psi is not None:
        MAWP_psi = _part5_number("MAWP_psi", MAWP_psi)
        if MAWP_psi <= 0:
            raise ValueError(f"MAWP_psi={MAWP_psi!r} must be finite and > 0 when given.")

    lam = part5_shell_parameter(D, Tc, s)
    Mt = part5_folias_mt(lam)
    Rt = ligament / Tc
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
    Dm, t = _part5_number("Dm", Dm), _part5_number("t", t)
    d, c = _part5_number("d", d), _part5_number("c", c)
    sigma_flow_psi = _part5_number("sigma_flow_psi", sigma_flow_psi)
    E_L, E_C = _part5_number("E_L", E_L), _part5_number("E_C", E_C)
    if Dm <= t or t <= 0:
        raise ValueError(f"Invalid geometry: Dm={Dm}, t={t} (need 0 < t < Dm for a bore).")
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
        s = _part5_number("s", s)
        if s < 0:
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
# 3) DNV-RP-F101 (October 2010) Sec. 4.3 combined loading (Part A)
# ---------------------------------------------------------------------------
H1_BASIS = "H1 per DNV-RP-F101 (October 2010) Sec. 4.3"
"""Edition and clause of the H1 form, checked against the edition text (#1146)."""

DNV_F101_COMPRESSION_LIMIT_FLAG = "DNV_F101_COMPRESSION_LIMIT"
"""Longitudinal compression at or beyond xi*f_u*A_r: allowable is zero."""

DNV_F101_H1_DENOMINATOR_FLAG = "DNV_F101_H1_DENOMINATOR_LE_0"
"""H1 denominator <= 0 (low xi for this defect): H1 is not defined."""

DNV_F101_COMBINED_GEOMETRY_FLAG = "DNV_F101_COMBINED_WIDTH_GT_LENGTH"
"""Circumferential width c > axial length L: outside the longitudinal-defect case."""

DNV_F101_TENSILE_OUT_OF_SCOPE_FLAG = "DNV_F101_TENSILE_LONGITUDINAL_OUT_OF_SCOPE"
"""Tensile longitudinal stress: outside DNV-RP-F101 (October 2010) Sec. 1.7 scope."""

@dataclass
class DNVF101CombinedLoadingResult:
    """Part A corroded capacity with superimposed longitudinal compression.

    ``acceptable`` is False when the allowable is below the MAOP, True when
    it reaches the MAOP on a checked basis, and None otherwise (no MAOP,
    outside applicability, or unchecked 2015 factor tables).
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
    acceptable: Optional[bool] = None  # see the class docstring
    applicability: Applicability = field(default_factory=Applicability)
    details: dict = field(default_factory=dict)
    code_reference: str = DNV_RP_F101.label


def _combined_scalar(name: str, value: float, *, signed: bool = False) -> float:
    """Keep a nonzero input from becoming a valid zero during float conversion."""
    number = finite(name, value) if signed else non_negative(name, value)
    if number == 0.0 and value != 0:
        raise ValueError(f"{name} is too small to represent as a nonzero float.")
    return number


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
    """DNV-RP-F101 (October 2010) Sec. 4.3: single longitudinal defect, Part A,
    internal pressure with superimposed longitudinal compressive stress.

    The H1 form, ``A_r`` and ``theta = c/(pi D)`` (Sec. 1.14) are checked
    against the October 2010 edition text, and the result against its
    Appendix A Example 3 (#1146).  Sec. 4.3 is valid for single defects only
    and caps ``p_corr,comp`` at ``p_corr``.  ``H2`` (tensile longitudinal
    stress) is defined in Sec. 1.14; Secs. 4.3, 4.4 and 8.3 do not use it
    (pp.16-23 and 27-30 not checked).  A zero ``sigma_L`` (0 or -0.0) is the
    Sec. 4.2 pressure-only case.  A tensile ``sigma_L`` is outside the RP
    (Sec. 1.7: combined pressure and tensile longitudinal loads are not
    covered; Sec. 8.3 refers to other documents): the pressure-only value is
    reported with flag ``DNV_F101_TENSILE_LONGITUDINAL_OUT_OF_SCOPE`` and no
    pass.  The clause number in later editions is not checked.

    The pressure-only Part A allowable ``P_corr`` comes from
    :func:`digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_psf` (same
    ``gamma_m``, ``gamma_d``, ``epsilon_d`` and ``std_rel_depth`` inputs).  With
    ``theta = c/(pi D)`` and ``A_r = 1 - (d/t) theta``:

        H1 = (1 + sigma_L / (xi f_u A_r))
             / (1 - gamma_m / (2 xi A_r) * (1 - gamma_d (d/t)*) / (1 - gamma_d (d/t)*/Q))

        P_corr,comp = P_corr * H1

    ``sigma_L`` is negative in compression; ``xi`` is the usage factor for
    longitudinal stress and must be stated (2010 Table 3-10: 0.90 / 0.85 /
    0.80 for safety class low / normal / high).  The governing allowable is
    ``min(P_corr, P_corr,comp)``.

    Accepted inputs (``digitalmodel.common.validate``): real, finite
    ``D``, ``t``, ``smts_psi`` > 0 and ``maop_psi`` > 0 when given; ``d``, ``L``,
    ``c``, ``std_rel_depth`` >= 0; ``sigma_L_psi`` finite; ``xi`` in (0, 1];
    ``gamma_m``, ``gamma_d``, ``epsilon_d`` finite when given (their ranges are
    checked by ``dnv_f101_psf``).  A boolean, None, text, complex, date,
    timedelta or masked value raises TypeError; NaN or inf raises ValueError.

    Nonzero inputs that underflow to zero and unrepresentable geometry
    raise ValueError. H1 limit comparisons use the shared relative tolerance
    before subtraction. The tensile flag also applies at zero capacity.

    - ``A_r <= 0`` (no remaining section) is invalid geometry: ValueError.
    - ``gamma_d (d/t)* >= 1``: no Part A capacity; allowable 0, governing
      ``factored_depth_limit``, flag ``DNV_F101_FACTORED_DEPTH_GE_1`` (from
      ``dnv_f101_psf``).
    - Below the depth limit, zero ``sigma_L``: ``H1 = 1`` (Sec. 4.2 pressure only).
    - Below the depth limit, tensile ``sigma_L``: ``H1 = 1``, flag
      ``DNV_F101_TENSILE_LONGITUDINAL_OUT_OF_SCOPE``; ``acceptable`` is None at
      or above the MAOP and False below it.
    - H1 denominator ``<= 0``: H1 is not defined; allowable 0, governing
      ``h1_denominator``, flag ``DNV_F101_H1_DENOMINATOR_LE_0``.
    - Compression at or beyond ``xi f_u A_r`` (numerator ``<= 0``): allowable
      0, governing ``compression_limit``, flag ``DNV_F101_COMPRESSION_LIMIT``.
    - ``c > L`` (wider than long) is flagged ``DNV_F101_COMBINED_WIDTH_GT_LENGTH``.

    Check: DNV-RP-F101 (October 2010) Appendix A Example 3 (D 219.0 mm,
    t 14.5 mm, d/t 0.62, L 200.0 mm, c 100.0 mm, SMTS 455.1 N/mm2, sigma_L
    -200 N/mm2, gamma_m 0.74, gamma_d 1.28, epsilon_d 1.0, StD 0.08, xi 0.85)
    prints H1 0.4711 and p_corr,comp 3.93 N/mm2; this code gives 0.47115 and
    3.9301 N/mm2.  Also the DNV Sesam RP-F101 user manual, Part A example
    (D 812.8 mm, t 19.1 mm, d 4.78 mm, L 200 mm, c 50.00 mm, StD 0.078,
    epsilon_d 0.964, gamma_m 0.85, gamma_d 1.275, xi 0.85, sigma_L -190 MPa,
    f_u (530.90 - 15.00) x 0.960 = 495.264 MPa) prints 171.6 bar and
    163.31 bar; this code gives 171.642 bar and 163.306 bar
    (tests/asset_integrity/test_circumferential_defect.py).

    ``code_reference`` keeps the factor basis of ``dnv_f101_psf`` (selected
    edition, or "factors given by the caller") and adds the H1 basis.  A pass
    needs the 2010 factor tables or caller factors; with the 2015 tables (not
    checked against a held copy) ``acceptable`` is None at or above the MAOP.

    Units: inches and psi.  ``smts_psi`` is f_u as used by ``dnv_f101_psf``.
    """
    D, t, smts_psi = positive("D", D), positive("t", t), positive("smts_psi", smts_psi)
    d = _combined_scalar("d", d)
    L = _combined_scalar("L", L)
    c = _combined_scalar("c", c)
    std_rel_depth = _combined_scalar("std_rel_depth", std_rel_depth)
    sigma_L_psi = _combined_scalar("sigma_L_psi", sigma_L_psi, signed=True)
    xi = in_range("xi", xi, 0.0, 1.0, low_inclusive=False)
    if maop_psi is not None:
        maop_psi = positive("maop_psi", maop_psi)
    gamma_m, gamma_d, epsilon_d = (
        None if value is None else _combined_scalar(name, value)
        for name, value in (("gamma_m", gamma_m), ("gamma_d", gamma_d), ("epsilon_d", epsilon_d))
    )
    # The PSF length correction squares L / sqrt(D*t). Overflow of D*t
    # silently makes Q = 1, removing the pressure penalty for metal loss.
    if not sys.float_info.min <= D * t < math.inf or not math.isfinite(math.pi * D):
        raise ValueError("D and t exceed the numeric range for defect geometry.")
    if L / math.sqrt(D * t) > math.sqrt(sys.float_info.max):
        raise ValueError("L exceeds the numeric range for the length correction.")
    if c > math.pi * D:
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
            "(invalid geometry for Sec. 4.3)."
        )
    p_corr = finite("p_corr_psi", psf.allowable_pressure_psi)

    applicability = merge(
        psf.applicability,
        flagged(
            DNV_F101_COMBINED_GEOMETRY_FLAG,
            f"circumferential width c = {c:.6g} in exceeds axial length "
            f"L = {L:.6g} in: outside the longitudinal-defect case",
        ) if c > L else None,
        flagged(
            DNV_F101_TENSILE_OUT_OF_SCOPE_FLAG,
            f"tensile longitudinal stress sigma_L = {sigma_L_psi:.6g} psi: pressure "
            "combined with tensile longitudinal load is outside DNV-RP-F101 "
            "(October 2010) Sec. 1.7 (Sec. 8.3 refers to other documents); "
            "pressure-only allowable reported, no pass",
        ) if sigma_L_psi > 0.0 else None,
    )
    numerator = denominator = None
    governing = None
    if factored_depth_at_limit(factored_depth):
        # dnv_f101_psf has already returned 0 and raised its flag; the H1
        # ratio below would divide through the same singularity.
        H1 = 0.0
        governing = "factored_depth_limit"
        h1_basis = "gamma_d (d/t)* >= 1: no Part A pressure capacity"
    elif sigma_L_psi > 0.0:
        # Review round 2: Sec. 1.7 puts pressure combined with tensile
        # longitudinal (or bending) loads outside the 2010 RP, and Sec. 8.3
        # refers to other documents; Figs. 8-1/8-2 end the tensile side at a
        # circumferential break.  Keep the pressure-only value, report no pass.
        H1 = 1.0
        h1_basis = (
            "tensile longitudinal stress: outside DNV-RP-F101 (October 2010) "
            "Sec. 1.7 scope; pressure-only value reported"
        )
    elif sigma_L_psi == 0.0:
        H1 = 1.0
        h1_basis = "zero longitudinal stress: Sec. 4.2 pressure-only case"
    else:
        # Q >= 1 > factored_depth (below the limit tolerance), so this
        # ratio's denominator is positive.
        ratio = (1.0 - factored_depth) / (1.0 - factored_depth / Q)
        compression_limit = positive("xi * smts_psi * A_r", xi * f_u * A_r)
        numerator = 1.0 + sigma_L_psi / compression_limit
        divisor = positive("2 * xi * A_r", 2.0 * xi * A_r)
        reduction = g_m / divisor * ratio
        denominator = 1.0 - reduction
        # Compare before subtraction. At either limit roundoff can leave
        # a tiny positive residual and a spurious pass.
        if within_limit(1.0, reduction):
            H1 = 0.0
            governing = "h1_denominator"
            h1_basis = "H1 denominator at or below zero within tolerance"
            applicability = merge(
                applicability,
                flagged(
                    DNV_F101_H1_DENOMINATOR_FLAG,
                    f"H1 denominator 1 - gamma_m/(2 xi A_r) R = {denominator:.6g} "
                    "at or below zero within tolerance "
                    "(DNV-RP-F101 (October 2010) Sec. 4.3); allowable pressure set to zero",
                ),
            )
        elif within_limit(compression_limit, -sigma_L_psi):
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
                    "(DNV-RP-F101 (October 2010) Sec. 4.3); allowable pressure is zero",
                ),
            )
        else:
            H1 = numerator / denominator
            h1_basis = H1_BASIS
    p_comp = max(p_corr * H1, 0.0)
    allowable = min(p_corr, p_comp)
    if governing is None:
        governing = "longitudinal_compression" if p_comp < p_corr else "pressure_only"

    # #1146: a pass needs a checked factor basis (2010 tables or the caller's
    # factors) and no applicability flag; a shortfall is always a failure.
    factors_checked = (
        not psf.details["factors_from_table"]
        or psf.details["psf_table_edition"] == PSF_TABLE_EDITIONS["2010"]
    )
    acceptable = None
    if maop_psi is None:
        acceptance_status = "not_evaluated_no_maop"
    elif not within_limit(maop_psi, allowable):
        acceptable = False
        acceptance_status = "fails_computed_allowable"
    elif not applicability.ok:
        acceptance_status = "not_evaluated_outside_applicability"
    elif not factors_checked:
        acceptance_status = "not_evaluated_factors_not_checked"
    else:
        acceptable = True
        acceptance_status = "evaluated"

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
            "acceptance_status": acceptance_status,
            "psf_code_reference": psf.code_reference,
            "psf_acceptance_status": psf.details["acceptance_status"],
            "psf_table_edition": psf.details["psf_table_edition"],
        },
        code_reference=f"{psf.code_reference}; {H1_BASIS}",
    )
