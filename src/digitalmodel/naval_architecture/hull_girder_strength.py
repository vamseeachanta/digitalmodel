# ABOUTME: Hull-girder longitudinal strength — IACS UR S11 wave bending moment,
# ABOUTME: combined envelope, section-modulus yield, and simplified ultimate (S11A).
"""Hull-girder longitudinal strength (IACS UR S11 / S11A).

Combines the still-water bending moment (from
:mod:`digitalmodel.naval_architecture.loading_computer`) with the **wave** bending
moment per IACS UR S11 and checks the midship section against:

* **Yield** — section-modulus stress ``sigma = M / Z`` against the permissible
  ``175 / k`` N/mm^2 (``k`` = material factor).
* **Ultimate** — a *simplified* hull-girder ultimate capacity
  ``M_U = sigma_U * Z_compression`` with the IACS UR S11A partial-factor format
  ``gamma_S * M_sw + gamma_W * M_wv <= M_U / gamma_R``.

The simplified ultimate is a single-step ("first collapse") estimate: the
compression flange reaches its buckling-reduced ultimate stress ``sigma_U``
(e.g. from the validated stiffened-panel solver,
:meth:`...panel_buckling.StiffenedPanelBucklingAnalyzer.check_panel` ->
``critical_stress``) while the tension flange is at yield.  It ignores the
neutral-axis migration and post-buckling redistribution captured by the full
Smith incremental-iterative method, so it is a preliminary-design figure, not a
CSR-compliant M_U.

Units: bending moments in **kN·m** (matching ``loading_computer`` and the S11
rule), section modulus in **m^3**, stresses in **MPa**.

References: IACS UR S11 (Longitudinal Strength Standard), UR S11A (Longitudinal
Strength Standard for Container Ships / hull-girder ultimate), UR S34.
"""
from __future__ import annotations

from dataclasses import dataclass
from math import isfinite
from sys import float_info

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite

CODE_REFERENCE = "IACS UR S11 / S11A"

#: Edition of UR S11 the wave-load and permissible-stress formulas follow.
S11_EDITION = "IACS UR S11 Rev.10 (Dec 2020)"

# Permissible hull-girder bending stress numerator (N/mm^2): sigma_perm = 175/k
# (UR S11 Rev.10 (Dec 2020), S11.3.1.1).
_SIGMA_PERM_NUMERATOR = 175.0

# IACS material factor k by specified minimum yield (N/mm^2).
_MATERIAL_FACTOR_K = {
    235: 1.00,   # mild steel / Grade A
    315: 0.78,   # HT32
    355: 0.72,   # HT36 / AH36
    390: 0.68,   # HT40 / EH40
}

# IACS UR S11A (June 2015) partial safety factors: S11A.5.2 load side and
# S11A.5.4 resistance side, M_U / (gamma_M * gamma_DB) (#6254).
_GAMMA_S = 1.0   # still-water
_GAMMA_W = 1.2   # wave
_GAMMA_M = 1.05  # material / capacity uncertainty
_GAMMA_DB = {"hogging": 1.15, "sagging": 1.0}  # double bottom

# kN·m per (MPa * m^3): sigma[MPa]=1e6 Pa; M[N·m]=sigma*Z; /1e3 -> kN·m.
_KNM_PER_MPA_M3 = 1.0e3


# ---------------------------------------------------------------------------
# Wave bending moment — IACS UR S11
# ---------------------------------------------------------------------------
#: Rule lengths (m) covered by the implemented UR S11 wave coefficient.
WAVE_LENGTH_RANGE_M = (90.0, 500.0)


def _s11_scalar(name: str, value: object) -> float:
    """Keep the hull-girder API's ValueError for invalid numeric inputs."""
    try:
        return finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def wave_length_applicable(length_m: float) -> bool:
    """True when ``length_m`` is inside the UR S11 range (90-500 m)."""
    return WAVE_LENGTH_RANGE_M[0] <= length_m <= WAVE_LENGTH_RANGE_M[1]


def wave_coefficient(length_m: float) -> float:
    """IACS UR S11 wave coefficient C for rule length ``length_m`` (m).

    Piecewise by length per UR S11 Rev.10 (Dec 2020), S11.2.2.1:
    ``C = 10.75 - ((300 - L)/100)^1.5`` for ``90 <= L <= 300`` m,
    ``C = 10.75`` for ``300 < L <= 350`` m, and
    ``C = 10.75 - ((L - 350)/150)^1.5`` for ``350 < L <= 500`` m.
    Below 90 m the 90-300 m branch is extrapolated (outside the S11
    applicability range; flagged in docs).
    """
    L = _s11_scalar("length_m", length_m)
    if L <= 0.0:
        raise ValueError(f"length_m must be finite and positive, got {L}")
    if L < 90.0:
        # Below the S11 range; extrapolate the 90-300 m branch (flagged in docs).
        return 10.75 - ((300.0 - L) / 100.0) ** 1.5
    if L <= 300.0:
        return 10.75 - ((300.0 - L) / 100.0) ** 1.5
    if L <= 350.0:
        return 10.75
    try:
        c = 10.75 - ((L - 350.0) / 150.0) ** 1.5
    except OverflowError as exc:
        raise ValueError("length_m is too large for the wave coefficient") from exc
    # NA-09: far above 500 m the 350-500 m branch turns negative, which would
    # flip the sign of hogging and sagging.
    if c <= 0.0:
        raise ValueError(
            f"wave coefficient C = {c:.3f} is not positive at length_m = {L:g} m "
            "(outside the UR S11 range 90-500 m)"
        )
    return c


def _require_wave_length_applicable(length_m: float) -> None:
    """NA-09: refuse rule lengths outside the UR S11 range (90-500 m)."""
    if not wave_length_applicable(length_m):
        lo, hi = WAVE_LENGTH_RANGE_M
        raise ValueError(
            f"length_m = {length_m:g} m is outside the IACS UR S11 range "
            f"({lo:g}-{hi:g} m); the rule wave load is not evaluated"
        )


#: IACS UR S11 Rev.10 (Dec 2020), S11.2.2.1: Cb is not to be taken less than 0.60 in
#: the wave load formulae.
MIN_RULE_BLOCK_COEFFICIENT = 0.60


def rule_block_coefficient(block_coefficient: float) -> float:
    """Block coefficient floored at 0.60 per IACS UR S11 Rev.10, S11.2.2.1.

    The block coefficient is the displaced volume over ``L * B * T``, so a
    value above 1.0 cannot describe a hull and is refused, as are boolean,
    non-finite and non-positive values.
    """
    block_coefficient = _s11_scalar("block_coefficient", block_coefficient)
    if block_coefficient <= 0.0:
        raise ValueError(
            f"block_coefficient must be finite and positive, got {block_coefficient!r}"
        )
    if block_coefficient > 1.0:
        raise ValueError(
            f"block_coefficient must not exceed 1.0 (volume / (L*B*T)), "
            f"got {block_coefficient!r}"
        )
    return max(block_coefficient, MIN_RULE_BLOCK_COEFFICIENT)


def bending_distribution_factor(x_over_l: float) -> float:
    """IACS UR S11 distribution factor M for the wave bending moment.

    Per UR S11 Rev.10 (Dec 2020), S11.2.2.1, Fig. 2: ``M = 0`` at the ends,
    ``M = 1.0`` between ``0.4 L`` and ``0.65 L`` from the aft end, linear
    between (``M = 2.5 x/L`` aft of ``0.4 L``; ``M = (1 - x/L)/0.35``
    forward of ``0.65 L``). ``x_over_l`` runs 0 (aft end of L) to 1.
    """
    xi = _s11_scalar("x_over_l", x_over_l)
    if not (0.0 <= xi <= 1.0):
        raise ValueError("x_over_l must lie in [0, 1]")
    if xi < 0.4:
        return xi / 0.4
    if xi <= 0.65:
        return 1.0
    return (1.0 - xi) / 0.35


@dataclass(frozen=True)
class WaveBendingMoment:
    """IACS UR S11 vertical wave bending moment amidships (kN·m)."""

    hogging_kn_m: float        # positive
    sagging_kn_m: float        # negative
    wave_coefficient: float
    code_reference: str = CODE_REFERENCE
    # NA-09: False when L is outside the UR S11 range (90-500 m); the moment
    # is then an extrapolation and is not a rule value.
    length_applicable: bool = True


def wave_bending_moment(length_m: float, beam_m: float,
                        block_coefficient: float, *,
                        require_rule_length: bool = False) -> WaveBendingMoment:
    """IACS UR S11 vertical wave bending moment amidships.

    Per UR S11 Rev.10 (Dec 2020), S11.2.2.1 (amidships, distribution factor M = 1):
    ``M_hog = +190 * C * L^2 * B * Cb * 1e-3`` (kN·m) and
    ``M_sag = -110 * C * L^2 * B * (Cb + 0.7) * 1e-3`` (kN·m), with
    ``Cb >= 0.6`` (rule floor, applied here). Values along the length follow
    from :func:`bending_distribution_factor`.

    Worked case (pinned in ``tests/naval_architecture``): L 200 m, B 32 m,
    Cb 0.80 gives C 9.75, M_hog 1,896,960 kN·m and M_sag -2,059,200 kN·m.

    Args:
        length_m: Rule length L (m).
        beam_m: Moulded breadth B (m).
        block_coefficient: Block coefficient Cb (-), in (0, 1].
        require_rule_length: When True, a rule length outside the UR S11
            range (90-500 m) raises ``ValueError`` naming ``length_m``. When
            False (default) the moment is returned with
            ``length_applicable=False``.

    Raises:
        ValueError: If an input is boolean, non-finite or non-positive, if
            ``block_coefficient`` exceeds 1.0, or (with
            ``require_rule_length``) if ``length_m`` is outside 90-500 m.
    """
    if not isinstance(require_rule_length, bool):
        raise ValueError("require_rule_length must be boolean")
    length_m = _s11_scalar("length_m", length_m)
    beam_m = _s11_scalar("beam_m", beam_m)
    if beam_m <= 0.0:
        raise ValueError("beam_m must be positive")
    # NA-09: outside 90-500 m the result is flagged (length_applicable=False)
    # rather than raised, because the hull-girder screening workflow turns
    # that condition into a not_evaluated verdict with a reason. Callers that
    # need a rule value only (the MCP tool) pass require_rule_length=True.
    if require_rule_length:
        _require_wave_length_applicable(length_m)
    c = wave_coefficient(length_m)
    cb = rule_block_coefficient(block_coefficient)
    base = c * length_m ** 2 * beam_m
    if not isfinite(base):
        raise ValueError("beam_m is too large for the wave bending moment")
    hog = 0.19 * base * cb
    sag = -0.11 * base * (cb + 0.7)
    return WaveBendingMoment(hogging_kn_m=hog, sagging_kn_m=sag,
                             wave_coefficient=c,
                             length_applicable=wave_length_applicable(length_m))


# ---------------------------------------------------------------------------
# Wave shear force — IACS UR S11
# ---------------------------------------------------------------------------
def shear_distribution_factor_f1(x_over_l: float,
                                 block_coefficient: float) -> float:
    """IACS UR S11 distribution factor F1 (positive wave shear force).

    Per UR S11 Rev.10 (Dec 2020), S11.2.2.2, Fig. 3 (x from the aft end of L):
    0 at the ends; ``1.59 Cb / (Cb + 0.7)`` between ``0.2 L`` and ``0.3 L``;
    0.7 between ``0.4 L`` and ``0.6 L``; 1.0 between ``0.7 L`` and
    ``0.85 L``; linear between. ``Cb >= 0.6`` (rule floor, applied here).
    """
    cb = rule_block_coefficient(block_coefficient)
    a = 1.59 * cb / (cb + 0.7)
    return _piecewise_linear(
        x_over_l,
        ((0.0, 0.0), (0.2, a), (0.3, a), (0.4, 0.7), (0.6, 0.7),
         (0.7, 1.0), (0.85, 1.0), (1.0, 0.0)),
    )


def shear_distribution_factor_f2(x_over_l: float,
                                 block_coefficient: float) -> float:
    """IACS UR S11 distribution factor F2 (negative wave shear force).

    Per UR S11 Rev.10 (Dec 2020), S11.2.2.2, Fig. 4 (x from the aft end of L):
    0 at the ends; 0.92 between ``0.2 L`` and ``0.3 L``; 0.7 between
    ``0.4 L`` and ``0.6 L``; ``1.73 Cb / (Cb + 0.7)`` between ``0.7 L`` and
    ``0.85 L``; linear between. ``Cb >= 0.6`` (rule floor, applied here).
    """
    cb = rule_block_coefficient(block_coefficient)
    b = 1.73 * cb / (cb + 0.7)
    return _piecewise_linear(
        x_over_l,
        ((0.0, 0.0), (0.2, 0.92), (0.3, 0.92), (0.4, 0.7), (0.6, 0.7),
         (0.7, b), (0.85, b), (1.0, 0.0)),
    )


def _piecewise_linear(x: float, knots: tuple[tuple[float, float], ...]) -> float:
    x = _s11_scalar("x_over_l", x)
    if not (knots[0][0] <= x <= knots[-1][0]):
        raise ValueError("x_over_l must lie in [0, 1]")
    for (x0, y0), (x1, y1) in zip(knots, knots[1:]):
        if x == x1:
            return y1
        if x < x1:
            return y0 + (y1 - y0) * (x - x0) / (x1 - x0)
    return knots[-1][1]  # pragma: no cover - unreachable by construction


@dataclass(frozen=True)
class WaveShearForce:
    """IACS UR S11 vertical wave shear force at one section (kN)."""

    positive_kn: float         # >= 0 (F1 applied)
    negative_kn: float         # <= 0 (F2 applied)
    f1: float
    f2: float
    wave_coefficient: float
    code_reference: str = CODE_REFERENCE


def wave_shear_force(length_m: float, beam_m: float, block_coefficient: float,
                     x_over_l: float) -> WaveShearForce:
    """IACS UR S11 vertical wave shear force at position ``x_over_l``.

    Per UR S11 Rev.10 (Dec 2020), S11.2.2.2:
    ``F_wv(+) = +0.30 * F1 * C * L * B * (Cb + 0.7)`` (kN) and
    ``F_wv(-) = -0.30 * F2 * C * L * B * (Cb + 0.7)`` (kN), with the
    distribution factors of Figs. 3 and 4
    (:func:`shear_distribution_factor_f1` / ``_f2``) and ``Cb >= 0.6``
    (rule floor, applied here). ``x_over_l`` runs 0 (aft end of L) to 1.
    """
    length_m = _s11_scalar("length_m", length_m)
    beam_m = _s11_scalar("beam_m", beam_m)
    if beam_m <= 0.0:
        raise ValueError("beam_m must be finite and positive")
    _require_wave_length_applicable(length_m)
    c = wave_coefficient(length_m)
    cb = rule_block_coefficient(block_coefficient)
    base = 0.30 * c * length_m * beam_m * (cb + 0.7)
    f1 = shear_distribution_factor_f1(x_over_l, cb)
    f2 = shear_distribution_factor_f2(x_over_l, cb)
    if not isfinite(base * max(f1, f2)):
        raise ValueError("beam_m is too large for the wave shear force")
    return WaveShearForce(
        positive_kn=base * f1, negative_kn=-base * f2, f1=f1, f2=f2,
        wave_coefficient=c,
    )


# ---------------------------------------------------------------------------
# Combined still-water + wave envelope
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class CombinedEnvelope:
    """Combined still-water + wave bending-moment envelope (kN·m)."""

    hogging_kn_m: float        # positive (M_sw,hog + M_wv,hog)
    sagging_kn_m: float        # negative (M_sw,sag + M_wv,sag)


def combined_bending_moment(
    msw_hogging_kn_m: float, msw_sagging_kn_m: float, wave: WaveBendingMoment,
) -> CombinedEnvelope:
    """Combine still-water (signed) with the S11 wave moment, per condition.

    Hogging adds positive still-water + positive wave; sagging adds the
    (negative) still-water sag + the (negative) wave sag.
    """
    # NA-10: the still-water envelope must be ordered. A sagging extreme above
    # the hogging extreme (for example a positive sag entered with the sign
    # reversed) would shrink the sagging envelope. A ship that hogs in every
    # still-water condition has a positive sagging extreme and is accepted.
    # NA-09: the envelope carries no applicability flag, so a wave moment
    # extrapolated outside the rule length range is refused here.
    if not wave.length_applicable:
        lo, hi = WAVE_LENGTH_RANGE_M
        raise ValueError(
            "the wave bending moment is an extrapolation outside the IACS UR S11 "
            f"rule length range ({lo:g}-{hi:g} m); the envelope is not evaluated"
        )
    if not isfinite(msw_hogging_kn_m):
        raise ValueError("msw_hogging_kn_m must be finite")
    if not isfinite(msw_sagging_kn_m):
        raise ValueError("msw_sagging_kn_m must be finite")
    if msw_sagging_kn_m > msw_hogging_kn_m:
        raise ValueError(
            "msw_sagging_kn_m must not exceed msw_hogging_kn_m "
            f"({msw_sagging_kn_m:g} > {msw_hogging_kn_m:g}); hogging is positive"
        )
    return CombinedEnvelope(
        hogging_kn_m=msw_hogging_kn_m + wave.hogging_kn_m,
        sagging_kn_m=msw_sagging_kn_m + wave.sagging_kn_m,
    )


# ---------------------------------------------------------------------------
# Material factor / permissible stress
# ---------------------------------------------------------------------------
def material_factor_k(yield_mpa: float) -> float:
    """IACS material factor ``k`` for a specified minimum yield (MPa).

    Use the lower listed grade between 235, 315, 355 and 390 MPa.
    Values outside the tabulated range require separate approval.
    """
    yield_mpa = _s11_scalar("yield_mpa", yield_mpa)
    reached = [grade for grade in _MATERIAL_FACTOR_K if grade <= yield_mpa]
    if yield_mpa > max(_MATERIAL_FACTOR_K):
        raise ValueError("yield_mpa must be finite and <= 390 MPa without an approved factor (UR S4 Rev.4)")
    if not reached:
        raise ValueError(
            f"yield_mpa must be finite and at least {min(_MATERIAL_FACTOR_K)} MPa; "
            f"no material factor is tabulated for {yield_mpa:g}"
        )
    return _MATERIAL_FACTOR_K[max(reached)]


def permissible_stress(yield_mpa: float) -> float:
    """IACS permissible hull-girder bending stress ``175 / k`` (MPa).

    Per UR S11 Rev.10 (Dec 2020), S11.3.1.1.
    """
    return _SIGMA_PERM_NUMERATOR / material_factor_k(yield_mpa)


# ---------------------------------------------------------------------------
# Section-modulus (yield) check
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class SectionModulusCheck:
    """Hull-girder bending-stress (yield) utilisation."""

    stress_mpa: float
    permissible_mpa: float
    utilization: float
    passes: bool
    code_reference: str = CODE_REFERENCE


def bending_stress_mpa(moment_kn_m: float, section_modulus_m3: float) -> float:
    """Hull-girder bending stress (MPa) for a moment (kN·m) and Z (m^3)."""
    moment_kn_m = _s11_scalar("moment_kn_m", moment_kn_m)
    section_modulus_m3 = _s11_scalar("section_modulus_m3", section_modulus_m3)
    if section_modulus_m3 <= 0.0:
        raise ValueError("section_modulus_m3 must be finite and positive")
    return abs(moment_kn_m) / (section_modulus_m3 * _KNM_PER_MPA_M3)


def required_section_modulus_m3(
    moment_kn_m: float, allowable_stress_mpa: float,
) -> float:
    """Size an elastic bending section modulus from a caller-supplied allowable.

    From ``M = sigma * Z``, ``Z[m^3] = abs(M[kN*m]) / sigma[MPa] / 1e3``:
    the SI prefixes give ``1 kN*m = 1e3 N*m`` and ``1 MPa = 1e6 N/m^2``,
    so ``(kN*m) / MPa = 1e-3 m^3``. Signed moments use their magnitude;
    a zero moment returns zero after both inputs have been validated.

    This is elastic bending sizing only. The caller selects the allowable;
    no class-rule minimum, empirical factor, buckling, ultimate strength or
    combined-load verdict is supplied.

    Raises:
        ValueError: If either input is boolean or non-finite, or the allowable
            stress is nonpositive.
    """
    if isinstance(moment_kn_m, bool) or not isfinite(moment_kn_m):
        raise ValueError("moment_kn_m must be finite and not boolean")
    if (isinstance(allowable_stress_mpa, bool)
            or not isfinite(allowable_stress_mpa)
            or allowable_stress_mpa <= 0.0):
        raise ValueError("allowable_stress_mpa must be positive and finite, not boolean")
    return abs(moment_kn_m) / allowable_stress_mpa / _KNM_PER_MPA_M3


def section_modulus_check(
    moment_kn_m: float, section_modulus_m3: float, yield_mpa: float,
) -> SectionModulusCheck:
    """Yield check: bending stress vs the permissible ``175/k``."""
    sigma = bending_stress_mpa(moment_kn_m, section_modulus_m3)
    perm = permissible_stress(yield_mpa)
    return SectionModulusCheck(
        stress_mpa=sigma, permissible_mpa=perm,
        utilization=sigma / perm if perm > 0 else float("inf"),
        passes=bool(within_limit(sigma, perm)),
    )


# ---------------------------------------------------------------------------
# Hull-girder ultimate strength (simplified) — IACS UR S11A format
# ---------------------------------------------------------------------------
def hull_girder_ultimate_moment(
    section_modulus_m3: float, ultimate_stress_mpa: float,
) -> float:
    """Simplified hull-girder ultimate moment ``M_U = sigma_U * Z`` (kN·m).

    ``ultimate_stress_mpa`` is the buckling-reduced ultimate stress of the
    compression flange (e.g. the panel solver's ``critical_stress``).
    """
    # NA-10: a negative stress would become a positive capacity under abs().
    for name, value in (("section_modulus_m3", section_modulus_m3),
                        ("ultimate_stress_mpa", ultimate_stress_mpa)):
        if isinstance(value, bool) or not isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be finite and positive, got {value}")
    return ultimate_stress_mpa * section_modulus_m3 * _KNM_PER_MPA_M3


@dataclass(frozen=True)
class UltimateStrengthCheck:
    """IACS UR S11A hull-girder ultimate-strength utilisation."""

    design_moment_kn_m: float       # gamma_S*M_sw + gamma_W*M_wv
    ultimate_capacity_kn_m: float   # M_U
    factored_capacity_kn_m: float   # M_U / gamma_R
    utilization: float
    passes: bool
    gamma_s: float
    gamma_w: float
    gamma_r: float                  # gamma_M * gamma_DB unless supplied
    code_reference: str = CODE_REFERENCE
    condition: str = "hogging"


def ultimate_strength_check(
    msw_kn_m: float, mwv_kn_m: float, ultimate_moment_kn_m: float,
    *, gamma_s: float = _GAMMA_S, gamma_w: float = _GAMMA_W,
    gamma_r: float | None = None, condition: str = "hogging",
    gamma_m: float = _GAMMA_M, gamma_db: float | None = None,
) -> UltimateStrengthCheck:
    """IACS UR S11A check: ``gamma_S*M_sw + gamma_W*M_wv <= M_U / gamma_R``.

    Moments are magnitudes for the governing ``condition`` ("hogging" or
    "sagging"). ``gamma_R = gamma_M * gamma_DB`` (S11A.5.4): 1.05 x 1.15
    hogging, 1.05 x 1.0 sagging; pass ``gamma_db`` for an agreed lower
    hogging value, or ``gamma_r`` alone for a total resistance factor.
    Partial safety factors shall be finite and >= 1.0 (NA-10: a zero or
    negative factor removes or reverses the load term). An explicit total
    excludes a custom material factor. Factored capacity must be positive
    and large enough for normal floating-point precision.
    """
    if not isinstance(condition, str) or condition not in _GAMMA_DB:
        raise ValueError(f"condition must be 'hogging' or 'sagging', got {condition!r}")
    if gamma_r is not None and gamma_db is not None:
        raise ValueError("give gamma_r or gamma_db, not both")
    # Convert before taking magnitudes or multiplying fixed-width scalars.
    try:
        still = abs(finite("msw_kn_m", msw_kn_m))
        wave = abs(finite("mwv_kn_m", mwv_kn_m))
        capacity = abs(finite("ultimate_moment_kn_m", ultimate_moment_kn_m))
        gamma_s = finite("gamma_s", gamma_s)
        gamma_w = finite("gamma_w", gamma_w)
        gamma_m = finite("gamma_m", gamma_m)
        if gamma_r is not None and gamma_m != _GAMMA_M:
            raise ValueError("give gamma_r or a custom gamma_m, not both")
        gamma_db = _GAMMA_DB[condition] if gamma_db is None else finite("gamma_db", gamma_db)
        gamma_r = finite("gamma_r", gamma_m * gamma_db if gamma_r is None else gamma_r)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc

    for name, value in (("gamma_s", gamma_s), ("gamma_w", gamma_w),
                        ("gamma_m", gamma_m), ("gamma_db", gamma_db),
                        ("gamma_r", gamma_r)):
        if value < 1.0:
            raise ValueError(f"{name} must be >= 1.0, got {value}")
    design = finite("design_moment_kn_m", gamma_s * still + gamma_w * wave)
    factored_cap = capacity / gamma_r
    # Subnormal rounding can erase the resistance reduction entirely.
    if factored_cap < float_info.min:
        raise ValueError("ultimate_moment_kn_m / gamma_r is zero or too small to resolve")
    return UltimateStrengthCheck(
        design_moment_kn_m=design,
        ultimate_capacity_kn_m=capacity,
        factored_capacity_kn_m=factored_cap,
        utilization=finite("utilization", design / factored_cap),
        passes=bool(within_limit(design, factored_cap)),
        gamma_s=gamma_s, gamma_w=gamma_w, gamma_r=gamma_r, condition=condition,
    )


def compression_flange_ultimate_stress(panel, material) -> float:
    """Buckling-reduced ultimate compressive stress (MPa) of a hull flange.

    Thin wrapper over the validated DNV-RP-C201 stiffened-panel solver: returns
    the governing-mode ``critical_stress`` for use as ``sigma_U`` in
    :func:`hull_girder_ultimate_moment`.
    """
    from digitalmodel.structural.structural_analysis.panel_buckling import (
        StiffenedPanelBucklingAnalyzer,
    )

    analyzer = StiffenedPanelBucklingAnalyzer(material)
    # Probe at the material yield; critical_stress is the capacity (probe-independent).
    result = analyzer.check_panel(panel, sigma_x=material.yield_strength)
    return result.critical_stress
