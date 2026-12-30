"""
Environmental Correction Factors for Fatigue
=============================================

Correction factors to account for the effect of environment on fatigue
life.  Environments include:

- **Air** (baseline, factor = 1.0)
- **Seawater with cathodic protection (CP)** — reduced fatigue life
- **Seawater free corrosion** — significantly reduced life, no endurance limit
- **Temperature derating** — reduced allowable stress at elevated temperature
- **Splash zone / submerged / atmospheric** zone factors

All factors are applied as multipliers on the S-N curve intercept (log_a)
or as divisors on the allowable fatigue life.

Factors without a held source are named in ``assumptions`` of each result
(#4949): the splash-zone life factor 0.7, the seawater-CP endurance factor 0.9,
the marginal-potential penalty, the class-independent seawater-CP and
free-corrosion estimates, the modulus-ratio temperature approximation, and the
slope m = 3 assumed for the temperature life factor when
:func:`environment_correction` is not given the segment slope.
DNV-RP-C203 (October 2011) gives none of them: it states no splash-zone life
factor (its commentary to 2.4.9 describes the seawater-CP curve with a larger
DFF), and its Table 2-2 fatigue limit at 1e7 cycles equals the Table 2-1 value.
A fatigue location whose result rests on one of them is not reported as PASS
(:class:`~digitalmodel.fatigue.fatigue_reporting.FatigueCheckLocation`).

References
----------
- DNV-RP-C203 (October 2011), Section 2.4 — S-N curves in seawater; the free-corrosion
  conversion uses the 2011 Table 2-3 values (#2165); the 2021 edition was not checked
- DNV-RP-C203 (October 2011), Section 1.2.2 — temperature reduction above 100 °C
- API RP 2A-WSD (2014), Section 5.3 — Environmental effects
- NORSOK N-004 (2013), Annex C.2.6 — Environmental factors
"""

import math
from dataclasses import asdict
from typing import Optional, Union

import numpy as np
from pydantic import BaseModel, Field

from digitalmodel.citations import Citation
from digitalmodel.common.validate import finite, positive
from . import c203_sn_tables as c203


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------

class EnvironmentInput(BaseModel):
    """Input specification for environmental correction.

    Attributes
    ----------
    environment : str
        One of ``"air"``, ``"seawater_cp"``, ``"free_corrosion"``.
    zone : str
        Structural zone: ``"atmospheric"``, ``"splash"``, ``"submerged"``.
        Default ``"submerged"``.
    temperature : float
        Operating temperature (°C). Default 20.
    cp_potential : float
        Cathodic protection potential (mV vs Ag/AgCl). Default -800.
        Only relevant for ``"seawater_cp"``.
    detail_class : str, optional
        Table 2-1 welded detail class, required for free-corrosion S-N conversion.
    """
    environment: str = "air"
    zone: str = "submerged"
    temperature: float = 20.0
    cp_potential: float = -800.0
    detail_class: Optional[str] = None


class EnvironmentResult(BaseModel):
    """Result of environmental correction calculation.

    Attributes
    ----------
    life_factor : float
        Multiplier on fatigue life. < 1.0 means reduced life.
    log_a_adjustment : float
        Additive correction to log10(a) of the S-N curve. Above 100 °C it
        includes the temperature shift m log10(R_T) of Eq. (1.2.2).
    endurance_limit_factor : float
        Factor on the endurance limit (0 = no limit, 1 = full limit). Above
        100 °C it includes R_T.
    slope_change : bool
        Whether the SN curve changes to single-slope.
    description : str
        Human-readable description of the correction.
    assumptions : list[str]
        Factors in this result whose value has no held source (#4949). A
        PASS must not rest on them alone.

    All fields keep full precision: round only for display, after any
    utilisation or verdict is calculated (#5787 review round 2).
    """
    life_factor: float = 1.0
    log_a_adjustment: float = 0.0
    endurance_limit_factor: float = 1.0
    slope_change: bool = False
    description: str = ""
    assumptions: list[str] = Field(default_factory=list)


# Assumption texts (#4949). Each names the factor, its value and the missing
# source, so a report can show what a result rests on.
_SPLASH_ASSUMPTION = (
    "splash-zone life factor 0.7: source not established; DNV-RP-C203 "
    "(October 2011) gives no splash-zone life factor"
)
_CP_ENDURANCE_ASSUMPTION = (
    "seawater-CP endurance factor 0.9: source not established; DNV-RP-C203 "
    "(October 2011) Table 2-2 gives the same fatigue limit at 1e7 cycles as Table 2-1"
)
_CP_ESTIMATE_ASSUMPTION = (
    "seawater-CP class-independent estimate (log a -0.2, life x0.63): the B1/B2 "
    "shift of DNV-RP-C203 (October 2011) Table 2-2 applied to every class; "
    "C to W3 shift by -0.4"
)
_MARGINAL_CP_ASSUMPTION = (
    "marginal CP potential penalty (above -750 mV: life x0.8, log a -0.1): "
    "source not established"
)
_FREE_CORROSION_ASSUMPTION = (
    "free-corrosion class-independent estimate (life x0.33, log a -0.4): source "
    "not established; the curve conversion uses DNV-RP-C203 (October 2011) Table 2-3"
)
_TEMPERATURE_SLOPE_ASSUMPTION = (
    "temperature life factor R_T^3 assumes S-N slope m = 3: DNV-RP-C203 "
    "(October 2011) Eq. (1.2.2) gives R_T^m; the segment slope was not supplied"
)


# ---------------------------------------------------------------------------
# Zone factors
# ---------------------------------------------------------------------------

_ZONE_FACTORS = {
    # Zone: (life_factor, note)
    "atmospheric": (1.0, "Atmospheric zone — air conditions apply"),
    "splash":      (0.7, "Splash zone — severe corrosion, reduced life per DNV-RP-C203 Sec 2.4"),
    "submerged":   (1.0, "Submerged zone — use appropriate seawater S-N curve"),
}


def zone_factor(zone: str) -> float:
    """Return the fatigue life factor for a structural zone.

    The splash-zone value 0.7 has no held source (see the module docstring)
    and is reported as an assumption.

    Parameters
    ----------
    zone : str
        One of ``"atmospheric"``, ``"splash"``, ``"submerged"``.

    Returns
    -------
    float
        Life factor (≤ 1.0 for penalty zones).
    """
    zone_lower = zone.lower()
    if zone_lower in _ZONE_FACTORS:
        return _ZONE_FACTORS[zone_lower][0]
    raise ValueError(f"Unknown zone '{zone}'. Use 'atmospheric', 'splash', or 'submerged'.")


# ---------------------------------------------------------------------------
# Temperature derating
# ---------------------------------------------------------------------------

def temperature_derating_factor(
    temperature: float,
    standard: str = "DNV",
) -> float:
    """Temperature derating factor for fatigue.

    The DNV option is the DNV-RP-C203 (October 2011), section 1.2.2,
    Eq. (1.2.1) reduction factor
    R_T = 1.0376 - 0.239e-3 T - 1.372e-6 T^2 (T in °C) above 100°C, with
    no reduction at or below 100°C (#5787). The value is not rounded.

    The API option retains a linear modulus-ratio approximation,
    1 - 0.0008 (T - 100); its source is not established.

    Parameters
    ----------
    temperature : float
        Operating temperature (°C).
    standard : str
        ``"DNV"`` or ``"API"``. Default ``"DNV"``.

    Returns
    -------
    float
        Factor on allowable stress range (≤ 1.0 at elevated temperatures).
    """
    if temperature <= 100.0:
        return 1.0

    if standard.upper() == "DNV":
        # DNV-RP-C203 (October 2011), section 1.2.2, Eq. (1.2.1).
        t = temperature
        factor = 1.0376 - 0.239e-3 * t - 1.372e-6 * t * t
        if not factor > 0.0:
            raise ValueError("Temperature gives a nonpositive or undefined DNV factor")
        return factor

    elif standard.upper() == "API":
        # API RP 2A: similar to DNV, slightly more conservative
        E_ratio = 1.0 - 0.0008 * (temperature - 100.0)
        return round(max(E_ratio, 0.5), 4)

    else:
        raise ValueError(f"Unknown standard '{standard}'. Use 'DNV' or 'API'.")


# ---------------------------------------------------------------------------
# Seawater with cathodic protection
# ---------------------------------------------------------------------------

# Class-independent life estimate used by environment_correction().
_CP_LIFE_ESTIMATE = 0.63
_CP_LOG_A_ESTIMATE = -0.2
# Shift of log10(a) from Table 2-1 (air) to Table 2-2 (seawater with CP) by
# segment slope, DNV-RP-C203 (October 2011): B1/B2 (m = 4), C to W3 (m = 3)
# and the second segment (m = 5), which is common to both tables.
_CP_LOG_A_SHIFT = {3.0: -0.4, 4.0: -0.2, 5.0: 0.0}


# ---------------------------------------------------------------------------
# Main environment correction
# ---------------------------------------------------------------------------

def _environment_temperature_factor(inp: EnvironmentInput) -> float:
    # DNV-RP-C203 (October 2011), Eq. (1.2.1), for every environment (#5787).
    return temperature_derating_factor(inp.temperature, standard="DNV")


def environment_correction(
    inp: EnvironmentInput,
    m: Optional[float] = None,
) -> EnvironmentResult:
    """Calculate comprehensive environmental correction factors.

    Combines environment type, zone, and temperature effects into
    a single set of correction factors. The temperature factor is the
    DNV-RP-C203 (October 2011), section 1.2.2 equation for every
    environment. No upper temperature validity bound is enforced; only a
    positive, defined equation result is required.
    This check does not establish applicability at high temperatures.

    Above 100°C the temperature correction of Eq. (1.2.2) is in every
    field: the life factor includes R_T^m, the life ratio at fixed stress;
    ``log_a_adjustment`` includes m log10(R_T); ``endurance_limit_factor``
    includes R_T. Apply the result to an ambient curve once and do not
    derate it again. Free corrosion uses its single slope m = 3. For
    air and seawater-CP, give the slope of the S-N segment in use; without
    it the factor is R_T^3 and the result lists that slope as an assumption,
    so a PASS cannot rest on it (#5787).

    Parameters
    ----------
    inp : EnvironmentInput
    m : float, optional
        Positive inverse slope m of the S-N segment, N = a / S^m, for the
        temperature life factor (air and seawater-CP); for example 3 or 5,
        not the negative regression slope of log N on log S. A supplied
        value must be finite and positive, or ``ValueError`` is raised: a
        signed slope would turn the temperature penalty into a gain (#5787
        review round 3). Ignored for free corrosion.

    Returns
    -------
    EnvironmentResult
    """
    env = inp.environment.lower()
    zone = inp.zone.lower()
    assumptions: list[str] = []
    if m is not None and env != "free_corrosion":
        # N = a / S^m needs m > 0; -3 would give R_T^-3 > 1 (#5787 r3).
        m = positive("m", m)

    # Base environment correction
    if env == "air":
        life_f = 1.0
        log_a_adj = 0.0
        el_factor = 1.0
        slope_chg = False
        desc = "In-air baseline"

    elif env == "seawater_cp":
        # DNV-RP-C203 Table 2-2: seawater with CP
        # log_a reduced by 0.2–0.4 depending on curve class
        # Class-independent estimate, equal to the B1/B2 shift. It overstates
        # life for C to W3; apply_environment_to_sn uses the tabulated shift.
        life_f = _CP_LIFE_ESTIMATE
        log_a_adj = _CP_LOG_A_ESTIMATE
        el_factor = 0.9  # reduced endurance limit; no source (#4949)
        slope_chg = False
        assumptions += [_CP_ESTIMATE_ASSUMPTION, _CP_ENDURANCE_ASSUMPTION]

        # Check CP potential
        if finite("cp_potential", inp.cp_potential) > -750:
            # Insufficient CP — closer to free corrosion
            life_f *= 0.8
            log_a_adj -= 0.1
            assumptions.append(_MARGINAL_CP_ASSUMPTION)
            desc = "Seawater with CP (potential above -750 mV — marginal protection)"
        else:
            desc = "Seawater with cathodic protection"

    elif env == "free_corrosion":
        # DNV-RP-C203 (2011) Table 2-3: free corrosion (Table 2-4 in the 2021
        # layout, whose values were not checked)
        # Single slope, no endurance limit
        life_f = 0.33  # roughly factor 3 on life vs CP, factor 10 vs air
        log_a_adj = -0.4  # Class-independent estimate. Curve conversion uses Table 2-3.
        el_factor = 0.0  # no endurance limit
        slope_chg = True
        desc = "Seawater free corrosion (single slope, no endurance limit)"
        assumptions.append(_FREE_CORROSION_ASSUMPTION)

    else:
        raise ValueError(
            f"Unknown environment '{env}'. "
            "Use 'air', 'seawater_cp', or 'free_corrosion'."
        )

    # Zone correction
    z_factor = zone_factor(zone)
    life_f *= z_factor
    if z_factor < 1.0:
        desc += f"; {zone} zone penalty (×{z_factor})"
        assumptions.append(_SPLASH_ASSUMPTION)

    # Temperature derating: Eq. (1.2.2) scales stress by R_T, so life at a
    # fixed stress scales by R_T^m with the slope of the segment in use.
    t_factor = _environment_temperature_factor(inp)
    if t_factor < 1.0:
        if env == "free_corrosion":
            slope = c203.M_FREE_CORROSION
        elif m is None:
            slope = 3.0
            assumptions.append(_TEMPERATURE_SLOPE_ASSUMPTION)
        else:
            slope = float(m)
        life_f *= t_factor ** slope
        log_a_adj += slope * math.log10(t_factor)
        el_factor *= t_factor
        desc += (f"; temperature derating at {inp.temperature}°C "
                 f"(stress ×{t_factor:.4f}, life ×R_T^{slope:g}; "
                 "already in log_a_adjustment and endurance_limit_factor)")

    # Full precision: rounding here could turn a utilisation above 1 into a
    # PASS (#5787 review round 2). Round only for display.
    return EnvironmentResult(
        life_factor=life_f,
        log_a_adjustment=log_a_adj,
        endurance_limit_factor=el_factor,
        slope_change=slope_chg,
        description=desc,
        assumptions=assumptions,
    )


# ---------------------------------------------------------------------------
# Convenience: apply correction to S-N parameters
# ---------------------------------------------------------------------------

def apply_environment_to_sn(
    log_a: float,
    m: float,
    endurance_limit: Optional[float],
    inp: EnvironmentInput,
) -> dict:
    """Apply environmental correction to S-N curve parameters.

    Parameters
    ----------
    log_a : float
        log10(a) intercept of the S-N curve. For free corrosion, the
        intercept and slope must identify a DNV-RP-C203 (October 2011)
        Table 2-1 air segment for the supplied detail class.
    m : float
        Positive inverse slope m of the S-N segment, N = a / S^m (for
        example 3 or 5, not the negative regression slope). For air and
        seawater-CP a nonpositive or nonfinite value raises ``ValueError``.
    endurance_limit : float or None
        CAFL in MPa (None if no limit).
    inp : EnvironmentInput

    Returns
    -------
    dict
        Free-corrosion results report the class-independent environmental
        estimate as ``legacy_life_factor_estimate``. Calculate the curve life
        ratio from the two S-N equations at the stress range of interest.
        ``assumptions`` lists the factors without a held source that this
        curve uses (#4949): the class-independent seawater-CP estimate only
        when no tabulated shift applies, the endurance factor only when an
        endurance limit is given.

    Notes
    -----
    Seawater with CP uses the Table 2-1 to Table 2-2 shift of the segment
    slope: -0.4 for m = 3, -0.2 for m = 4 and 0 for m = 5. Other slopes keep
    the class-independent -0.2 estimate.

    The temperature factor R_T is the DNV-RP-C203 (October 2011), section
    1.2.2 equation. Every environment applies it to the returned curve once,
    by Eq. (1.2.2): ``log_a`` falls by m log10(1/R_T) with the slope of the
    returned segment, and the endurance limit is multiplied by R_T (#5787).
    For air and seawater-CP these are the ``log_a_adjustment`` and
    ``endurance_limit_factor`` of :func:`environment_correction` with the
    same slope, consumed here once. Returned values keep full precision;
    round them only for display.
    For air and seawater-CP, ``life_factor`` includes the temperature life
    ratio R_T^m at a fixed stress on the segment, besides the environment and
    zone factors. The zone and temperature ratios and the tabulated CP shift are already
    in the returned ``log_a``: do not apply them again to a life computed from
    the returned curve.
    No upper temperature validity bound is enforced; a positive equation
    result alone does not establish that the standard applies at the
    supplied temperature.
    """
    log_a = finite("log_a", log_a)
    if endurance_limit is not None:
        endurance_limit = positive("endurance_limit", endurance_limit)
    free_corrosion = inp.environment.lower() == "free_corrosion"
    if not free_corrosion:
        # Checked before any factor: a signed slope would raise life (#5787 r3).
        m = positive("m", m)
    # The segment slope sets the temperature life ratio R_T^m (Eq. (1.2.2)).
    result = environment_correction(inp, None if free_corrosion else m)
    life_factor = result.life_factor
    factor_key = "life_factor"
    assumptions = list(result.assumptions)
    t_factor = _environment_temperature_factor(inp)
    description = result.description

    if free_corrosion:
        detail = inp.detail_class
        if detail not in c203.FREE_CORROSION:
            raise ValueError("Free-corrosion conversion requires a supported Table 2-3 detail class")
        air = c203.BILINEAR[detail]
        # Allow the rounding error of a float32 air intercept.
        tolerance = np.finfo(np.float32).eps / 2
        if not ((m == air.m1 and math.isclose(log_a, air.log_a1_air, rel_tol=tolerance))
                or (m == air.m2 and math.isclose(log_a, air.log_a2, rel_tol=tolerance))):
            raise ValueError(f"Expected a Table 2-1 air intercept and slope for {detail}")
        new_log_a = c203.FREE_CORROSION[detail].log_a
        m = c203.M_FREE_CORROSION
        # Eq. (1.2.2) uses the slope of the free-corrosion curve.
        new_log_a += m * math.log10(t_factor)
        factor_key = "legacy_life_factor_estimate"
    else:
        adjustment = result.log_a_adjustment
        shift = _CP_LOG_A_SHIFT.get(float(m))
        if inp.environment.lower() == "seawater_cp" and shift is not None:
            adjustment += shift - _CP_LOG_A_ESTIMATE
            life_factor = life_factor / _CP_LIFE_ESTIMATE * 10**shift
            assumptions.remove(_CP_ESTIMATE_ASSUMPTION)
        # The result already holds Eq. (1.2.2) for this segment slope.
        new_log_a = log_a + adjustment
        if t_factor < 1.0:
            description += "; R_T^m is in log_a: do not apply it again"

    new_log_a += math.log10(zone_factor(inp.zone.lower()))
    if endurance_limit is not None:
        # The factor includes R_T: the curve stress falls by R_T at every life.
        new_el = endurance_limit * result.endurance_limit_factor
        if result.endurance_limit_factor <= 0:
            new_el = None
    else:
        new_el = None
    if endurance_limit is None and _CP_ENDURANCE_ASSUMPTION in assumptions:
        assumptions.remove(_CP_ENDURANCE_ASSUMPTION)

    curve = {
        "log_a": new_log_a,
        "m": m,
        "endurance_limit": new_el,
        "environment": inp.environment,
        factor_key: life_factor,
        "description": description,
        "assumptions": assumptions,
    }
    if inp.environment.lower() == "free_corrosion" and inp.temperature > 100.0:
        curve["citations"] = [asdict(Citation(
            code_id="DNV-RP-C203", publisher="DNV", revision="2011-10",
            section="1.2.2, equations (1.2.1) and (1.2.2)",
            wiki_path="wikis/marine-engineering/wiki/papers/"
                      "dnv-rp-c203-2011-fatigue-design-of-offshore-steel-structure.md",
        ))]
    return curve
