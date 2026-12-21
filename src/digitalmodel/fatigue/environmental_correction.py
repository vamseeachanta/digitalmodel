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
free-corrosion estimates, and the modulus-ratio temperature approximation.
DNV-RP-C203 (October 2011) gives none of them: it states no splash-zone life
factor (its commentary to 2.4.9 describes the seawater-CP curve with a larger
DFF), and its Table 2-2 fatigue limit at 1e7 cycles equals the Table 2-1 value.
A fatigue location whose result rests on one of them is not reported as PASS
(:class:`~digitalmodel.fatigue.fatigue_reporting.FatigueCheckLocation`).

References
----------
- DNV-RP-C203 (October 2011), Section 2.4 — S-N curves in seawater; the free-corrosion
  conversion uses the 2011 Table 2-3 values (#2165); the 2021 edition was not checked
- DNV-RP-C203 (October 2011), Section 1.2.2 — free-corrosion temperature reduction
- API RP 2A-WSD (2014), Section 5.3 — Environmental effects
- NORSOK N-004 (2013), Annex C.2.6 — Environmental factors
"""

import math
from dataclasses import asdict
from typing import Optional, Union

import numpy as np
from pydantic import BaseModel, Field

from digitalmodel.citations import Citation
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
        Additive correction to log10(a) of the S-N curve.
    endurance_limit_factor : float
        Factor on the endurance limit (0 = no limit, 1 = full limit).
    slope_change : bool
        Whether the SN curve changes to single-slope.
    description : str
        Human-readable description of the correction.
    assumptions : list[str]
        Factors in this result whose value has no held source (#4949). A
        PASS must not rest on them alone.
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
_TEMPERATURE_ASSUMPTION = (
    "temperature derating above 100 C (modulus ratio 1 - 0.0007 per C beyond "
    "100 C, life x factor^3 for m = 3): source not established; not DNV-RP-C203 "
    "(October 2011) section 1.2.2"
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

    DNV-RP-C203 (2021), Section 2.4.3.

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

    The DNV option retains a linear modulus-ratio approximation above
    100°C, with no reduction at or below 100°C. It is not the equation in
    DNV-RP-C203 (October 2011), section 1.2.2. Only the free-corrosion
    conversion in :func:`apply_environment_to_sn` uses that equation.

    API RP 2A Section 5.3: Similar approach, using ASME yield/UTS derating.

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
        # Legacy approximation: linear reduction in E beyond 100°C
        # E(T)/E(20) approximation for carbon steel
        # At 200°C: ~0.95, at 300°C: ~0.88, at 400°C: ~0.79
        E_ratio = 1.0 - 0.0007 * (temperature - 100.0)
        return round(max(E_ratio, 0.5), 4)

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
    if inp.environment.lower() != "free_corrosion":
        return temperature_derating_factor(inp.temperature, standard="DNV")
    t = inp.temperature
    if t <= 100.0:
        return 1.0
    # DNV-RP-C203 (October 2011), Eq. (1.2.1); used here for free corrosion only.
    factor = 1.0376 - 0.239e-3 * t - 1.372e-6 * t * t
    if not factor > 0.0:
        raise ValueError("Free-corrosion temperature gives a nonpositive or undefined DNV factor")
    return factor


def environment_correction(
    inp: EnvironmentInput,
) -> EnvironmentResult:
    """Calculate comprehensive environmental correction factors.

    Combines environment type, zone, and temperature effects into
    a single set of correction factors. Only free corrosion uses the
    DNV-RP-C203 (October 2011), section 1.2.2 temperature equation;
    air and seawater-CP retain :func:`temperature_derating_factor`'s
    approximation. No upper temperature validity bound is enforced for
    free corrosion; only a positive, defined equation result is required.
    This check does not establish applicability at high temperatures.

    Parameters
    ----------
    inp : EnvironmentInput

    Returns
    -------
    EnvironmentResult
    """
    env = inp.environment.lower()
    zone = inp.zone.lower()
    assumptions: list[str] = []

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
        if inp.cp_potential > -750:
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

    # Temperature derating
    t_factor = _environment_temperature_factor(inp)
    if t_factor < 1.0:
        # Temperature affects allowable stress range, hence life as S^m
        life_f *= t_factor ** 3.0  # assuming m=3
        desc += f"; temperature derating at {inp.temperature}°C (×{t_factor})"
        if env != "free_corrosion":
            assumptions.append(_TEMPERATURE_ASSUMPTION)

    return EnvironmentResult(
        life_factor=round(life_f, 4),
        log_a_adjustment=round(log_a_adj, 3),
        endurance_limit_factor=round(el_factor, 3),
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
        Slope of the S-N curve.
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

    Only free corrosion uses the DNV-RP-C203 (October 2011), section 1.2.2
    temperature equation. For air and seawater-CP the returned ``log_a``
    has no temperature reduction; the modulus approximation is applied only
    to ``life_factor``. Against section 1.2.2, that approximation is slightly
    conservative from 100°C to about 235°C and unconservative above.
    No upper temperature validity bound is enforced for
    free corrosion; a positive equation result alone does not establish
    that the standard applies at the supplied temperature.
    """
    result = environment_correction(inp)
    factor_key = "life_factor"
    life_factor = result.life_factor
    assumptions = list(result.assumptions)

    if inp.environment.lower() == "free_corrosion":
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
        new_log_a += m * math.log10(_environment_temperature_factor(inp))
        factor_key = "legacy_life_factor_estimate"
    else:
        adjustment = result.log_a_adjustment
        shift = _CP_LOG_A_SHIFT.get(float(m))
        if inp.environment.lower() == "seawater_cp" and shift is not None:
            adjustment += shift - _CP_LOG_A_ESTIMATE
            life_factor = round(life_factor / _CP_LIFE_ESTIMATE * 10**shift, 4)
            assumptions.remove(_CP_ESTIMATE_ASSUMPTION)
        new_log_a = round(log_a + adjustment, 4)

    if endurance_limit is not None:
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
        "endurance_limit": round(new_el, 2) if new_el is not None else None,
        "environment": inp.environment,
        factor_key: life_factor,
        "description": result.description,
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
