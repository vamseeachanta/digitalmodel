"""S-lay bending strain, with the buckling check of API RP 1111 (2009) Section 4.3.2.2.

The bending strain in the sagbend and the overbend is pure geometry,
``D / (2 R)``. The strain that the pipe can take is not one number: Section
4.3.2.2, Equations (13) to (15), makes it depend on D/t, on the net external
pressure, on the ovality and on the bending safety factor that the designer
chooses. Without those inputs the check returns the strains and no verdict.

Earlier versions compared the strain with a fixed 0.5 % and cited Section 6.2.1.
That section is about platform safety systems, and the 2009 edition has no fixed
strain limit for installation. The fixed limit is removed.
"""
from __future__ import annotations

import math

from digitalmodel.common.limits import within_limit
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    _MANUFACTURING_FACTORS,
    _RHO_SW,
    API_EQ13_MAX_D_OVER_T,
    _api_factor,
    api_collapse_pressure,
    api_ovality_reduction_factor,
    api_water_pressure,
)
from digitalmodel.common import validate as _v

#: Largest D/t for Equation (13), API RP 1111 (2009) Section 4.3.2.2.
MAX_D_OVER_T: float = API_EQ13_MAX_D_OVER_T

_CHECK_INPUTS = (
    "t", "SMYS", "sagbend_depth", "overbend_depth", "ovality",
    "manufacturing", "strain_amplification", "bending_safety_factor",
)


def slay_sagbend_bending_strain(D: float, R_sagbend: float) -> float:
    """Nominal sagbend bending strain from geometry: epsilon = D / (2 R_sagbend).

    Args:
        D:          Outside diameter [m].
        R_sagbend:  Sagbend radius of curvature [m].

    Returns:
        Sagbend bending strain [-].
    """
    _v.positive("D", D)
    # NaN fails ``<= 0`` too, so test for a finite positive value instead.
    if not (math.isfinite(_v.real("R_sagbend", R_sagbend)) and R_sagbend > 0):
        raise ValueError(f"R_sagbend must be positive and finite, got {R_sagbend}")
    return D / (2.0 * R_sagbend)


def slay_overbend_bending_strain(D: float, R_overbend: float) -> float:
    """Nominal overbend bending strain over the stinger: epsilon = D / (2 R_overbend).

    Args:
        D:           Outside diameter [m].
        R_overbend:  Stinger radius of curvature [m].

    Returns:
        Overbend bending strain [-].
    """
    _v.positive("D", D)
    # NaN fails ``<= 0`` too, so test for a finite positive value instead.
    if not (math.isfinite(_v.real("R_overbend", R_overbend)) and R_overbend > 0):
        raise ValueError(f"R_overbend must be positive and finite, got {R_overbend}")
    return D / (2.0 * R_overbend)


def slay_allowable_bending_strain(
    D: float,
    t: float,
    SMYS: float,
    p_net: float,
    ovality: float,
    manufacturing: str,
    bending_safety_factor: float,
) -> dict[str, float]:
    """Allowable installation bending strain, API RP 1111 (2009) 4.3.2.2, Eq. (13) and (14).

    Equation (13) solved for the strain, divided by the safety factor::

        epsilon_allow = epsilon_b * (g - p_net / (f_c p_c)) / f_1

    with ``epsilon_b = t / (2 D)`` and ``g = 1 / (1 + 20 ovality)``. ``f_c`` is the
    value printed in the 2009 edition (0.7 seamless and ERW, 0.6 DSAW), as in
    ``api_combined_loading_external_check``. The May 2011 errata replaces it with
    ``f_c / g``, which never gives a lower allowable strain.

    Args:
        D:                      Outside diameter [m]. D/t at most 50.
        t:                      Wall thickness [m].
        SMYS:                   Specified minimum yield strength [MPa].
        p_net:                  External minus internal pressure [MPa], >= 0.
        ovality:                (Dmax - Dmin) / (Dmax + Dmin) [-].
        manufacturing:          "seamless", "ERW" or "DSAW".
        bending_safety_factor:  f_1, at least 1. The section suggests 2.0 and
                                leaves the choice to the designer.

    Returns:
        Dict with ``allowable_strain`` (0 when pressure alone uses the whole
        limit), ``epsilon_b``, ``pressure_ratio`` p_net / (f_c p_c) and ``g``.

    Raises:
        ValueError: If an input is not finite or outside its range.
    """
    D = _v.finite("D", D)
    t = _v.finite("t", t)
    SMYS = _v.finite("SMYS", SMYS)
    p_net = _v.finite("p_net", p_net)
    ovality = _v.finite("ovality", ovality)
    bending_safety_factor = _v.finite("bending_safety_factor", bending_safety_factor)
    if not 0.0 < 2.0 * t < D or SMYS <= 0.0:
        raise ValueError("bending check requires 0 < t < D/2 and SMYS > 0")
    if D / t > MAX_D_OVER_T * (1.0 + 1e-9):
        raise ValueError(f"D/t must not exceed {MAX_D_OVER_T:g}, the limit of Equation (13)")
    if p_net < 0.0 or ovality < 0.0:
        raise ValueError("p_net and ovality must not be negative")
    if bending_safety_factor < 1.0:
        raise ValueError("bending_safety_factor must be at least 1")
    f_c = _api_factor("manufacturing", manufacturing, _MANUFACTURING_FACTORS)
    g = api_ovality_reduction_factor(ovality)
    epsilon_b = t / (2.0 * D)
    pressure_ratio = p_net / (f_c * api_collapse_pressure(D=D, t=t, SMYS=SMYS))
    return {
        "allowable_strain": max(0.0, epsilon_b * (g - pressure_ratio) / bending_safety_factor),
        "epsilon_b": epsilon_b,
        "pressure_ratio": pressure_ratio,
        "g": g,
    }


def slay_bending_check(
    D: float,
    R_sagbend: float,
    R_overbend: float,
    *,
    t: float | None = None,
    SMYS: float | None = None,
    sagbend_depth: float | None = None,
    overbend_depth: float | None = None,
    ovality: float | None = None,
    manufacturing: str | None = None,
    strain_amplification: float | None = None,
    bending_safety_factor: float | None = None,
    rho_sw: float = _RHO_SW,
) -> dict[str, object]:
    """S-lay bending strains and, with its inputs, the check of API RP 1111 (2009) 4.3.2.2.

    The eight check inputs have no defaults and are given together or not at
    all. The pipe is taken as empty. Utilisation is Equation (13) with the
    strain multiplied by the safety factor::

        U = (f_1 SAF epsilon / epsilon_b + p_e / (f_c p_c)) / g  <= 1

    which is met exactly when SAF epsilon is at most the allowable strain.

    Args:
        D:                      Outside diameter [m].
        R_sagbend:              Sagbend radius of curvature [m].
        R_overbend:             Overbend (stinger) radius of curvature [m].
        t:                      Wall thickness [m].
        SMYS:                   Specified minimum yield strength [MPa].
        sagbend_depth:          Largest water depth in the sagbend [m].
        overbend_depth:         Largest water depth in the overbend [m]; 0 above water.
        ovality:                (Dmax - Dmin) / (Dmax + Dmin) [-].
        manufacturing:          "seamless", "ERW" or "DSAW".
        strain_amplification:   Strain amplification factor SAF of Eq. (17), at least 1.
        bending_safety_factor:  f_1 of Equation (14), at least 1.
        rho_sw:                 Seawater density [kg/m3]. Default 1025.

    Returns:
        Dict with ``sagbend_strain`` and ``overbend_strain`` (nominal). With the
        check inputs also ``pass``, ``utilization`` and, for each region,
        ``<region>_allowable_strain`` (on SAF times the nominal strain),
        ``<region>_pressure`` [MPa] and ``<region>_utilization``. Without them
        ``pass`` is None: no verdict is made.

    Raises:
        ValueError: If only part of the check inputs is given, or one is invalid.
    """
    _v.positive("D", D)
    _v.positive("rho_sw", rho_sw)
    strains = {
        "sagbend": slay_sagbend_bending_strain(D=D, R_sagbend=R_sagbend),
        "overbend": slay_overbend_bending_strain(D=D, R_overbend=R_overbend),
    }
    result: dict[str, object] = {f"{k}_strain": v for k, v in strains.items()}
    given = dict(zip(_CHECK_INPUTS, (
        t, SMYS, sagbend_depth, overbend_depth, ovality,
        manufacturing, strain_amplification, bending_safety_factor,
    )))
    missing = [name for name, value in given.items() if value is None]
    if len(missing) == len(given):
        return {"pass": None, **result}
    if missing:
        raise ValueError(f"the bending check also needs {', '.join(missing)}")
    # A bool is an int in Python: reject it rather than read True as 1.
    for name, value in given.items():
        if name != "manufacturing":
            _v.finite(name, value)
    if not (math.isfinite(strain_amplification) and strain_amplification >= 1.0):
        raise ValueError("strain_amplification must be at least 1")

    worst = 0.0
    for region, depth in (("sagbend", sagbend_depth), ("overbend", overbend_depth)):
        if not (math.isfinite(depth) and depth >= 0.0):
            raise ValueError(f"{region}_depth must be finite and not negative")
        p_e = api_water_pressure(depth=depth, rho_sw=rho_sw)
        limit = slay_allowable_bending_strain(
            D, t, SMYS, p_e, ovality, manufacturing, bending_safety_factor,
        )
        bending = bending_safety_factor * strain_amplification * strains[region] / limit["epsilon_b"]
        utilization = (bending + limit["pressure_ratio"]) / limit["g"]
        worst = max(worst, utilization)
        result[f"{region}_pressure"] = p_e
        result[f"{region}_allowable_strain"] = limit["allowable_strain"]
        result[f"{region}_utilization"] = utilization
    return {
        # A strain exactly at the limit passes; the tolerance covers rounding only.
        "pass": within_limit(worst, 1.0),
        "utilization": worst,
        **result,
    }
