"""
One-call API RP 2A-WSD member check from forces and moments (issue #1643).

Converts member forces to stresses and runs every check in
:mod:`.member_checks`: Sec. 3.2.1 or 3.2.2 (axial), 3.2.3 (bending),
3.2.4 (beam and torsional shear), 3.3.1/3.3.2 (combined) and
3.2.5, 3.3.3, 3.3.4 (hydrostatic).  Units: kips, inches, ksi.
:func:`api_5l_fy_ksi` gives Fy for an API 5L grade (X65 = 65.267 ksi).
"""

from typing import Dict, Optional

import numpy as np

from digitalmodel.common import validate as _validate
from digitalmodel.materials import grades as _grades

from .member_checks import (
    MemberCheckResult,
    MemberLoads,
    TubularSection,
    _governing,
    beam_shear_uc,
    member_checks,
    torsional_shear_uc,
)


def api_5l_fy_ksi(grade: str) -> float:
    """
    Yield strength Fy (ksi) of an API 5L line-pipe grade for :func:`api_rp2a_check`.

    Fy is the SMYS held in :mod:`digitalmodel.materials.grades` (SI minimum,
    the registry cites API 5L 46th ed. Table 6/7), converted at
    145.0377 psi/MPa: X65 (L450) gives 450 MPa = 65.267 ksi.  This is not the
    grade number (65 ksi) used by older editions.

    Accepted domain: ``grade`` is text naming an API 5L grade by its API name
    or ISO 3183 name, any case (``"X65"``, ``"x65"``, ``"L450"``).  Non-text
    values (None, booleans, numbers, bytes, NaN, complex, masked, timedelta,
    datetime) raise TypeError; unknown or non-API 5L grade names raise
    ValueError.
    """
    if not isinstance(grade, str):
        raise TypeError(f"grade must be text, got {type(grade).__name__}")
    try:
        g = _grades.get(grade)
    except KeyError:
        raise ValueError(f"unknown API 5L grade: {grade!r}") from None
    if g.standard != "API 5L":
        raise ValueError(f"{grade!r} is a {g.standard} grade, not an API 5L grade")
    return g.smys_psi / 1000.0


def api_rp2a_check(
    D: float,
    t: float,
    Fy: float,
    P: float,
    M: float,
    V: float = 0.0,
    Mt: float = 0.0,
    *,
    E: float = 29_000.0,
    effective_length: float = 0.0,
    Cm: float = 0.85,
    hydrostatic_pressure: Optional[float] = None,
    unstiffened_length: Optional[float] = None,
    one_third_increase: bool = False,
    sf_axial_compression: Optional[float] = None,
) -> Dict[str, MemberCheckResult]:
    """
    Run all API RP 2A-WSD member checks for a tubular from its forces.

    fa = |P| / A, fb = M / S with A = pi/4 (D^2 - (D - 2t)^2) and
    S = pi/32 (D^4 - (D - 2t)^4) / D.  P > 0 is tension; P <= 0 runs the
    compression checks (Sec. 3.2.2, 3.3.1).  The result maps each check
    name to its :class:`MemberCheckResult`, plus ``beam_shear``,
    ``torsional_shear`` and ``governing`` (highest failing UC, else the
    first NOT_EVALUATED check, else the highest UC).

    Accepted domain: D, t, Fy, E real, finite and positive, t < D/2,
    D/t <= 300; P real and finite (kips); M (resultant bending moment,
    kip-in), V (kips), Mt (kip-in), effective_length (kL, in) and Cm real,
    finite and >= 0; hydrostatic_pressure (ksi) None (not stated) or
    finite and >= 0; unstiffened_length and sf_axial_compression None or
    finite and positive.  Python, NumPy (integer or float, 0-d arrays),
    Fraction and Decimal values are used as floats; booleans, NaN, inf,
    complex, masked entries, timedelta, datetime and text are refused.
    ``one_third_increase`` must be a bool.
    """
    D = _validate.positive("D", D)
    t = _validate.positive("t", t)
    Fy = _validate.positive("Fy", Fy)
    E = _validate.positive("E", E)
    P = _validate.finite("P", P)
    M = _validate.non_negative("M", M)
    V = _validate.non_negative("V", V)
    Mt = _validate.non_negative("Mt", Mt)
    effective_length = _validate.non_negative("effective_length", effective_length)
    Cm = _validate.non_negative("Cm", Cm)
    if hydrostatic_pressure is not None:
        hydrostatic_pressure = _validate.non_negative(
            "hydrostatic_pressure", hydrostatic_pressure
        )
    if unstiffened_length is not None:
        unstiffened_length = _validate.positive("unstiffened_length", unstiffened_length)
    if sf_axial_compression is not None:
        sf_axial_compression = _validate.positive(
            "sf_axial_compression", sf_axial_compression
        )
    if not isinstance(one_third_increase, (bool, np.bool_)):
        raise TypeError("one_third_increase must be a bool")

    section = TubularSection(D, t, Fy, E, effective_length)
    loads = MemberLoads(
        fa=abs(P) / section.cross_sectional_area,
        fb=M / section.section_modulus,
        Cm=Cm,
        is_tension=P > 0.0,
        hydrostatic_pressure=hydrostatic_pressure,
        unstiffened_length=unstiffened_length,
        one_third_increase=bool(one_third_increase),
        sf_axial_compression=sf_axial_compression,
    )
    results = member_checks(section, loads)
    del results["governing"]
    results["beam_shear"] = beam_shear_uc(section, V)
    results["torsional_shear"] = torsional_shear_uc(section, Mt)
    results["governing"] = _governing(results)
    return results
