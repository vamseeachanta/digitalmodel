"""Plate, weld and common-geometry SCFs re-exported by scf_library.

The cruciform, fillet-toe and groove SCFs have no held source for their
formulas (#4949). They return :class:`AssumedSCF`, a float that names the
assumption in ``assumptions``; a fatigue location that rests on one is not
reported as PASS (:class:`~digitalmodel.fatigue.fatigue_reporting.FatigueCheckLocation`).
"""

import math
from numbers import Integral

from pydantic import BaseModel
from digitalmodel.common import validate as _v


def _dimension(name, value, check=_v.finite):
    """Reject non-real inputs before evaluating a detail formula."""
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


class AssumedSCF(float):
    """An SCF whose formula or input has no held source (#4949).

    It is the float value for every calculation; ``assumptions`` names what
    the value rests on. Arithmetic on it gives a plain float, so a caller that
    builds a verdict shall carry ``assumptions`` forward itself.
    """

    assumptions: tuple[str, ...]

    def __new__(cls, value: float, assumptions: tuple[str, ...]) -> "AssumedSCF":
        scf = super().__new__(cls, value)
        scf.assumptions = tuple(assumptions)
        return scf

    def __reduce__(self):
        return (AssumedSCF, (float(self), self.assumptions))


_CRUCIFORM_ASSUMPTION = (
    "cruciform SCF (1 + 6 e/t) x (1 + 0.5 sqrt(t/a - 1)): source not established; "
    "DNV-RP-C203 (October 2011) Eq. (3.1.3) uses both plate thicknesses and lengths "
    "and deducts the 0.3 t misalignment in the S-N data; the 2021 Table D-3 cited "
    "is not held; scf_cruciform_joint_c203 implements Eq. (3.1.3)"
)
_CRUCIFORM_C203_TRANSVERSE_ASSUMPTION = (
    "cruciform plates 3 and 4: SCF referred to the plate's own nominal stress "
    "(local basis) is assumed; Xing Sec. 3.4.2 refers plates 3 and 4 to the nominal "
    "stress of loaded plate 1 (numerator t_1 t_i); 1 + (SCF - 1) t_1/t_i converts"
)
_FILLET_TOE_ASSUMPTION = (
    "fillet weld toe SCF 1 + 0.27 theta^0.37 (t/r)^0.25: source not established; "
    "IIW-2259-15 (2016) Eq. (3.3-1) cited is not held"
)
_SHARP_TOE_ASSUMPTION = "sharp fillet weld toe taken as radius 0.5 mm: source not established"
_GROOVE_ASSUMPTION = (
    "circumferential groove SCF 1 + 2 sqrt(t/r): source not established; "
    "Peterson's Stress Concentration Factors Chart 2.21 cited is not held, and the "
    "form is not checked against it"
)


# ---------------------------------------------------------------------------
# Plate / weld SCFs — DNV-RP-C203 Appendix D
# ---------------------------------------------------------------------------

class PlateGeometry(BaseModel):
    """Geometry of a plated connection for SCF calculation.

    Attributes
    ----------
    t : float — plate thickness (mm)
    e : float — eccentricity / misalignment (mm), default 0
    l_weld : float — weld leg length (mm), default 0
    W : float — attachment width (mm), default 0
    """
    t: float
    e: float = 0.0
    l_weld: float = 0.0
    W: float = 0.0


def scf_butt_weld_misalignment(
    t1: float,
    t2: float,
    e: float = 0.0,
    delta_0: float = 0.0,
) -> float:
    """SCF for butt weld with thickness transition and/or misalignment.

    DNV-RP-C203 (October 2011), Section 3.1.2, Eq. (3.1.2)::

        SCF = 1 + 6 * (e + e_t) / (t * (1 + (T / t)^1.5))

    with ``t`` the thinner plate, ``T`` the thicker plate and
    ``e_t = (T - t) / 2`` the eccentricity from the change in thickness. For
    equal plates it reduces to ``1 + 3 * e / t`` (Eq. 3.1.1). The standard
    deducts ``delta_0``, the misalignment already in the butt-weld S-N data,
    given there as 0.1 t (Sec. 3.1.2; checked on the page image of the April
    2010 edition, p. 21). By default it is not deducted (``delta_0 = 0``),
    which gives the higher SCF; pass ``delta_0 = 0.1 * t`` to apply the
    standard's deduction. The eccentricity is not taken below zero.

    Parameters
    ----------
    t1, t2 : float  — Plate thicknesses on either side (mm), in any order.
    e : float        — Linear misalignment (mm).
    delta_0 : float  — Misalignment inherent in the S-N data (mm), deducted.

    Returns
    -------
    float : SCF (≥ 1.0)
    """
    t1, t2 = _dimension("t1", t1), _dimension("t2", t2)
    e = _dimension("e", e)
    delta_0 = _dimension("delta_0", delta_0, _v.non_negative)
    t, thick = min(t1, t2), max(t1, t2)
    if t <= 0:
        raise ValueError("Plate thickness must be positive")
    eccentricity = max(abs(e) + (thick - t) / 2.0 - delta_0, 0.0)
    return round(1.0 + 6.0 * eccentricity / (t * (1.0 + (thick / t) ** 1.5)), 4)


def scf_cruciform_joint(
    t: float,
    a_weld: float,
    e: float = 0.0,
) -> float:
    """SCF for cruciform (load-carrying fillet weld) joint.

    DNV-RP-C203 (2021), Appendix D, Table D-3.

    Parameters
    ----------
    t : float     — plate thickness (mm)
    a_weld : float — fillet weld throat thickness (mm)
    e : float     — misalignment (mm)

    Returns
    -------
    AssumedSCF : SCF; ``assumptions`` names the formula without a source
    """
    t, a_weld, e = _dimension("t", t), _dimension("a_weld", a_weld), _dimension("e", e)
    if t <= 0 or a_weld <= 0:
        raise ValueError("Thickness and weld throat must be positive")
    # Km from misalignment
    km = 1.0 + 6.0 * abs(e) / t
    # Weld geometry correction
    kw = 1.0 + 0.5 * (t / a_weld - 1.0) ** 0.5 if a_weld < t else 1.0
    return AssumedSCF(round(max(km * kw, 1.0), 4), (_CRUCIFORM_ASSUMPTION,))


def scf_cruciform_joint_c203(
    thicknesses: tuple[float, float, float, float],
    lengths: tuple[float, float, float, float],
    plate: int,
    delta: float,
    delta_0: float = 0.0,
) -> float:
    """SCF at plate ``plate`` of a cruciform joint, DNV-RP-C203 Eq. (3.1.3).

    The moment share of plate i is proportional to t_i^3/l_i and the bending
    amplification adds 6 times that share times effective eccentricity
    divided by t_i::

        SCF_i = 1 + 6 t_i^2 (delta - delta_0) / (l_i (t1^3/l1 + t2^3/l2 + t3^3/l3 + t4^3/l4))

    Every result is referred to the nominal stress in plate i itself (local
    basis). For plates 1 and 2 this is Xing, §3.4.2, Eq. 3.40 (as read by
    the second reader; the thesis PDF could not be opened by this worker).
    For plates 3 and 4 the local basis is **assumed**: Xing extends the
    formula to plates 3 and 4 with numerator t_1 t_i on the nominal stress of
    loaded plate 1, which for the docstring example gives 1.2118 against
    1.1059 here. Results for plates 3 and 4 are therefore returned as
    :class:`AssumedSCF` naming that basis; multiply by t_1/t_i to refer them
    to plate 1 (1 + (SCF_i - 1) t_1/t_i).

    ``delta`` is the total eccentricity (maximum misalignment plus any
    eccentricity from a thickness change). ``delta_0`` is the misalignment
    embedded in the S-N data, given in Sec. 3.1.3 as 0.3 t_i. By default it is
    not deducted (``delta_0 = 0``), which gives the higher SCF; pass
    ``delta_0 = 0.3 * t_i`` to apply the standard's deduction. The SCF is not
    taken below 1.0.

    Parameters
    ----------
    thicknesses : (t1, t2, t3, t4) — plate thicknesses (mm)
    lengths : (l1, l2, l3, l4)     — plate lengths to the supports (mm)
    plate : int                    — the considered plate i, 1 to 4
    delta : float                  — total eccentricity (mm)
    delta_0 : float                — misalignment in the S-N data (mm), deducted
    """
    if len(thicknesses) != 4 or len(lengths) != 4:
        raise ValueError("thicknesses and lengths need four values each (plates 1 to 4)")
    try:
        _v.in_range("plate", plate, 1, 4)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"plate must be 1, 2, 3 or 4, got {plate!r}") from exc
    if not isinstance(plate, Integral):
        raise ValueError(f"plate must be 1, 2, 3 or 4, got {plate!r}")
    plate = int(plate)
    delta = _dimension("delta", delta, _v.non_negative)
    delta_0 = _dimension("delta_0", delta_0, _v.non_negative)
    thicknesses = tuple(_dimension("thickness", t) for t in thicknesses)
    lengths = tuple(_dimension("length", length) for length in lengths)
    if min(*thicknesses, *lengths) <= 0:
        raise ValueError("plate thicknesses and lengths must be positive")
    stiffness = sum(t ** 3 / length for t, length in zip(thicknesses, lengths))
    t_i, l_i = thicknesses[plate - 1], lengths[plate - 1]
    scf = 1.0 + 6.0 * t_i**2 * max(delta - delta_0, 0.0) / (l_i * stiffness)
    if plate in (1, 2):
        return round(scf, 4)
    return AssumedSCF(round(scf, 4), (_CRUCIFORM_C203_TRANSVERSE_ASSUMPTION,))


def scf_fillet_weld_toe(
    t: float,
    theta: float = 45.0,
    r: float = 0.0,
) -> float:
    """SCF at fillet weld toe.

    Semi-empirical equation from IIW-2259-15, Eq. (3.3-1).

    Parameters
    ----------
    t : float     — plate thickness (mm)
    theta : float — weld toe angle (degrees), default 45
    r : float     — weld toe radius (mm), default 0 (sharp)

    Returns
    -------
    AssumedSCF : SCF; ``assumptions`` names the formula and, for r = 0, the
    assumed 0.5 mm radius
    """
    t, theta, r = _dimension("t", t), _dimension("theta", theta), _dimension("r", r)
    if not 0 < theta < 180:
        raise ValueError("theta must be between 0 and 180 degrees, exclusive")
    if r < 0:
        raise ValueError("r must be nonnegative")
    if t <= 0:
        raise ValueError("Plate thickness must be positive")
    th_rad = math.radians(theta)
    assumptions = (_FILLET_TOE_ASSUMPTION,)
    if r <= 0:
        r = 0.5  # assume a minimal radius for sharp toe
        assumptions += (_SHARP_TOE_ASSUMPTION,)
    scf = 1.0 + 0.27 * (th_rad ** 0.37) * (t / r) ** 0.25
    return AssumedSCF(round(max(scf, 1.0), 4), assumptions)


# ---------------------------------------------------------------------------
# Parametric SCF for common geometries
# ---------------------------------------------------------------------------

def scf_shoulder_fillet(
    D: float,
    d: float,
    r: float,
) -> float:
    """SCF for a stepped circular shaft with shoulder fillet under tension.

    Curve fit of Pilkey, Formulas for Stress, Strain, and Structural Matrices,
    2nd ed. (2005), as reproduced at
    https://amesweb.info/StressConcentrationFactor/SteppedShaftWithShoulderFillet.aspx
    (read 19 Dec 2026)::

        Kt = C1 + C2 (2h/D) + C3 (2h/D)^2 + C4 (2h/D)^3,  h = (D - d) / 2

    Each coefficient is a + b sqrt(h/r) + c (h/r), with one set for
    0.1 <= h/r <= 2 and one for 2 < h/r <= 20. The nominal stress is on the
    smaller section, 4 P / (pi d^2).

    Parameters
    ----------
    D : float — larger diameter (mm)
    d : float — smaller diameter (mm)
    r : float — fillet radius (mm)

    Returns
    -------
    float : SCF

    Raises
    ------
    ValueError
        Dimensions are not physical, or h/r is outside 0.1 to 20.
    """
    D, d, r = _dimension("D", D), _dimension("d", d), _dimension("r", r)
    if not (0 < d < D < math.inf and 0 < r < math.inf):
        raise ValueError("Require D > d > 0 and r > 0")
    h = (D - d) / 2.0
    ratio = h / r
    if 0.1 <= ratio <= 2.0:
        fit = _SHOULDER_TENSION_LOW
    elif 2.0 < ratio <= 20.0:
        fit = _SHOULDER_TENSION_HIGH
    else:
        raise ValueError(
            f"h/r = {ratio:.3g} is outside the fitted range 0.1 to 20 (h = (D - d)/2)"
        )
    x = 2.0 * h / D
    scf = sum(
        (a + b * math.sqrt(ratio) + c * ratio) * x**power
        for power, (a, b, c) in enumerate(fit)
    )
    return round(max(scf, 1.0), 4)


# Rows C1 to C4, columns a, b, c of a + b sqrt(h/r) + c (h/r).
_SHOULDER_TENSION_LOW = (
    (0.926, 1.157, -0.099),
    (0.012, -3.036, 0.961),
    (-0.302, 3.977, -1.744),
    (0.365, -2.098, 0.878),
)
_SHOULDER_TENSION_HIGH = (
    (1.200, 0.860, -0.022),
    (-1.805, -0.346, -0.038),
    (2.198, -0.486, 0.165),
    (-0.593, -0.028, -0.106),
)


def scf_circumferential_groove(
    D: float,
    d: float,
    r: float,
) -> float:
    """SCF for a circumferential U-groove under tension.

    Peterson's Stress Concentration Factors, Chart 2.21.

    Parameters
    ----------
    D : float — outer diameter (mm)
    d : float — root diameter at groove (mm)
    r : float — groove root radius (mm)

    Returns
    -------
    AssumedSCF : SCF; ``assumptions`` names the formula without a source
    """
    D, d, r = _dimension("D", D), _dimension("d", d), _dimension("r", r)
    if d <= 0 or D <= d or r <= 0:
        raise ValueError("Require D > d > 0 and r > 0")
    t = (D - d) / 2.0
    scf = 1.0 + 2.0 * math.sqrt(t / r)
    return AssumedSCF(round(scf, 4), (_GROOVE_ASSUMPTION,))
