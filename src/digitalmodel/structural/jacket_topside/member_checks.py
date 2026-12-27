"""
Member Capacity Checks — API RP 2A WSD (21st Edition)

Implements unity checks (UC) for tubular steel members in jacket and topside
structures.  All formulas follow API RP 2A Working Stress Design.

Unit system: US customary (kips, inches, ksi).

References
----------
API RP 2A-WSD, 21st Edition: Sec. 3.2.1 (tension), 3.2.2 (compression,
including local buckling), 3.2.3 (bending), 3.2.4 (beam and torsional
shear) and 3.3.1 (combined axial
compression and bending).  References use the 2005 printing (Errata and
Supplement 2) and the December 2000 printing for Eq. 3.2.4-1. The body
of Eq. 3.2.4-3 is assumed (see ``torsional_shear_uc``).
See issue #5139 for the defects corrected.
"""

import math
from dataclasses import dataclass, field
from sys import float_info
from enum import Enum
from typing import Dict, Optional

from digitalmodel.common import validate as _validate
from digitalmodel.common.inputs import require_scalars
from digitalmodel.common.limits import within_limit

from . import hydrostatic_checks as _hydro


# ---------------------------------------------------------------------------
# Data structures
# ---------------------------------------------------------------------------

class _Length(Enum):
    # Omitted lengths are allowed for shear. Explicit null remains invalid.
    OMITTED = "omitted"


@dataclass
class TubularSection:
    """
    Circular hollow section (tubular) geometry and material.

    Parameters
    ----------
    outer_diameter : float
        Outside diameter, D (inches).
    wall_thickness : float
        Wall thickness, t (inches).
    yield_strength : float
        Specified minimum yield strength, Fy (ksi).
    elastic_modulus : float
        Young's modulus, E (ksi).  Default 29 000 ksi.
    effective_length : float
        Effective buckling length, kL (inches).
    """

    outer_diameter: float
    wall_thickness: float
    yield_strength: float
    elastic_modulus: float = 29_000.0
    effective_length: float | _Length = _Length.OMITTED

    # ------------------------------------------------------------------
    # Derived section properties (computed on demand)
    # ------------------------------------------------------------------

    @property
    def inner_diameter(self) -> float:
        """Inner diameter d_i = D - 2t (inches)."""
        return self.outer_diameter - 2.0 * self.wall_thickness

    @property
    def cross_sectional_area(self) -> float:
        """Cross-sectional area A = pi/4*(D^2 - d_i^2) (in²)."""
        return (math.pi / 4.0) * (
            self.outer_diameter ** 2 - self.inner_diameter ** 2
        )

    @property
    def moment_of_inertia(self) -> float:
        """Second moment of area I = pi/64*(D^4 - d_i^4) (in⁴)."""
        return (math.pi / 64.0) * (
            self.outer_diameter ** 4 - self.inner_diameter ** 4
        )

    @property
    def section_modulus(self) -> float:
        """Elastic section modulus S = I / (D/2) (in³)."""
        return self.moment_of_inertia / (self.outer_diameter / 2.0)

    @property
    def radius_of_gyration(self) -> float:
        """Radius of gyration r = sqrt(I/A) (inches)."""
        return math.sqrt(self.moment_of_inertia / self.cross_sectional_area)

    @property
    def slenderness_ratio(self) -> float:
        """Slenderness ratio kL/r (dimensionless)."""
        if self.effective_length is _Length.OMITTED:
            raise ValueError("effective_length is required for slenderness")
        if self.effective_length == 0.0:
            return 0.0
        return self.effective_length / self.radius_of_gyration

    @property
    def dt_ratio(self) -> float:
        """Diameter-to-thickness ratio D/t (dimensionless)."""
        return self.outer_diameter / self.wall_thickness

    @property
    def gamma(self) -> float:
        """Chord radius-to-thickness ratio gamma = R/T = (D/2)/T."""
        return (self.outer_diameter / 2.0) / self.wall_thickness


@dataclass
class MemberLoads:
    """
    Applied member stresses (ksi).

    Parameters
    ----------
    fa : float
        Applied axial stress (ksi), absolute value.
    fb : float
        Applied resultant bending stress (ksi), absolute value.
    Cm : float
        Equivalent moment factor (API RP 2A Eq. 3.3.1-1).  Typical 0.85.
    is_tension : bool
        True if the axial load is tension; False (default) for compression.
    hydrostatic_pressure : float or None
        Net external pressure p = gamma Hz (ksi), API RP 2A-WSD Sec. 3.2.5.a.
        None (default) means not stated: the hydrostatic collapse check is
        reported NOT_EVALUATED and the member cannot PASS.  State 0.0 for a
        member above water, flooded or grouted.
    unstiffened_length : float or None
        Length L between stiffening rings, diaphragms or end connections
        (inches), Eq. 3.2.5-5.  Required when the pressure is above zero.
    one_third_increase : bool
        True where the one-third increase in allowable stresses applies
        (Sec. 3.3.5, design condition 2); selects SFh = 1.5 instead of 2.0.
        It applies to the hydrostatic checks (Sec. 3.2.5, 3.3.3, 3.3.4)
        only; the axial, bending and combined checks stay on basic
        allowables (their allowables are revised in #5147).
    sf_axial_compression : float or None
        Sec. 3.3.5 axial compression safety factor for the Sec. 3.3.4
        interaction (1.67 to 2.0 basic, 1.25 to 1.5 increased).  The table
        gives a range, so there is no default; without it the Sec. 3.3.4
        check is NOT_EVALUATED.
    """

    fa: float = 0.0
    fb: float = 0.0
    Cm: float = 0.85
    is_tension: bool = False
    hydrostatic_pressure: Optional[float] = None
    unstiffened_length: Optional[float] = None
    one_third_increase: bool = False
    sf_axial_compression: Optional[float] = None


@dataclass
class MemberCheckResult:
    """Result of a single member unity check."""

    check_type: str
    applied_stress: Optional[float]   # ksi
    allowable_stress: Optional[float]  # ksi
    unity_check: Optional[float]
    passes: bool
    details: Dict = field(default_factory=dict)
    #: PASS, FAIL or NOT_EVALUATED (a check that lacks its input never PASSes).
    status: str = ""

    def __post_init__(self) -> None:
        if not self.status:
            self.status = "PASS" if self.passes else "FAIL"


NOT_EVALUATED = "NOT_EVALUATED"


def _not_evaluated(check_type: str, reason: str) -> MemberCheckResult:
    return MemberCheckResult(
        check_type=check_type,
        applied_stress=None,
        allowable_stress=None,
        unity_check=None,
        passes=False,
        details={"reason": reason, "edition": _hydro.EDITION},
        status=NOT_EVALUATED,
    )


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

#: Critical elastic buckling coefficient recommended for Eq. 3.2.2-3 (the
#: theoretical value is 0.6; 0.3 accounts for API Spec 2B imperfections).
LOCAL_BUCKLING_C = 0.3

#: D/t above which API RP 2A-WSD Sec. 3.2.3 refers to API Bulletin 2U.
MAX_DT_RATIO = 300.0


def _require_nonnegative(**values: float) -> None:
    require_scalars(**{name: (value, "nonnegative") for name, value in values.items()})


def _validate_flags(loads: MemberLoads) -> None:
    for name in ("is_tension", "one_third_increase"):
        if not isinstance(getattr(loads, name), bool):
            raise ValueError(f"{name} must be boolean")


def _validate_section(section: TubularSection) -> None:
    for name in ("outer_diameter", "wall_thickness", "yield_strength", "elastic_modulus"):
        value = getattr(section, name)
        require_scalars(**{name: (value, "positive")})
    if section.wall_thickness >= section.outer_diameter / 2:
        raise ValueError("wall_thickness must be less than half the outer_diameter")
    if section.effective_length is not _Length.OMITTED:
        _require_nonnegative(effective_length=section.effective_length)


def _check_dt_ratio(section: TubularSection) -> float:
    """Return D/t, refusing D/t > 300 (Sec. 3.2.3: refer to API Bulletin 2U)."""
    _validate_section(section)
    dt = section.dt_ratio
    if dt > MAX_DT_RATIO:
        raise ValueError(
            f"D/t = {dt:.1f} exceeds 300; API RP 2A-WSD Sec. 3.2.3 refers "
            "to API Bulletin 2U, which this module does not implement"
        )
    return dt


def _euler_fe(elastic_modulus: float, slenderness: float) -> float:
    """
    Euler stress divided by the safety factor, F'e (API RP 2A-WSD Sec. 3.3.1,
    term as defined by AISC); also Fa for Kl/r >= Cc (Eq. 3.2.2-2).

    F'e = 12 * pi^2 * E / (23 * (Kl/r)^2)  [ksi]
    """
    if slenderness == 0.0:
        return float("inf")
    return 12.0 * math.pi ** 2 * elastic_modulus / (23.0 * slenderness ** 2)


def _cc(elastic_modulus: float, yield_strength: float) -> float:
    """
    Column slenderness threshold Cc = sqrt(2*pi^2*E / Fy) (Sec. 3.2.2.a).
    """
    return math.sqrt(2.0 * math.pi ** 2 * elastic_modulus / yield_strength)


def _local_buckling_stresses(section: TubularSection) -> Dict[str, float]:
    """
    Local buckling stresses per API RP 2A-WSD Sec. 3.2.2.b.

    Fxe = 2 C E t / D, C = 0.3                       (Eq. 3.2.2-3)
    Fxc = Fy [1.64 - 0.23 (D/t)^(1/4)] <= Fxe       (Eq. 3.2.2-4)
    Fxc = Fy for D/t <= 60

    Returns Fxe, Fxc and ``Fy_eff``: Fy for D/t <= 60, otherwise the smaller
    of Fxe and Fxc, which Sec. 3.2.2.a substitutes for Fy in Cc and Fa.
    """
    dt = _check_dt_ratio(section)
    E = section.elastic_modulus
    Fy = section.yield_strength
    Fxe = 2.0 * LOCAL_BUCKLING_C * E / dt
    if dt <= 60.0:
        Fxc = Fy
        Fy_eff = Fy
    else:
        Fxc = min(Fy * (1.64 - 0.23 * dt ** 0.25), Fxe)
        Fy_eff = min(Fxe, Fxc)
    return {"Fxe": Fxe, "Fxc": Fxc, "Fy_eff": Fy_eff, "dt": dt}


def _allowable_compression(section: TubularSection) -> float:
    """
    Allowable axial compressive stress Fa per API RP 2A-WSD Sec. 3.2.2.a.

    Kl/r < Cc (Eq. 3.2.2-1):
        Fa = [1 - (Kl/r)^2 / (2 Cc^2)] Fy
             / [5/3 + 3 (Kl/r) / (8 Cc) - (Kl/r)^3 / (8 Cc^3)]
    Kl/r >= Cc (Eq. 3.2.2-2):
        Fa = 12 pi^2 E / (23 (Kl/r)^2)

    For D/t > 60 the critical local buckling stress (Sec. 3.2.2.b) replaces
    Fy in Fa and Cc.  At Kl/r = 0 the allowable is 0.6 Fy.
    """
    E = section.elastic_modulus
    Fy = _local_buckling_stresses(section)["Fy_eff"]
    sl = section.slenderness_ratio
    Cc = _cc(E, Fy)

    if sl < Cc:
        ratio = sl / Cc
        numerator = (1.0 - ratio ** 2 / 2.0) * Fy
        denominator = 5.0 / 3.0 + 3.0 * ratio / 8.0 - ratio ** 3 / 8.0
        return numerator / denominator
    return _euler_fe(E, sl)


def _allowable_bending(section: TubularSection) -> float:
    """
    Allowable bending stress Fb per API RP 2A-WSD Sec. 3.2.3 (Fy in ksi).

    D/t <= 1500/Fy:                Fb = 0.75 Fy                       (3.2.3-1a)
    1500/Fy < D/t <= 3000/Fy:      Fb = [0.84 - 1.74 Fy D/(E t)] Fy   (3.2.3-1b)
    3000/Fy < D/t <= 300:          Fb = [0.72 - 0.58 Fy D/(E t)] Fy   (3.2.3-1c)

    The limits are 10,340/Fy and 20,680/Fy with Fy in MPa.  D/t > 300 is
    refused (the clause refers to API Bulletin 2U).
    """
    dt = _check_dt_ratio(section)
    Fy = section.yield_strength
    E = section.elastic_modulus
    if dt <= 1500.0 / Fy:
        return 0.75 * Fy
    if dt <= 3000.0 / Fy:
        Fb = (0.84 - 1.74 * Fy * dt / E) * Fy
    else:
        Fb = (0.72 - 0.58 * Fy * dt / E) * Fy
    if Fb <= 0.0:
        raise ValueError(
            f"Eq. 3.2.3-1 gives Fb = {Fb:.3f} ksi <= 0 for D/t = {dt:.1f}, "
            f"Fy = {Fy:.1f} ksi; outside the range of the clause"
        )
    return Fb


# ---------------------------------------------------------------------------
# Public API — individual checks
# ---------------------------------------------------------------------------

def axial_tension_uc(
    section: TubularSection,
    fa: float,
) -> MemberCheckResult:
    """
    Axial tension unity check per API RP 2A-WSD Sec. 3.2.1.

    Ft = 0.6 * Fy  (Eq. 3.2.1-1)
    UC_t = fa / Ft

    Parameters
    ----------
    section : TubularSection
    fa : float
        Applied axial tensile stress (ksi), positive.

    Returns
    -------
    MemberCheckResult
    """
    _validate_section(section)
    _require_nonnegative(fa=fa)
    Ft = 0.6 * section.yield_strength
    uc = fa / Ft
    return MemberCheckResult(
        check_type="axial_tension",
        applied_stress=fa,
        allowable_stress=Ft,
        unity_check=uc,
        passes=within_limit(uc, 1.0),
        details={"Ft": Ft, "Fy": section.yield_strength},
    )


def axial_compression_uc(
    section: TubularSection,
    fa: float,
) -> MemberCheckResult:
    """
    Axial compression (column buckling) unity check per API RP 2A-WSD
    Sec. 3.2.2 (Eq. 3.2.2-1 to -4).

    UC_c = fa / Fa

    Parameters
    ----------
    section : TubularSection
    fa : float
        Applied axial compressive stress (ksi), positive value.

    Returns
    -------
    MemberCheckResult
    """
    _require_nonnegative(fa=fa)
    if section.effective_length is _Length.OMITTED:
        _validate_section(section)
        return _not_evaluated("axial_compression", "effective_length is required for compression")
    Fa = _allowable_compression(section)
    uc = fa / Fa
    E = section.elastic_modulus
    local = _local_buckling_stresses(section)
    sl = section.slenderness_ratio
    Cc = _cc(E, local["Fy_eff"])
    Fe = _euler_fe(E, sl)
    return MemberCheckResult(
        check_type="axial_compression",
        applied_stress=fa,
        allowable_stress=Fa,
        unity_check=uc,
        passes=within_limit(uc, 1.0),
        details={
            "Fa": Fa,
            "Fc": Fa,  # legacy key, same value as Fa
            "Fe": Fe,
            "Cc": Cc,
            "Fy_eff": local["Fy_eff"],
            "Fxe": local["Fxe"],
            "Fxc": local["Fxc"],
            "slenderness": sl,
            "range": "inelastic" if sl < Cc else "elastic",
            "equation": "3.2.2-1" if sl < Cc else "3.2.2-2",
        },
    )


def bending_uc(
    section: TubularSection,
    fb: float,
) -> MemberCheckResult:
    """
    Bending unity check per API RP 2A-WSD Sec. 3.2.3.

    Fb from Eq. 3.2.3-1a to -1c, depending on D/t and Fy
    UC_b = fb / Fb

    Parameters
    ----------
    section : TubularSection
    fb : float
        Applied resultant bending stress (ksi).

    Returns
    -------
    MemberCheckResult
    """
    _require_nonnegative(fb=fb)
    Fb = _allowable_bending(section)
    uc = fb / Fb
    return MemberCheckResult(
        check_type="bending",
        applied_stress=fb,
        allowable_stress=Fb,
        unity_check=uc,
        passes=within_limit(uc, 1.0),
        details={"Fb": Fb, "Fy": section.yield_strength},
    )


def _shear_magnitude(name: str, value: object, *, zero_ok: bool = False) -> float:
    """Reject loss of significance near zero before comparing demand and capacity."""
    number = _validate.non_negative(name, value)
    if number < float_info.min and not (zero_ok and value == 0):
        raise ValueError(f"{name} is zero or too small for a reliable shear check")
    return number


def _shear_inputs(
    section: TubularSection, name: str, load: object
) -> tuple[float, float, float]:
    """
    Validate geometry, stiffness, length and load. Yield is checked at the allowable.

    Returns plain floats ``(load, D, t)``.  The shear checks compute A
    and Ip from these floats, never from the section properties, which
    evaluate ``D ** 4`` in the caller's dtype: a NumPy int32 D >= 216 in
    overflows there (216^4 > 2^31 - 1) and Decimal fields raise TypeError.
    """
    if not isinstance(section, TubularSection):
        raise ValueError("section must be a TubularSection")
    D = _shear_magnitude("outer_diameter", section.outer_diameter)
    t = _shear_magnitude("wall_thickness", section.wall_thickness)
    _shear_magnitude("elastic_modulus", section.elastic_modulus)
    if section.effective_length is not _Length.OMITTED:
        _shear_magnitude("effective_length", section.effective_length, zero_ok=True)
    if t >= D / 2.0:
        raise ValueError("wall_thickness must be less than half the outer_diameter")
    return _shear_magnitude(name, load, zero_ok=True), D, t


def _shear_result(
    check_type: str, applied: float, Fy: float, details: Dict, *, zero_load: bool
) -> MemberCheckResult:
    applied = _shear_magnitude("applied shear stress", applied, zero_ok=zero_load)
    Fy = _shear_magnitude("yield_strength", Fy)
    allowable = _shear_magnitude("allowable shear stress 0.4 Fy", 0.4 * Fy)
    symbol = "Fv" if check_type == "beam_shear" else "Fvt"
    uc = _shear_magnitude("shear unity check", applied / allowable, zero_ok=zero_load)
    return MemberCheckResult(
        check_type=check_type,
        applied_stress=applied,
        allowable_stress=allowable,
        unity_check=uc,
        passes=within_limit(uc, 1.0),
        details={**details, "Fy": Fy, symbol: allowable},
    )


def beam_shear_uc(section: TubularSection, shear_force: float) -> MemberCheckResult:
    """
    Beam shear unity check per API RP 2A-WSD Sec. 3.2.4.a.

    fv = V / (0.5 A)   (Eq. 3.2.4-1), A = pi/4 (D^2 - (D - 2t)^2)
    Fv = 0.4 Fy        (Eq. 3.2.4-2)

    A is evaluated in the equal factored form pi t (D - t), which has no
    cancellation for thin walls.

    Parameters
    ----------
    section : TubularSection
        D, t, Fy and E real, finite and positive; kL real, finite and >= 0;
        t < D/2.  Python, NumPy (any integer or float width, 0-d arrays),
        Fraction and Decimal values are accepted and used as floats.
        Booleans, NaN, inf, None, complex, masked entries, timedelta,
        datetime and text are refused.  Nonzero shear inputs, section
        properties, stresses and unity checks must fit in normal finite
        floats. Overflow or underflow raises ValueError.
    shear_force : float
        Transverse shear force magnitude V (kips), real, finite and >= 0,
        same accepted types.
    """
    V, D, t = _shear_inputs(section, "shear_force", shear_force)
    # = pi/4 (D^2 - d_i^2), no cancellation; an overflow to inf or an
    # underflow to 0 is refused rather than turned into a zero stress.
    A = _shear_magnitude("cross-sectional area A", math.pi * t * (D - t))
    fv = V / (0.5 * A)
    return _shear_result(
        "beam_shear", fv, section.yield_strength,
        {"A": A, "equation": "3.2.4-1, 3.2.4-2"},
        zero_load=V == 0,
    )


def torsional_shear_uc(section: TubularSection, torsional_moment: float) -> MemberCheckResult:
    """
    Torsional shear unity check per API RP 2A-WSD Sec. 3.2.4.b.

    fvt = Mt (D/2) / Ip   (Eq. 3.2.4-3), Ip = pi/32 (D^4 - (D - 2t)^4)
    Fvt = 0.4 Fy          (Eq. 3.2.4-4)

    The body of Eq. 3.2.4-3 is an image in the licensed text on file; the
    expression above is assumed, consistent with its variable list (fvt ksi,
    Mt kip-in, Ip in^4) and with LRFD 1993 Eq. D.2.4-4, fvt = Mvt D/(2 Ip).
    Ip is evaluated in the equal factored form
    (pi/8) t (D - t) (D^2 + d_i^2), which has no cancellation for thin walls
    and does not form D^4.

    Parameters
    ----------
    section : TubularSection
        Same domain as :func:`beam_shear_uc`.
    torsional_moment : float
        Torsional moment magnitude Mt (kip-in), real, finite and >= 0,
        same accepted types.
    """
    Mt, D, t = _shear_inputs(section, "torsional_moment", torsional_moment)
    d_i = D - 2.0 * t
    # Factor out D^2 and apply the shape factor before the final D
    # so neither D^2 nor an unscaled fourth power has to fit in a float.
    # Dividing by the polar section modulus avoids forming Mt times radius.
    shape = (math.pi / 8.0) * (1.0 + (d_i / D) ** 2)
    Ip = _shear_magnitude("polar moment Ip", t * (D - t) * D * shape * D)
    fvt = Mt / (Ip / (D / 2.0))
    return _shear_result(
        "torsional_shear", fvt, section.yield_strength,
        {"Ip": Ip, "equation": "3.2.4-3, 3.2.4-4"},
        zero_load=Mt == 0,
    )


def combined_axial_bending_uc(
    section: TubularSection,
    loads: MemberLoads,
) -> MemberCheckResult:
    """
    Combined axial compression + bending check per API RP 2A-WSD Sec. 3.3.1.a.

    If fa/Fa > 0.15, both must be satisfied:
        Eq. 3.3.1-1:  fa/Fa + Cm*fb / ((1 - fa/F'e) * Fb) <= 1.0
        Eq. 3.3.1-2:  fa/(0.6*Fy) + fb/Fb <= 1.0
    If fa/Fa <= 0.15, Eq. 3.3.1-3 may be used in lieu of the two:
        fa/Fa + fb/Fb <= 1.0

    Axial tension (``loads.is_tension``), Sec. 3.3.2: Eq. 3.3.1-2 alone,
    with fa the tensile stress and fb the bending tensile stress.

    fb is the resultant bending stress sqrt(fbx^2 + fby^2).  Fa and Fb are
    from Sec. 3.2.2 and 3.2.3.  When fa >= F'e the amplification is not
    defined and the check is refused (ValueError).

    Parameters
    ----------
    section : TubularSection
    loads : MemberLoads

    Returns
    -------
    MemberCheckResult
    """
    _validate_flags(loads)
    _require_nonnegative(fa=loads.fa, fb=loads.fb, Cm=loads.Cm)
    fa = loads.fa
    fb = loads.fb
    Cm = loads.Cm

    Fb = _allowable_bending(section)
    Fy = section.yield_strength
    if loads.is_tension:
        Fa = 0.6 * Fy
        Fe = None
    else:
        if section.effective_length is _Length.OMITTED:
            return _not_evaluated("combined", "effective_length is required for compression")
        Fa = _allowable_compression(section)
        Fe = _euler_fe(section.elastic_modulus, section.slenderness_ratio)

    axial_ratio = fa / Fa
    if loads.is_tension:
        uc_eq1 = None
        uc_eq2 = axial_ratio + fb / Fb
        uc_eq3 = None
        uc = uc_eq2
        governing_eq = "3.3.1-2 (Sec. 3.3.2, tension)"
    elif axial_ratio <= 0.15:
        uc_eq1 = None
        uc_eq2 = None
        uc_eq3 = axial_ratio + fb / Fb
        uc = uc_eq3
        governing_eq = "3.3.1-3"
    else:
        if fa >= Fe:
            raise ValueError(
                f"fa = {fa:.3f} ksi >= F'e = {Fe:.3f} ksi: the Eq. 3.3.1-1 "
                "amplification 1 - fa/F'e is not positive"
            )
        uc_eq1 = axial_ratio + Cm * fb / (Fb * (1.0 - fa / Fe))
        uc_eq2 = fa / (0.6 * Fy) + fb / Fb
        uc_eq3 = None
        uc = max(uc_eq1, uc_eq2)
        governing_eq = "3.3.1-1" if uc_eq1 >= uc_eq2 else "3.3.1-2"

    return MemberCheckResult(
        check_type="combined",
        applied_stress=fa,
        allowable_stress=Fa,
        unity_check=uc,
        passes=within_limit(uc, 1.0),
        details={
            "uc_eq1": uc_eq1,
            "uc_eq2": uc_eq2,
            "uc_eq3": uc_eq3,
            "governing_equation": governing_eq,
            "Fa": Fa,
            "Fb": Fb,
            "Fe": Fe,
            "Cm": Cm,
            "axial_ratio": axial_ratio,
        },
    )


# ---------------------------------------------------------------------------
# Orchestrator
# ---------------------------------------------------------------------------

def member_checks(
    section: TubularSection,
    loads: MemberLoads,
) -> Dict[str, MemberCheckResult]:
    """
    Run all applicable API RP 2A WSD member capacity checks.

    Checks performed depend on whether the axial load is tension or
    compression.  A 'governing' key is added to the result dict pointing
    to the result with the highest unity check value.

    Parameters
    ----------
    section : TubularSection
    loads : MemberLoads

    Returns
    -------
    dict mapping check name → MemberCheckResult, plus key 'governing'.
    """
    _validate_flags(loads)
    results: Dict[str, MemberCheckResult] = {}

    if loads.is_tension:
        results["axial_tension"] = axial_tension_uc(section, loads.fa)
    else:
        results["axial_compression"] = axial_compression_uc(section, loads.fa)

    results["bending"] = bending_uc(section, loads.fb)
    results["combined"] = combined_axial_bending_uc(section, loads)
    results.update(hydrostatic_pressure_checks(section, loads))
    results["governing"] = _governing(results)

    return results


def _governing(results: Dict[str, MemberCheckResult]) -> MemberCheckResult:
    """Highest failing UC; else the first NOT_EVALUATED check; else highest UC."""
    evaluated = [r for r in results.values() if r.status != NOT_EVALUATED]
    failing = [r for r in evaluated if not r.passes]
    if failing:
        return max(failing, key=lambda r: r.unity_check)
    missing = [r for r in results.values() if r.status == NOT_EVALUATED]
    if missing:
        return missing[0]
    return max(evaluated, key=lambda r: r.unity_check)


def hydrostatic_pressure_checks(
    section: TubularSection,
    loads: MemberLoads,
) -> Dict[str, MemberCheckResult]:
    """
    Hydrostatic collapse and its interactions, API RP 2A-WSD (21st edition,
    Supplement 3, October 2007) Sec. 3.2.5, 3.3.3 and 3.3.4.

    Returns ``hydrostatic_collapse`` (Eq. 3.2.5-1) and ``axial_pressure``
    (Eq. 3.3.3-1 in tension; Eq. 3.3.4-1 to -3 in compression; both when
    fb > fa + 0.5 fh, per the note to Sec. 3.3.4).  Without a stated
    pressure both are NOT_EVALUATED.
    """
    _validate_flags(loads)
    _validate_section(section)
    _require_nonnegative(fa=loads.fa, fb=loads.fb)
    p = loads.hydrostatic_pressure
    if p is None:
        reason = (
            "hydrostatic_pressure not stated; API RP 2A-WSD Sec. 3.2.5 and "
            "3.3.3/3.3.4 not evaluated (state 0.0 for a member above water "
            "or flooded)"
        )
        return {
            "hydrostatic_collapse": _not_evaluated("hydrostatic_collapse", reason),
            "axial_pressure": _not_evaluated("axial_pressure", reason),
        }
    _require_nonnegative(hydrostatic_pressure=p)

    D = section.outer_diameter
    t = section.wall_thickness
    Fy = section.yield_strength
    E = section.elastic_modulus
    if p == 0.0:
        zero = {"edition": _hydro.EDITION, "note": "no net external pressure"}
        return {
            "hydrostatic_collapse": MemberCheckResult(
                "hydrostatic_collapse", 0.0, None, 0.0, True, dict(zero)
            ),
            "axial_pressure": MemberCheckResult(
                "axial_pressure", 0.0, None, 0.0, True, dict(zero)
            ),
        }
    if loads.unstiffened_length is None:
        raise ValueError(
            "unstiffened_length (L between rings, diaphragms or end "
            "connections, Eq. 3.2.5-5) is required with a hydrostatic pressure"
        )

    for name in ("unstiffened_length", "sf_axial_compression"):
        value = getattr(loads, name)
        if value is not None:
            require_scalars(**{name: (value, "positive")})
    hoop = _hydro.hoop_buckling_uc(
        D, t, Fy, E, p, loads.unstiffened_length, loads.one_third_increase
    )
    fh = hoop["fh"]
    hoop_result = MemberCheckResult(
        check_type="hydrostatic_collapse",
        applied_stress=fh,
        allowable_stress=hoop["Fhc"] / hoop["SFh"],
        unity_check=hoop["unity_check"],
        passes=within_limit(hoop["unity_check"], 1.0),
        details={**hoop, "equation": "3.2.5-1", "edition": _hydro.EDITION},
    )

    fa, fb = loads.fa, loads.fb
    # Signed axial stress at the extreme fibres (ksi):
    # - tension positive for Eq. 3.3.3-1, whose A "should reflect the maximum
    #   tensile stress combination";
    # - compression positive for Eq. 3.3.4, whose fx "should reflect the
    #   maximum compressive stress combination".
    axial_tension = fa if loads.is_tension else -fa
    axial_compression = -axial_tension
    parts: Dict[str, Dict] = {}
    # Sec. 3.3.3 applies where longitudinal tension and hoop compression act
    # together: a tension member, or a compression member with
    # fb > fa + 0.5 fh (note to Sec. 3.3.4).
    run_tension = loads.is_tension or fb > fa + 0.5 * fh
    # Sec. 3.3.4 applies where longitudinal compression and hoop compression
    # act together, including the compressive fibre of a tension member.
    run_compression = (not loads.is_tension) or (
        axial_compression + fb + 0.5 * fh > 0.0
    )
    if run_tension:
        parts["3.3.3-1"] = _hydro.tension_pressure_uc(
            axial_tension, fb, fh, Fy, hoop["Fhc"], loads.one_third_increase
        )
    missing_sf = run_compression and loads.sf_axial_compression is None
    if run_compression and not missing_sf:
        local = _hydro.local_buckling_stresses(D, t, Fy, E)
        parts["3.3.4"] = _hydro.compression_pressure_uc(
            axial_compression,
            fb,
            fh,
            Fy,
            _allowable_bending(section),
            local["Fxe"],
            local["Fxc"],
            hoop["Fhe"],
            hoop["Fhc"],
            loads.sf_axial_compression,
            loads.one_third_increase,
        )
        parts["3.3.4"].update(local)

    if missing_sf and not any(not within_limit(v["unity_check"], 1.0) for v in parts.values()):
        interaction = _not_evaluated(
            "axial_pressure",
            "sf_axial_compression not stated; the API RP 2A-WSD Sec. 3.3.5 "
            "table gives a range (1.67 to 2.0 basic, 1.25 to 1.5 increased), "
            "so Sec. 3.3.4 is not evaluated",
        )
        interaction.details.update(parts)
    else:
        uc = max(v["unity_check"] for v in parts.values())
        interaction = MemberCheckResult(
            check_type="axial_pressure",
            applied_stress=fa,
            allowable_stress=None,
            unity_check=uc,
            passes=within_limit(uc, 1.0),
            details={**parts, "edition": _hydro.EDITION},
        )
    return {"hydrostatic_collapse": hoop_result, "axial_pressure": interaction}
