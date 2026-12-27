"""
Hydrostatic collapse checks for tubular members — API RP 2A-WSD.

Edition: API RP 2A-WSD, 21st edition (December 2000) with Errata and
Supplement 3 (October 2007).  Clauses implemented:

- Sec. 3.2.5, Eq. 3.2.5-1 and -2: fh = pD/2t <= Fhc / SFh.
- Sec. 3.2.5.a, Eq. 3.2.5-3: design head Hz and p = gamma Hz,
  gamma = 64 lb/ft3 (0.01005 MN/m3).
- Sec. 3.2.5.b, Eq. 3.2.5-4 to -6: Fhe = 2 Ch E t/D, Ch on
  M = (L/D)(2D/t)^0.5, and the four Fhc ranges.
- Sec. 3.2.2.b, Eq. 3.2.2-3 and -4: Fxe = 2 C E t/D with C = 0.3, and
  Fxc = Fy [1.64 - 0.23 (D/t)^(1/4)] <= Fxe (Fxc = Fy for D/t <= 60),
  which Sec. 3.3.4 uses.
- Sec. 3.3.3, Eq. 3.3.3-1: axial tension with hydrostatic pressure.
- Sec. 3.3.4, Eq. 3.3.4-1 to -3: axial compression with hydrostatic pressure.
- Sec. 3.3.5 table: SFh = 2.0 (basic allowables) or 1.5 (one-third
  increase); SFx in tension 1.67 or 1.25; SFb = Fy/Fb or Fy/(1.33 Fb).

The Sec. 3.3.5 table gives the axial compression safety factor as a range
(1.67 to 2.0 basic, 1.25 to 1.5 with the one-third increase, and not less
than the AISC column factor).  It is therefore a required input here and the
Sec. 3.3.4 interaction is reported NOT_EVALUATED without it.

Unit system: US customary (inches, ksi), as in ``member_checks``.

``api_rp_2a_lrfd_1993_hoop_buckling_uc`` gives the hoop buckling check of
API RP 2A-LRFD, 1st edition (July 1993), Sec. D.2.5, in mm and MPa, for
comparison with the WSD check on the same member.
"""

from __future__ import annotations

import math
from typing import Dict, Optional
from digitalmodel.common.inputs import require_scalars

#: Seawater unit weight, API RP 2A-WSD Sec. 3.2.5.a: 64 lb/ft3.
SEAWATER_UNIT_WEIGHT_LB_FT3 = 64.0

#: Seawater unit weight, API RP 2A-WSD Sec. 3.2.5.a (SI): 0.01005 MN/m3.
SEAWATER_UNIT_WEIGHT_MN_M3 = 0.01005

#: Recommended elastic local buckling coefficient C, Sec. 3.2.2.b.
LOCAL_BUCKLING_C = 0.3

#: Poisson's ratio in Eq. 3.3.3-1.
POISSON_RATIO = 0.3

#: Sec. 3.3.5 safety factors that the table states as single values.
SF_HOOP = {"basic": 2.0, "increased": 1.5}
SF_AXIAL_TENSION = {"basic": 1.67, "increased": 1.25}

#: Sec. 3.3.5 range for axial compression; an input outside it is refused.
SF_AXIAL_COMPRESSION_RANGE = {"basic": (1.67, 2.0), "increased": (1.25, 1.5)}

EDITION = (
    "API RP 2A-WSD, 21st edition (2000), Errata and Supplement 3 (October 2007)"
)


def design_head(
    z: float,
    wave_height: float = 0.0,
    wave_length: Optional[float] = None,
    water_depth: Optional[float] = None,
) -> float:
    """
    Design hydrostatic head Hz, API RP 2A-WSD Eq. 3.2.5-3.

    Hz = z + (Hw/2) cosh[k(d - z)] / cosh(kd),  k = 2 pi / L

    All lengths in one consistent unit.  ``z`` is the depth below the still
    water surface including tide, positive downward.  With no wave
    (``wave_height`` = 0) the head is z.
    """
    if not math.isfinite(z) or z < 0.0:
        raise ValueError("z must be a finite depth >= 0 below still water")
    if wave_height < 0.0 or not math.isfinite(wave_height):
        raise ValueError("wave_height must be finite and >= 0")
    if wave_height == 0.0:
        return z
    if wave_length is None or water_depth is None:
        raise ValueError("wave_length and water_depth are required with a wave")
    require_scalars(wave_length=(wave_length, "positive"), water_depth=(water_depth, "positive"))
    if z > water_depth:
        raise ValueError("need wave_length > 0 and 0 <= z <= water_depth")
    k = 2.0 * math.pi / wave_length
    # Divide both coshes by exp(kd) before evaluation in deep water.
    ratio = math.exp(-k * z) * (1 + math.exp(-2 * k * (water_depth - z))) / (
        1 + math.exp(-2 * k * water_depth)
    )
    return z + 0.5 * wave_height * ratio


def hydrostatic_pressure_ksi(head_ft: float) -> float:
    """p = gamma Hz in ksi for a head in feet, gamma = 64 lb/ft3 (Sec. 3.2.5.a)."""
    if not math.isfinite(head_ft) or head_ft < 0.0:
        raise ValueError("head must be finite and >= 0")
    return SEAWATER_UNIT_WEIGHT_LB_FT3 * head_ft / 144.0 / 1000.0


def _condition(one_third_increase: bool) -> str:
    if not isinstance(one_third_increase, bool):
        raise ValueError("one_third_increase must be boolean")
    return "increased" if one_third_increase else "basic"


def geometric_parameter_m(D: float, t: float, L: float) -> float:
    """M = (L/D)(2D/t)^0.5, Eq. 3.2.5-5."""
    require_scalars(D=(D, 'positive'), t=(t, 'positive'), L=(L, 'positive'))  # #5364
    return (L / D) * math.sqrt(2.0 * D / t)


def hoop_buckling_coefficient(M: float, dt: float) -> float:
    """Ch, Sec. 3.2.5.b item 1 (five ranges of M)."""
    require_scalars(M=(M, 'positive'), dt=(dt, 'positive'))  # #5364
    if M >= 1.6 * dt:
        return 0.44 / dt
    if M >= 0.825 * dt:
        return 0.44 / dt + 0.21 * dt ** 3 / M ** 4
    if M >= 3.5:
        return 0.736 / (M - 0.636)
    if M >= 1.5:
        return 0.755 / (M - 0.559)
    return 0.8


def critical_hoop_stress(Fhe: float, Fy: float) -> float:
    """Fhc, Eq. 3.2.5-6."""
    require_scalars(Fhe=(Fhe, 'positive'), Fy=(Fy, 'positive'))  # #5364
    if Fhe <= 0.55 * Fy:
        return Fhe
    if Fhe <= 1.6 * Fy:
        return 0.45 * Fy + 0.18 * Fhe
    if Fhe <= 6.2 * Fy:
        return 1.31 * Fy / (1.15 + Fy / Fhe)
    return Fy


def hoop_buckling_stresses(
    D: float, t: float, L: float, Fy: float, E: float
) -> Dict[str, float]:
    """Return M, Ch, Fhe (Eq. 3.2.5-4) and Fhc (Eq. 3.2.5-6), ksi."""
    require_scalars(D=(D, "positive"), t=(t, "positive"), L=(L, "positive"),
                    Fy=(Fy, "positive"), E=(E, "positive"))
    if t >= D / 2:
        raise ValueError("wall thickness must be less than the radius")
    dt = D / t
    M = geometric_parameter_m(D, t, L)
    Ch = hoop_buckling_coefficient(M, dt)
    Fhe = 2.0 * Ch * E * t / D
    Fhc = critical_hoop_stress(Fhe, Fy)
    return {"dt": dt, "M": M, "Ch": Ch, "Fhe": Fhe, "Fhc": Fhc}


def local_buckling_stresses(D: float, t: float, Fy: float, E: float) -> Dict[str, float]:
    """Fxe (Eq. 3.2.2-3, C = 0.3) and Fxc (Eq. 3.2.2-4), ksi."""
    require_scalars(  # #5364
        D=(D, 'positive'),
        t=(t, 'positive'),
        Fy=(Fy, 'positive'),
        E=(E, 'positive'),
    )
    if t >= D / 2:
        raise ValueError("wall thickness must be less than the radius")
    dt = D / t
    if dt > 300.0:
        raise ValueError(
            f"D/t = {dt:.1f} > 300 is outside API RP 2A-WSD Sec. 3.2.2.b"
        )
    Fxe = 2.0 * LOCAL_BUCKLING_C * E * t / D
    if dt <= 60.0:
        Fxc = Fy
    else:
        Fxc = min(Fy * (1.64 - 0.23 * dt ** 0.25), Fxe)
    return {"Fxe": Fxe, "Fxc": Fxc}


def hoop_stress(p: float, D: float, t: float) -> float:
    """fh = pD/2t, Eq. 3.2.5-2."""
    require_scalars(p=(p, 'nonnegative'), D=(D, 'positive'), t=(t, 'positive'))  # #5364
    return p * D / (2.0 * t)


def hoop_buckling_uc(
    D: float,
    t: float,
    Fy: float,
    E: float,
    pressure: float,
    unstiffened_length: float,
    one_third_increase: bool = False,
) -> Dict[str, float]:
    """
    Eq. 3.2.5-1 utilisation fh / (Fhc / SFh).

    ``pressure`` is the net external pressure (ksi) and ``unstiffened_length``
    the length L between stiffening rings, diaphragms or end connections (in).
    """
    require_scalars(pressure=(pressure, 'nonnegative'))  # #5364
    stresses = hoop_buckling_stresses(D, t, unstiffened_length, Fy, E)
    sf_h = SF_HOOP[_condition(one_third_increase)]
    fh = hoop_stress(pressure, D, t)
    uc = fh * sf_h / stresses["Fhc"]
    return {**stresses, "fh": fh, "SFh": sf_h, "unity_check": uc}


LRFD_1993_EDITION = "API RP 2A-LRFD, 1st edition (July 1993)"

#: Resistance factor for hoop buckling, API RP 2A-LRFD (1993) D.2.5.2.
LRFD_1993_HOOP_RESISTANCE_FACTOR = 0.80


def lrfd_1993_hoop_buckling_coefficient(M: float, dt: float) -> float:
    """Ch, API RP 2A-LRFD (1993) D.2.5.2, four ranges of M.

    The short-spacing range is 0.737/(M - 0.579) for 1.6 <= M < 0.825 D/t and
    0.80 below M = 1.6; the held scan gives the 1.6 break in both lines.
    """
    require_scalars(M=(M, 'positive'), dt=(dt, 'positive'))  # #5364
    if M >= 1.6 * dt:
        return 0.44 / dt
    if M >= 0.825 * dt:
        return 0.44 / dt + 0.21 * dt ** 3 / M ** 4
    if M >= 1.6:
        return 0.737 / (M - 0.579)
    return 0.80


def api_rp_2a_lrfd_1993_hoop_buckling_uc(
    *,
    outer_diameter_mm: float,
    wall_thickness_mm: float,
    unstiffened_length_mm: float,
    yield_strength_mpa: float,
    elastic_modulus_mpa: float,
    hydrostatic_pressure_mpa: float,
    pressure_load_factor: float,
) -> Dict[str, float]:
    """
    Hoop buckling utilisation fh / (phi_h Fhc), API RP 2A-LRFD (1993) D.2.5.

    - D.2.5-1: factored pressure p = gamma_D x hydrostatic pressure. Give the
      unfactored pressure of the design head and ``pressure_load_factor``, the
      dead load 1 factor of the load combination (Sections C.2 to C.5).
    - D.2.5-2, -3: fh = pD/2t <= phi_h Fhc, phi_h = 0.80.
    - D.2.5-4a, -4b: Fhc = Fhe for Fhe <= 0.55 Fy, else 0.7 Fy (Fhe/Fy)^0.4 <= Fy.
    - D.2.5-5: Fhe = 2 Ch E t/D, M = (L/D)(2D/t)^0.5.

    The formulas hold for members within the API Spec 2B out-of-roundness
    tolerances. Units: mm and MPa.
    """
    values = {
        "outer_diameter_mm": outer_diameter_mm,
        "wall_thickness_mm": wall_thickness_mm,
        "unstiffened_length_mm": unstiffened_length_mm,
        "yield_strength_mpa": yield_strength_mpa,
        "elastic_modulus_mpa": elastic_modulus_mpa,
        "pressure_load_factor": pressure_load_factor,
    }
    for name, value in values.items():
        if isinstance(value, bool) or not isinstance(value, (int, float)) \
                or not math.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be finite and > 0")
    p = hydrostatic_pressure_mpa
    if isinstance(p, bool) or not isinstance(p, (int, float)) or not math.isfinite(p) or p < 0.0:
        raise ValueError("hydrostatic_pressure_mpa must be finite and >= 0")
    D, t, Fy = outer_diameter_mm, wall_thickness_mm, yield_strength_mpa
    if t >= D / 2:
        raise ValueError("wall thickness must be less than the radius")
    dt = D / t
    M = geometric_parameter_m(D, t, unstiffened_length_mm)
    Ch = lrfd_1993_hoop_buckling_coefficient(M, dt)
    Fhe = 2.0 * Ch * elastic_modulus_mpa * t / D
    Fhc = Fhe if Fhe <= 0.55 * Fy else min(0.7 * Fy * (Fhe / Fy) ** 0.4, Fy)
    factored_pressure = pressure_load_factor * p
    fh = hoop_stress(factored_pressure, D, t)
    phi = LRFD_1993_HOOP_RESISTANCE_FACTOR
    return {
        "dt": dt, "M": M, "Ch": Ch, "Fhe_mpa": Fhe, "Fhc_mpa": Fhc,
        "factored_pressure_mpa": factored_pressure, "fh_mpa": fh, "phi_h": phi,
        "unity_check": fh / (phi * Fhc),
        "edition": LRFD_1993_EDITION,
        "clause": "D.2.5.1, D.2.5.2 (Eq. D.2.5-1 to D.2.5-5)",
    }


def tension_pressure_uc(
    fa: float,
    fb: float,
    fh: float,
    Fy: float,
    Fhc: float,
    one_third_increase: bool = False,
) -> Dict[str, float]:
    """
    Eq. 3.3.3-1: A^2 + B^2 + 2 nu |A| B <= 1.0.

    A = (fa + fb - 0.5 fh)/Fy x SFx, B = fh/Fhc x SFh, nu = 0.3, with
    ``fa`` signed tension positive (a compressive axial stress is negative),
    so that A reflects the maximum tensile stress combination.
    The interaction value A^2 + B^2 + 2 nu |A| B is returned as the
    unity check (the clause compares it with 1.0).
    """
    require_scalars(  # #5364
        fa=(fa, 'finite'),
        fb=(fb, 'nonnegative'),
        fh=(fh, 'nonnegative'),
        Fy=(Fy, 'positive'),
        Fhc=(Fhc, 'positive'),
    )
    cond = _condition(one_third_increase)
    sf_x = SF_AXIAL_TENSION[cond]
    sf_h = SF_HOOP[cond]
    A = (fa + fb - 0.5 * fh) / Fy * sf_x
    B = fh / Fhc * sf_h
    value = A ** 2 + B ** 2 + 2.0 * POISSON_RATIO * abs(A) * B
    return {"A": A, "B": B, "SFx": sf_x, "SFh": sf_h, "unity_check": value}


def compression_pressure_uc(
    fa: float,
    fb: float,
    fh: float,
    Fy: float,
    Fb: float,
    Fxe: float,
    Fxc: float,
    Fhe: float,
    Fhc: float,
    sf_axial_compression: float,
    one_third_increase: bool = False,
) -> Dict[str, Optional[float]]:
    """
    Eq. 3.3.4-1 to -3.

    ``fa`` is signed compression positive (negative for axial tension at the
    compressive fibre of a bent tension member).

    3.3.4-1: (fa + 0.5 fh)/Fxc x SFx + fb/Fy x SFb <= 1.0, SFb = Fy/Fb
             (Fy/(1.33 Fb) with the one-third increase)
    3.3.4-2: fh/Fhc x SFh <= 1.0
    3.3.4-3 (only when fx > 0.5 Fha):
             (fx - 0.5 Fha)/(Faa - 0.5 Fha) + (fh/Fha)^2 <= 1.0
             fx = fa + fb + 0.5 fh, Faa = Fxe/SFx, Fha = Fhe/SFh
    """
    cond = _condition(one_third_increase)
    require_scalars(
        fa=(fa, "finite"), fb=(fb, "nonnegative"), fh=(fh, "nonnegative"),
        Fy=(Fy, "positive"), Fb=(Fb, "positive"), Fxe=(Fxe, "positive"),
        Fxc=(Fxc, "positive"), Fhe=(Fhe, "positive"), Fhc=(Fhc, "positive"),
        sf_axial_compression=(sf_axial_compression, "positive"),
    )
    low, high = SF_AXIAL_COMPRESSION_RANGE[cond]
    if not (low <= sf_axial_compression <= high):
        raise ValueError(
            f"sf_axial_compression = {sf_axial_compression} is outside the "
            f"API RP 2A-WSD Sec. 3.3.5 range {low} to {high} ({cond} allowables)"
        )
    sf_x = sf_axial_compression
    sf_h = SF_HOOP[cond]
    sf_b = Fy / (1.33 * Fb) if one_third_increase else Fy / Fb
    eq1 = (fa + 0.5 * fh) / Fxc * sf_x + fb / Fy * sf_b
    eq2 = fh / Fhc * sf_h
    Faa = Fxe / sf_x
    Fha = Fhe / sf_h
    fx = fa + fb + 0.5 * fh
    eq3 = None
    if fx > 0.5 * Fha:
        if Faa <= 0.5 * Fha:
            raise ValueError(
                "Eq. 3.3.4-3 is undefined: Faa = Fxe/SFx does not exceed 0.5 Fha"
            )
        eq3 = (fx - 0.5 * Fha) / (Faa - 0.5 * Fha) + (fh / Fha) ** 2
    values = [v for v in (eq1, eq2, eq3) if v is not None]
    return {
        "uc_eq_3_3_4_1": eq1,
        "uc_eq_3_3_4_2": eq2,
        "uc_eq_3_3_4_3": eq3,
        "fx": fx,
        "Faa": Faa,
        "Fha": Fha,
        "SFx": sf_x,
        "SFb": sf_b,
        "SFh": sf_h,
        "unity_check": max(values),
    }
