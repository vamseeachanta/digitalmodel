"""Design ice pressure for Finnish-Swedish ice classes (first slice of #619).

Basis: Traficom regulation TRAFICOM/68863/03.04.01.00/2021, "Ice Class
Regulations and the Application Thereof" (issued 1 July 2021), section 4.2:
Table 4-1 (hi, h), formulas 4.1 to 4.4, Table 4-2 (a, b), Table 4-3 (cp) and
p0 = 5.6 MPa. Only the numbers are transcribed here.

    p = cd * cp * ca * p0            [MPa]
    k = sqrt(displacement * P) / 1000, cd = min(1, (a*k + b) / 1000)
    ca = sqrt(l0 / la), limited to 0.35..1.0, l0 = 0.6 m

The caller supplies la from Table 4-4 (for example the frame spacing for
transversely framed shell). Scantlings (sections 4.3 to 4.6), ice-belt
extents and the propulsion-power requirement are not calculated here.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import positive

NOMINAL_ICE_PRESSURE_MPA = 5.6
REFERENCE_LOAD_LENGTH_M = 0.6
CA_MIN, CA_MAX = 0.35, 1.0

# Table 4-1: (level ice thickness hi [m], load height h [m]).
_THICKNESS = {"IA Super": (1.0, 0.35), "IA": (0.8, 0.30), "IB": (0.6, 0.25), "IC": (0.4, 0.22)}
# Table 4-3: cp by class and region.
_CP = {
    "IA Super": {"bow": 1.0, "midbody": 1.0, "stern": 0.75},
    "IA": {"bow": 1.0, "midbody": 0.85, "stern": 0.65},
    "IB": {"bow": 1.0, "midbody": 0.70, "stern": 0.45},
    "IC": {"bow": 1.0, "midbody": 0.50, "stern": 0.25},
}
# Table 4-2: (a, b) for k <= 12 and k > 12; midbody and stern share a column.
_AB = {"bow": ((30.0, 230.0), (6.0, 518.0)), "midbody_stern": ((8.0, 214.0), (2.0, 286.0))}


@dataclass(frozen=True)
class IceClassPressure:
    ice_class: str
    region: str
    k: float
    cd: float
    cp: float
    ca: float
    pressure_MPa: float
    ice_thickness_m: float
    load_height_m: float


def _text(name: str, value: object) -> str:
    if not isinstance(value, str):
        raise TypeError(f"{name} must be text, got {value!r}")
    return " ".join(value.split())


def _ice_class(value: object) -> str:
    key = _text("ice_class", value).upper()
    for name in _THICKNESS:
        if key == name.upper():
            return name
    raise ValueError(f"ice_class must be one of {sorted(_THICKNESS)}, got {value!r}")


def _region(value: object) -> str:
    key = _text("region", value).lower()
    if key not in ("bow", "midbody", "stern"):
        raise ValueError(f"region must be 'bow', 'midbody' or 'stern', got {value!r}")
    return key


def fsicr_design_ice_pressure(
    ice_class: str,
    region: str,
    displacement_t: float,
    engine_output_kw: float,
    load_length_m: float,
) -> IceClassPressure:
    """Return the design ice pressure p [MPa] of FSICR 2021 section 4.2.2.

    Accepted inputs: ``ice_class`` is "IA Super", "IA", "IB" or "IC" and
    ``region`` is "bow", "midbody" or "stern" (text only, case and repeated
    spaces ignored). ``displacement_t`` (t, at the maximum ice-class draught),
    ``engine_output_kw`` (kW, continuous output available in ice) and
    ``load_length_m`` (la, m, Table 4-4) are finite and positive real scalars.
    Booleans, NaN, infinity, None, complex, dates and other text are refused.
    """
    cls = _ice_class(ice_class)
    zone = _region(region)
    displacement = positive("displacement_t", displacement_t)
    power = positive("engine_output_kw", engine_output_kw)
    la = positive("load_length_m", load_length_m)

    # sqrt of each factor separately so that large finite inputs do not overflow.
    k = math.sqrt(displacement) * math.sqrt(power) / 1000.0
    low, high = _AB["bow" if zone == "bow" else "midbody_stern"]
    a, b = low if k <= 12.0 else high
    cd = min(1.0, (a * k + b) / 1000.0)
    ca = min(CA_MAX, max(CA_MIN, math.sqrt(REFERENCE_LOAD_LENGTH_M / la)))
    cp = _CP[cls][zone]
    hi, h = _THICKNESS[cls]
    return IceClassPressure(
        ice_class=cls, region=zone, k=k, cd=cd, cp=cp, ca=ca,
        pressure_MPa=cd * cp * ca * NOMINAL_ICE_PRESSURE_MPA,
        ice_thickness_m=hi, load_height_m=h,
    )
