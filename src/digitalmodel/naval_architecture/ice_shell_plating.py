"""Ice-belt shell plate thickness for Finnish-Swedish ice classes (slice of #619).

Basis: Traficom regulation TRAFICOM/68863/03.04.01.00/2021, "Ice Class
Regulations and the Application Thereof" (issued 1 July 2021), section 4.3.2,
formulas 4.5 and 4.6, with la from Table 4-4. Only the numbers are transcribed.

    transverse framing:   t = 667 s sqrt(f1 pPL / sigma_y) + tc     [mm]  (4.5)
    longitudinal framing: t = 667 s sqrt(p / (f2 sigma_y)) + tc     [mm]  (4.6)
    pPL = 0.75 p, p from section 4.2.2 with la = s (transverse) or 1.7 s
    f1 = 1.3 - 4.2 / (h/s + 1.8)^2, maximum 1.0
    f2 = 0.6 + 0.4 / (h/s) for h/s <= 1;  1.4 - 0.4 h/s for 1 <= h/s <= 1.8

Formula 4.6 uses p, not pPL, as printed on p.17 of the English, Finnish and
Swedish texts; the 0.75 factor applies to transverse framing only.

s is the frame spacing [m], h the load height of Table 4-1 [m], sigma_y the
yield stress [N/mm2] (235 for normal-strength steel) and tc the abrasion and
corrosion increment (normally 2 mm). The regulation gives no f2 above
h/s = 1.8, so longitudinal framing with h/s > 1.8 is refused. The ice-belt
vertical extent (section 4.3.1) and frames (section 4.4) are not calculated.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import non_negative, positive
from digitalmodel.naval_architecture.ice_class_pressure import (
    IceClassPressure,
    _text,
    fsicr_design_ice_pressure,
)

PLATE_PRESSURE_FACTOR = 0.75
NORMAL_STRENGTH_YIELD_MPA = 235.0
DEFAULT_CORROSION_ALLOWANCE_MM = 2.0
LONGITUDINAL_LOAD_LENGTH_FACTOR = 1.7  # Table 4-4, shell, longitudinal framing
F2_MAX_H_OVER_S = 1.8


@dataclass(frozen=True)
class IceShellPlating:
    framing: str
    pressure: IceClassPressure
    plate_pressure_MPa: float
    h_over_s: float
    f: float
    thickness_mm: float


def _framing(value: object) -> str:
    key = _text("framing", value).lower()
    if key not in ("transverse", "longitudinal"):
        raise ValueError(f"framing must be 'transverse' or 'longitudinal', got {value!r}")
    return key


def fsicr_shell_plate_thickness(
    ice_class: str,
    region: str,
    framing: str,
    displacement_t: float,
    engine_output_kw: float,
    frame_spacing_m: float,
    *,
    yield_stress_MPa: float = NORMAL_STRENGTH_YIELD_MPA,
    corrosion_allowance_mm: float = DEFAULT_CORROSION_ALLOWANCE_MM,
) -> IceShellPlating:
    """Return the ice-belt shell plate thickness t [mm] of FSICR 2021 section 4.3.2.

    Accepted inputs: ``ice_class`` and ``region`` as for
    ``fsicr_design_ice_pressure``; ``framing`` is "transverse" or
    "longitudinal" (text only, case and repeated spaces ignored).
    ``displacement_t`` (t), ``engine_output_kw`` (kW), ``frame_spacing_m``
    (s, m) and ``yield_stress_MPa`` (N/mm2) are finite and positive real
    scalars; ``corrosion_allowance_mm`` (tc, mm) is finite and non-negative.
    Booleans, NaN, infinity, None, complex, dates, masked values and text are
    refused. Longitudinal framing requires h/s <= 1.8.

    ``plate_pressure_MPa`` is the pressure in the plate formula: pPL = 0.75 p
    for transverse framing (4.5) and p for longitudinal framing (4.6).
    """
    frame = _framing(framing)
    s = positive("frame_spacing_m", frame_spacing_m)
    sigma_y = positive("yield_stress_MPa", yield_stress_MPa)
    tc = non_negative("corrosion_allowance_mm", corrosion_allowance_mm)

    la = s if frame == "transverse" else LONGITUDINAL_LOAD_LENGTH_FACTOR * s
    pressure = fsicr_design_ice_pressure(
        ice_class, region, displacement_t, engine_output_kw, la
    )
    h_over_s = pressure.load_height_m / s

    if frame == "transverse":
        f = min(1.0, 1.3 - 4.2 / (h_over_s + 1.8) ** 2)
        plate_p = PLATE_PRESSURE_FACTOR * pressure.pressure_MPa  # pPL, formula 4.5
        root = math.sqrt(f * plate_p / sigma_y)
    else:
        if h_over_s > F2_MAX_H_OVER_S:
            raise ValueError(
                f"longitudinal framing needs h/s <= {F2_MAX_H_OVER_S} (section 4.3.2), "
                f"got h/s = {h_over_s!r} for h = {pressure.load_height_m} m, s = {s} m"
            )
        f = 0.6 + 0.4 / h_over_s if h_over_s <= 1.0 else 1.4 - 0.4 * h_over_s
        plate_p = pressure.pressure_MPa  # p, formula 4.6 (no 0.75 factor)
        root = math.sqrt(plate_p / (f * sigma_y))

    return IceShellPlating(
        framing=frame, pressure=pressure, plate_pressure_MPa=plate_p,
        h_over_s=h_over_s, f=f, thickness_mm=667.0 * s * root + tc,
    )
