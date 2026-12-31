"""Ice-strengthened frame section modulus and shear area, Finnish-Swedish ice classes (slice of #619).

Basis: Traficom regulation TRAFICOM/68863/03.04.01.00/2021, "Ice Class
Regulations and the Application Thereof" (issued 1 July 2021), sections
4.4.2.1 and 4.4.3, formulas 4.7 to 4.10, Table 4-7 (m0) and la from
Table 4-4. Only the numbers are transcribed.

    transverse:   Z = p s h l / (mt sigma_y) 1e6         [cm3]   (4.7)
                  A = sqrt(3) f3 p h s / (2 sigma_y) 1e4  [cm2]   (4.8)
                  mt = 7 m0 / (7 - 5 h/l), f3 = 1.2, la = s
                  m0 = 7, 6, 5.7 or 5 (Table 4-7)
    longitudinal: Z = f4 p h l^2 / (m sigma_y) 1e6          [cm3]  (4.9)
                  A = sqrt(3) f4 f5 p h l / (2 sigma_y) 1e4  [cm2]  (4.10)
                  f4 = 1 - 0.2 h/s, f5 = 2.16, la = l
                  m = 13.3 for a continuous beam with brackets (smaller where required)

p is the section 4.2.2 ice pressure [MPa], s the frame spacing [m], h the
load height of Table 4-1 [m], l the frame span [m] and sigma_y the yield
stress [N/mm2]. The formulas give no requirement where 7 - 5 h/l <= 0
(h/l >= 1.4) or f4 <= 0 (h/s >= 5), so those inputs are refused. The
vertical extent of framing (4.4.1), the 15 % span exemption, end
attachments (4.4.2.2, 4.4.2.3, 4.4.4), stringers and web frames are not
calculated.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import in_range, positive
from digitalmodel.naval_architecture.ice_class_pressure import (
    IceClassPressure,
    fsicr_design_ice_pressure,
)
from digitalmodel.naval_architecture.ice_shell_plating import (
    NORMAL_STRENGTH_YIELD_MPA,
    _framing,
)

TRANSVERSE_M0 = (7.0, 6.0, 5.7, 5.0)  # Table 4-7
LONGITUDINAL_M = 13.3
F3 = 1.2
F5 = 2.16
MT_H_OVER_L_LIMIT = 1.4  # 7 - 5 h/l = 0
F4_H_OVER_S_LIMIT = 5.0  # 1 - 0.2 h/s = 0


@dataclass(frozen=True)
class IceFrameScantlings:
    framing: str
    pressure: IceClassPressure
    boundary_factor: float
    mt: float | None
    f4: float | None
    section_modulus_cm3: float
    shear_area_cm2: float


def _at_or_above(value: float, limit: float) -> bool:
    return value >= limit or math.isclose(value, limit, rel_tol=1e-9)


def _m0(value: object) -> float:
    if value is None:
        raise ValueError(f"transverse framing needs boundary_factor m0 from Table 4-7 {TRANSVERSE_M0}")
    m0 = positive("boundary_factor", value)
    for table in TRANSVERSE_M0:
        if math.isclose(m0, table, rel_tol=1e-9):
            return table
    raise ValueError(f"boundary_factor m0 must be one of Table 4-7 {TRANSVERSE_M0}, got {value!r}")


def fsicr_frame_scantlings(
    ice_class: str,
    region: str,
    framing: str,
    displacement_t: float,
    engine_output_kw: float,
    frame_spacing_m: float,
    span_m: float,
    *,
    boundary_factor: float | None = None,
    yield_stress_MPa: float = NORMAL_STRENGTH_YIELD_MPA,
) -> IceFrameScantlings:
    """Return the required frame section modulus Z [cm3] and shear area A [cm2] of FSICR 2021 4.4.

    Accepted inputs: ``ice_class`` and ``region`` as for
    ``fsicr_design_ice_pressure``; ``framing`` is "transverse" or
    "longitudinal" (text only, case and repeated spaces ignored).
    ``displacement_t`` (t), ``engine_output_kw`` (kW), ``frame_spacing_m``
    (s, m), ``span_m`` (l, m) and ``yield_stress_MPa`` (N/mm2) are finite
    and positive real scalars. ``boundary_factor`` is m0 for transverse
    framing, required, one of 7, 6, 5.7 or 5 (Table 4-7); for longitudinal
    framing it is m in (0, 13.3], default 13.3. Booleans, NaN, infinity,
    None (except the longitudinal default), complex, dates, masked values and
    text are refused. Transverse framing requires h/l < 1.4 and longitudinal
    framing h/s < 5.
    """
    frame = _framing(framing)
    s = positive("frame_spacing_m", frame_spacing_m)
    span = positive("span_m", span_m)
    sigma_y = positive("yield_stress_MPa", yield_stress_MPa)
    if frame == "transverse":
        m = _m0(boundary_factor)
    elif boundary_factor is None:
        m = LONGITUDINAL_M
    else:
        m = in_range("boundary_factor", boundary_factor, 0.0, LONGITUDINAL_M, low_inclusive=False)

    la = s if frame == "transverse" else span
    pressure = fsicr_design_ice_pressure(ice_class, region, displacement_t, engine_output_kw, la)
    p = pressure.pressure_MPa
    h = pressure.load_height_m

    if frame == "transverse":
        if _at_or_above(h / span, MT_H_OVER_L_LIMIT):
            raise ValueError(
                f"transverse framing needs h/l < {MT_H_OVER_L_LIMIT} (mt, section 4.4.2.1), "
                f"got h/l = {h / span:.4g} for h = {h} m, l = {span} m"
            )
        mt = 7.0 * m / (7.0 - 5.0 * h / span)
        z = p * s * h * span / (mt * sigma_y) * 1e6
        a = math.sqrt(3.0) * F3 * p * h * s / (2.0 * sigma_y) * 1e4
        return IceFrameScantlings(frame, pressure, m, mt, None, z, a)

    if _at_or_above(h / s, F4_H_OVER_S_LIMIT):
        raise ValueError(
            f"longitudinal framing needs h/s < {F4_H_OVER_S_LIMIT} (f4, section 4.4.3), "
            f"got h/s = {h / s:.4g} for h = {h} m, s = {s} m"
        )
    f4 = 1.0 - 0.2 * h / s
    z = f4 * p * h * span**2 / (m * sigma_y) * 1e6
    a = math.sqrt(3.0) * f4 * F5 * p * h * span / (2.0 * sigma_y) * 1e4
    return IceFrameScantlings(frame, pressure, m, None, f4, z, a)
