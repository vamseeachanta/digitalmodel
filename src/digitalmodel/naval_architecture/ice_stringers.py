"""Ice stringer section modulus and shear area, Finnish-Swedish ice classes (slice of #619).

Basis: Traficom regulation TRAFICOM/68863/03.04.01.00/2021, "Ice Class
Regulations and the Application Thereof" (issued 1 July 2021), section 4.5,
formulas 4.11 to 4.14, with la = span of stringer from Table 4-4 and m from
section 4.4.3. Only the numbers are transcribed.

    within the ice belt (4.5.1):
        Z = f6 f7 p h l^2 / (m sigma_y) 1e6                 [cm3]  (4.11)
        A = sqrt(3) f6 f7 f8 p h l / (2 sigma_y) 1e4        [cm2]  (4.12)
        f6 = 0.9, f7 = 1.8, f8 = 1.2
    outside the ice belt, supporting ice-strengthened frames (4.5.2):
        Z = f9 f10 p h l^2 / (m sigma_y) (1 - hs/ls) 1e6          [cm3]  (4.13)
        A = sqrt(3) f9 f10 f11 p h l / (2 sigma_y) (1 - hs/ls) 1e4 [cm2] (4.14)
        f9 = 0.80, f10 = 1.8, f11 = 1.2

p is the section 4.2.2 ice pressure [MPa] with la = l, h the load height of
Table 4-1 [m], l the stringer span [m], m = 13.3 for a continuous beam with
brackets (smaller where required), hs the distance to the ice belt [m] and
ls the distance to the adjacent ice stringer [m]. Where p h < 0.15 MN/m,
0.15 is used; for deck strips abreast of very long hatches (4.5.3) the
classification society may permit a lower value, never below 0.10. The
formulas give no requirement where hs >= ls, so that input is refused. The
hatch-cover deflection note of 4.5.3 and web frames (4.6) are not calculated.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import in_range, positive
from digitalmodel.naval_architecture.ice_class_pressure import (
    IceClassPressure,
    fsicr_design_ice_pressure,
)
from digitalmodel.naval_architecture.ice_frames import LONGITUDINAL_M
from digitalmodel.naval_architecture.ice_shell_plating import NORMAL_STRENGTH_YIELD_MPA

F6, F7, F8 = 0.9, 1.8, 1.2  # 4.5.1
F9, F10, F11 = 0.80, 1.8, 1.2  # 4.5.2
MIN_LOAD_PER_LENGTH = 0.15  # MN/m, 4.5.1 and 4.5.2
DECK_STRIP_MIN_LOAD_PER_LENGTH = 0.10  # MN/m, 4.5.3


@dataclass(frozen=True)
class IceStringerScantlings:
    location: str
    pressure: IceClassPressure
    boundary_factor: float
    load_per_length_MN_per_m: float
    outside_factor: float | None
    section_modulus_cm3: float
    shear_area_cm2: float


def _on_edge(value: float, limit: float) -> float:
    return limit if math.isclose(value, limit, rel_tol=1e-9) else value


def fsicr_stringer_scantlings(
    ice_class: str,
    region: str,
    displacement_t: float,
    engine_output_kw: float,
    span_m: float,
    *,
    boundary_factor: float | None = None,
    yield_stress_MPa: float = NORMAL_STRENGTH_YIELD_MPA,
    distance_to_ice_belt_m: float | None = None,
    distance_to_adjacent_stringer_m: float | None = None,
    min_load_per_length_MN_per_m: float = MIN_LOAD_PER_LENGTH,
) -> IceStringerScantlings:
    """Return the required ice stringer section modulus Z [cm3] and shear area A [cm2] of FSICR 2021 4.5.

    Accepted inputs: ``ice_class`` and ``region`` as for
    ``fsicr_design_ice_pressure``. ``displacement_t`` (t),
    ``engine_output_kw`` (kW), ``span_m`` (l, m) and ``yield_stress_MPa``
    (N/mm2) are finite and positive real scalars. ``boundary_factor`` is m in
    (0, 13.3], default 13.3. A stringer within the ice belt takes neither
    distance; a stringer outside it takes both ``distance_to_ice_belt_m``
    (hs) and ``distance_to_adjacent_stringer_m`` (ls), finite and positive,
    with hs < ls. ``min_load_per_length_MN_per_m`` is the p h floor in
    [0.10, 0.15] MN/m, default 0.15; a value below 0.15 applies only to deck
    strips abreast of very long hatches where the classification society
    permits it. Booleans, NaN, infinity, None (except the defaults), complex,
    dates, masked values and text are refused. Values within rel_tol 1e-9 of
    a limit count as on it.
    """
    span = positive("span_m", span_m)
    sigma_y = positive("yield_stress_MPa", yield_stress_MPa)
    if boundary_factor is None:
        m = LONGITUDINAL_M
    else:
        m = in_range("boundary_factor", _on_edge(positive("boundary_factor", boundary_factor),
                                                 LONGITUDINAL_M), 0.0, LONGITUDINAL_M,
                     low_inclusive=False)
    floor = positive("min_load_per_length_MN_per_m", min_load_per_length_MN_per_m)
    floor = _on_edge(_on_edge(floor, DECK_STRIP_MIN_LOAD_PER_LENGTH), MIN_LOAD_PER_LENGTH)
    floor = in_range("min_load_per_length_MN_per_m", floor,
                     DECK_STRIP_MIN_LOAD_PER_LENGTH, MIN_LOAD_PER_LENGTH)

    hs, ls = distance_to_ice_belt_m, distance_to_adjacent_stringer_m
    if (hs is None) != (ls is None):
        raise ValueError("a stringer outside the ice belt needs both distance_to_ice_belt_m (hs) "
                         "and distance_to_adjacent_stringer_m (ls)")
    outside = None
    if hs is not None:
        hs = positive("distance_to_ice_belt_m", hs)
        ls = positive("distance_to_adjacent_stringer_m", ls)
        ratio = hs / ls
        if ratio >= 1.0 or math.isclose(ratio, 1.0, rel_tol=1e-9):
            raise ValueError(f"formulas 4.13 and 4.14 need hs < ls, got hs = {hs} m, ls = {ls} m")
        outside = 1.0 - ratio

    pressure = fsicr_design_ice_pressure(ice_class, region, displacement_t, engine_output_kw, span)
    ph = max(pressure.pressure_MPa * pressure.load_height_m, floor)

    if outside is None:
        z = F6 * F7 * ph * span**2 / (m * sigma_y) * 1e6
        a = math.sqrt(3.0) * F6 * F7 * F8 * ph * span / (2.0 * sigma_y) * 1e4
        return IceStringerScantlings("within", pressure, m, ph, None, z, a)
    z = F9 * F10 * ph * span**2 / (m * sigma_y) * outside * 1e6
    a = math.sqrt(3.0) * F9 * F10 * F11 * ph * span / (2.0 * sigma_y) * outside * 1e4
    return IceStringerScantlings("outside", pressure, m, ph, outside, z, a)
