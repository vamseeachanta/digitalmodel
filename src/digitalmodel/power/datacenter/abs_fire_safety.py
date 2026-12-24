"""Server-space fire-safety screen for floating data centres.

Source: ABS Requirements for Data Centers for Marine and Offshore
Applications, October 2026 edition. Clause numbers and values only; see
``docs/research/ai-compute-infrastructure/abs-data-center-requirements-map.md``
(rows R01 to R06, R15 and R20). Screening result only: verify with a qualified
engineer before use.

Accepted input domain: every numeric input is a real number (Python or NumPy
int or float) that is finite. Sizes, energies, areas and distances must be
zero or more; a flash point may be any finite temperature in degC. Booleans,
None, strings, NaN and infinity raise TypeError or ValueError.
"""

from __future__ import annotations

import math
import numbers

import numpy as np

OIL_TRANSFORMER_KVA_LIMIT = 10.0  # 1/6.1 vi, category A above this
COOLANT_FLASH_POINT_C_LIMIT = 135.0  # 1/6.1 vii, category A below this
LI_ION_KWH_LIMIT = 20.0  # 1/6.1 viii, 1/8, applies above this
# 2/13 (data-centre barge within 5 NM of shore) sets no threshold: every
# lithium-ion battery for the data-centre operation needs a recognised
# standard and third-party certification.
LI_ION_CONTROL_STATION_KWH_LIMIT = 2.0  # 1/8, applies above this
CALL_POINT_MAX_DISTANCE_M = 20.0  # 1/6.4
ESCAPE_MIN_WIDTH_M = 0.71  # 2/11
DEAD_END_MAX_LENGTH_M = 7.0  # 2/11
# 1/6.3: (area above which the count applies, count), highest first.
_EXTINGUISHER_STEPS = ((3500.0, 8), (2500.0, 6), (1600.0, 4), (250.0, 2))


def _real(name: str, value: object, *, non_negative: bool = True) -> float:
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Real):
        raise TypeError(f"{name} must be a real number, got {value!r}")
    out = float(value)
    if not math.isfinite(out):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if non_negative and out < 0:
        raise ValueError(f"{name} must be zero or more, got {value!r}")
    return out


def server_space_category(
    oil_transformer_kva: float | None = None,
    coolant_flash_point_c: float | None = None,
    li_ion_battery_kwh: float | None = None,
) -> str:
    """Classify a server space under 1/6.1.

    Returns ``"category_a"`` (machinery space of category A) when an
    oil-filled transformer is above 10 kVA or a coolant flash point is below
    135 degC; else ``"other_machinery"`` when a lithium-ion battery is above
    20 kWh; else ``"server_space"``. ``None`` means the item is absent.
    """
    if oil_transformer_kva is not None:
        if _real("oil_transformer_kva", oil_transformer_kva) > OIL_TRANSFORMER_KVA_LIMIT:
            return "category_a"
    if coolant_flash_point_c is not None:
        flash = _real("coolant_flash_point_c", coolant_flash_point_c, non_negative=False)
        if flash < COOLANT_FLASH_POINT_C_LIMIT:
            return "category_a"
    if li_ion_battery_kwh is not None and battery_requirements_apply(li_ion_battery_kwh):
        return "other_machinery"
    return "server_space"


def battery_requirements_apply(
    energy_kwh: float,
    in_control_station: bool = False,
    data_centre_barge: bool = False,
) -> bool:
    """True when the lithium-ion battery requirements apply.

    Offshore data centre (Section 1): above 20 kWh, or above 2 kWh in a
    control station (1/6.1 viii, 1/8). Data-centre barge within 5 NM of shore
    (``data_centre_barge=True``): at any energy (2/13 sets no threshold).
    """
    if not isinstance(in_control_station, bool):
        raise TypeError("in_control_station must be a bool")
    if not isinstance(data_centre_barge, bool):
        raise TypeError("data_centre_barge must be a bool")
    energy = _real("energy_kwh", energy_kwh)
    if data_centre_barge:
        return True
    limit = LI_ION_CONTROL_STATION_KWH_LIMIT if in_control_station else LI_ION_KWH_LIMIT
    return energy > limit


def portable_extinguisher_count(floor_area_m2: float) -> int:
    """Portable C-II extinguishers for a server space floor area (1/6.3).

    1 below 250 m2; 2 above 250; 4 above 1600; 6 above 2500; 8 above 3500.
    The edition does not set the count at exactly 250 m2; this screen
    assumes the higher count (2) there.
    """
    area = _real("floor_area_m2", floor_area_m2)
    for threshold, count in _EXTINGUISHER_STEPS:
        if area > threshold:
            return count
    return 2 if area == 250.0 else 1


def manual_call_point_ok(max_distance_m: float) -> bool:
    """True when no point is more than 20 m from a manual call point (1/6.4)."""
    return _real("max_distance_m", max_distance_m) <= CALL_POINT_MAX_DISTANCE_M


def escape_route_ok(width_m: float, dead_end_m: float) -> bool:
    """True when the route is at least 0.71 m wide and no dead end exceeds 7 m (2/11)."""
    width = _real("width_m", width_m)
    dead_end = _real("dead_end_m", dead_end_m)
    return width >= ESCAPE_MIN_WIDTH_M and dead_end <= DEAD_END_MAX_LENGTH_M
