"""Emergency power and bilge screen for floating data centres.

Source: ABS Requirements for Data Centers for Marine and Offshore
Applications, October 2026 edition. Clause numbers and values only; see
``docs/research/ai-compute-infrastructure/abs-data-center-requirements-map.md``
(rows R08 to R11 and R14). Screening result only: verify with a qualified
engineer before use.

Accepted input domain: unit types are the strings in
``EMERGENCY_DURATION_H``. Every numeric input is a finite real number (Python
or NumPy int or float) of zero or more. Booleans, None, strings, NaN and
infinity raise TypeError or ValueError.
"""

from __future__ import annotations

from collections.abc import Iterable

from digitalmodel.power.datacenter.abs_fire_safety import _real

EMERGENCY_TAKEOVER_MAX_S = 45.0  # 1/9 ii, offshore unit
# Minimum emergency supply duration by unit type, hours.
EMERGENCY_DURATION_H = {
    "offshore": 18.0,  # 1/9 iii, offshore unit on external power
    "barge_near_shore": 6.0,  # 2/16, 2/17, barge within 5 NM of shore
    "jetty_moored_barge": 1.0,  # 2/21.2, self-contained supply
}
BILGE_PUMP_MIN_COUNT = 2  # 2/8
BILGE_PUMP_MIN_CAPACITY_M3H = 11.0  # 2/8, each pump


def emergency_duration_required_h(unit_type: str) -> float:
    """Minimum emergency power duration in hours for a unit type."""
    if not isinstance(unit_type, str):
        raise TypeError(f"unit_type must be a string, got {unit_type!r}")
    if unit_type not in EMERGENCY_DURATION_H:
        raise ValueError(
            f"unit_type must be one of {sorted(EMERGENCY_DURATION_H)}, got {unit_type!r}"
        )
    return EMERGENCY_DURATION_H[unit_type]


def emergency_power_ok(
    unit_type: str, duration_h: float, takeover_s: float | None = None
) -> bool:
    """True when the emergency source meets 1/9 (offshore) or 2/16, 2/17, 2/21.2 (barges).

    The duration must be at least the value for the unit type. For an
    offshore unit the source must also take load within 45 s, so
    ``takeover_s`` is required there; for barges it is checked only if given.
    """
    required = emergency_duration_required_h(unit_type)
    duration = _real("duration_h", duration_h)
    if takeover_s is None:
        if unit_type == "offshore":
            raise ValueError("takeover_s is required for an offshore unit (1/9 ii)")
        takeover_ok = True
    else:
        takeover_ok = _real("takeover_s", takeover_s) <= EMERGENCY_TAKEOVER_MAX_S
    return duration >= required and takeover_ok


def bilge_pumps_ok(
    pump_capacities_m3h: Iterable[float], cooling_water_below_deck: bool
) -> bool:
    """True when at least 2 power bilge pumps each give at least 11.0 m3/h (2/8).

    2/8 applies where cooling water runs below deck; otherwise this returns
    True. Pumps smaller than 11.0 m3/h are not counted toward the 2.
    """
    if not isinstance(cooling_water_below_deck, bool):
        raise TypeError("cooling_water_below_deck must be a bool")
    if isinstance(pump_capacities_m3h, (str, bytes)) or not isinstance(
        pump_capacities_m3h, Iterable
    ):
        raise TypeError("pump_capacities_m3h must be a sequence of numbers")
    capacities = [
        _real(f"pump_capacities_m3h[{i}]", c) for i, c in enumerate(pump_capacities_m3h)
    ]
    if not cooling_water_below_deck:
        return True
    big_enough = sum(1 for c in capacities if c >= BILGE_PUMP_MIN_CAPACITY_M3H)
    return big_enough >= BILGE_PUMP_MIN_COUNT
