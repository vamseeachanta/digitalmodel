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

Limits are judged with ``digitalmodel.common.limits.within_limit``: a value
within 1e-9 relative of a limit counts as on it (1 h built from ten 0.1 h
steps is 1 h).
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping

from digitalmodel.common.limits import within_limit
from digitalmodel.power.datacenter.abs_fire_safety import _real

EMERGENCY_TAKEOVER_MAX_S = 45.0  # 1/9 ii; barges on shore power via 2/17; not 2/21
# Unit types to which the 1/9 ii takeover limit applies. 2/21 replaces 2/12 to
# 2/19 (and so 2/17's reference to 1/9) for a jetty-moored barge; 2/21.2 sets
# no takeover time.
TAKEOVER_LIMITED_UNIT_TYPES = frozenset({"offshore", "barge_near_shore"})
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

    The duration must be at least the value for the unit type. ``"offshore"``
    applies 1/9, which covers an offshore unit whose marine-system power comes
    from an external supply; it is applied here to every offshore unit.

    The 45 s takeover limit (1/9 ii) applies to ``"offshore"``, where
    ``takeover_s`` is required, and to ``"barge_near_shore"`` (2/17 brings in
    1/9), where it is checked when given. It does not apply to
    ``"jetty_moored_barge"``: 2/21 replaces 2/12 to 2/19 and 2/21.2 sets no
    takeover time, so a given ``takeover_s`` is validated but not compared.
    """
    required = emergency_duration_required_h(unit_type)
    duration = _real("duration_h", duration_h)
    if takeover_s is None:
        if unit_type == "offshore":
            raise ValueError("takeover_s is required for an offshore unit (1/9 ii)")
        takeover_ok = True
    else:
        takeover = _real("takeover_s", takeover_s)
        takeover_ok = (
            unit_type not in TAKEOVER_LIMITED_UNIT_TYPES
            or within_limit(takeover, EMERGENCY_TAKEOVER_MAX_S)
        )
    return within_limit(required, duration) and takeover_ok


def bilge_pumps_ok(
    pump_capacities_m3h: Iterable[float], cooling_water_below_deck: bool
) -> bool:
    """True when a barge has at least 2 power bilge pumps of 11.0 m3/h each (2/8).

    2/8 is a Section 2 clause for data-centre barges; for an offshore unit,
    1/4 sends below-deck cooling water to the Offshore Rules, so do not use
    this screen there. 2/8 applies where cooling water runs below deck;
    otherwise this returns True. Pumps smaller than 11.0 m3/h are not counted
    toward the 2. Pass one capacity per pump as a sequence (list, tuple,
    NumPy array or pandas Series): a set merges equal capacities and a dict
    counts its keys.
    """
    if not isinstance(cooling_water_below_deck, bool):
        raise TypeError("cooling_water_below_deck must be a bool")
    if isinstance(pump_capacities_m3h, (str, bytes, Mapping)) or not isinstance(
        pump_capacities_m3h, Iterable
    ):
        raise TypeError("pump_capacities_m3h must be a sequence of numbers")
    capacities = [
        _real(f"pump_capacities_m3h[{i}]", c) for i, c in enumerate(pump_capacities_m3h)
    ]
    if not cooling_water_below_deck:
        return True
    big_enough = sum(1 for c in capacities if within_limit(BILGE_PUMP_MIN_CAPACITY_M3H, c))
    return big_enough >= BILGE_PUMP_MIN_COUNT
