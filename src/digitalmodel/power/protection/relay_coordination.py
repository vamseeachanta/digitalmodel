"""Protection relay coordination per IEEE C37.112.

Implements overcurrent (50/51) and differential (87) relay models,
IEEE C37.112 standard inverse-time characteristic curves, coordination
grading margin checks, and time-current intersection finding.

References
----------
IEEE C37.112-2018 — IEEE Standard Inverse-Time Characteristic
Equations for Overcurrent Relays.
"""

from __future__ import annotations

import math
import operator
from dataclasses import dataclass
from enum import Enum
from typing import Optional

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit


# ── Enums ───────────────────────────────────────────────────────────


class RelayType(Enum):
    """Protection relay function number classification.

    Attributes
    ----------
    OVERCURRENT_50 : str
        Instantaneous overcurrent (ANSI 50).
    OVERCURRENT_51 : str
        Time-overcurrent (ANSI 51).
    DIFFERENTIAL_87 : str
        Differential protection (ANSI 87).
    """

    OVERCURRENT_50 = "overcurrent_50"
    OVERCURRENT_51 = "overcurrent_51"
    DIFFERENTIAL_87 = "differential_87"


class CurveType(Enum):
    """IEEE C37.112 inverse-time characteristic curve types.

    Attributes
    ----------
    MODERATELY_INVERSE : str
        Moderately inverse (MI) curve.
    VERY_INVERSE : str
        Very inverse (VI) curve.
    EXTREMELY_INVERSE : str
        Extremely inverse (EI) curve.
    DEFINITE_TIME : str
        Definite-time characteristic (flat).
    """

    MODERATELY_INVERSE = "moderately_inverse"
    VERY_INVERSE = "very_inverse"
    EXTREMELY_INVERSE = "extremely_inverse"
    DEFINITE_TIME = "definite_time"


# ── IEEE C37.112 curve constants ────────────────────────────────────
# t = TDS * (A / ((I/Ip)^p - 1) + B)

_CURVE_CONSTANTS: dict[CurveType, tuple[float, float, float]] = {
    CurveType.MODERATELY_INVERSE: (0.0515, 0.114, 0.02),
    CurveType.VERY_INVERSE: (19.61, 0.491, 2.0),
    CurveType.EXTREMELY_INVERSE: (28.2, 0.1217, 2.0),
}


# ── Input checks ────────────────────────────────────────────────────


def _require_finite(name: str, value: float) -> None:
    """Raise ValueError if *value* is NaN or infinite."""
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value}")


def _require_positive(name: str, value: float) -> None:
    """Raise ValueError if *value* is not finite or not positive."""
    _require_finite(name, value)
    if value <= 0:
        raise ValueError(f"{name} must be positive, got {value}")


# ── Dataclasses ─────────────────────────────────────────────────────


@dataclass
class OvercurrentRelay:
    """Overcurrent relay settings (ANSI 50/51).

    Parameters
    ----------
    relay_id : str
        Unique relay identifier.
    relay_type : RelayType
        OVERCURRENT_50 or OVERCURRENT_51.
    curve_type : CurveType
        Inverse-time curve characteristic.
    pickup_current_A : float
        Pickup (threshold) current [A]. Must be positive.
    time_dial_setting : float
        Time dial setting (TDS). Must be positive.
    instantaneous_pickup_A : float | None
        Instantaneous element pickup [A], if enabled. Positive and
        finite when given. :func:`coordination_check` treats it as an
        ideal instantaneous element (0 s, no breaker opening time); the
        timed-curve functions do not use it.
    """

    relay_id: str
    relay_type: RelayType
    curve_type: CurveType
    pickup_current_A: float
    time_dial_setting: float
    instantaneous_pickup_A: Optional[float] = None

    def __post_init__(self) -> None:
        _require_positive("pickup_current_A", self.pickup_current_A)
        _require_positive("time_dial_setting", self.time_dial_setting)
        if self.instantaneous_pickup_A is not None:
            _require_positive("instantaneous_pickup_A", self.instantaneous_pickup_A)


@dataclass
class DifferentialRelay:
    """Differential relay settings (ANSI 87).

    Parameters
    ----------
    relay_id : str
        Unique relay identifier.
    slope_percent : float
        Percentage slope setting [%]. Must be between 0 and 100.
    minimum_operate_current_A : float
        Minimum differential current to operate [A]. Must be positive
        and finite.
    restraint_current_A : float
        Restraint current setting [A]. Must be finite and not negative.
    """

    relay_id: str
    slope_percent: float
    minimum_operate_current_A: float
    restraint_current_A: float

    def __post_init__(self) -> None:
        if not (0 < self.slope_percent <= 100):
            raise ValueError(
                f"slope_percent must be between 0 and 100, got {self.slope_percent}"
            )
        _require_positive("minimum_operate_current_A", self.minimum_operate_current_A)
        _require_finite("restraint_current_A", self.restraint_current_A)
        if self.restraint_current_A < 0:
            raise ValueError(
                f"restraint_current_A must not be negative, got {self.restraint_current_A}"
            )


# ── IEEE C37.112 inverse-time curve ────────────────────────────────


def inverse_time_curve(
    fault_current_A: float,
    pickup_current_A: float,
    time_dial_setting: float,
    curve_type: CurveType,
) -> float:
    """Calculate relay operating time per IEEE C37.112.

    t = TDS * (A / ((I/Ip)^p - 1) + B)

    For DEFINITE_TIME, operating time equals the time dial setting.

    Parameters
    ----------
    fault_current_A : float
        Fault current magnitude [A].
    pickup_current_A : float
        Relay pickup current [A].
    time_dial_setting : float
        Time dial setting (TDS).
    curve_type : CurveType
        Inverse-time curve characteristic.

    Returns
    -------
    float
        Operating time [s].

    Raises
    ------
    ValueError
        If any input is not finite (NaN or infinite), if the pickup
        current or time dial is not positive, or if the fault current
        does not exceed the pickup current.
    """
    _require_finite("fault_current_A", fault_current_A)
    _require_positive("pickup_current_A", pickup_current_A)
    _require_positive("time_dial_setting", time_dial_setting)
    if fault_current_A <= pickup_current_A:
        raise ValueError(
            f"Fault current ({fault_current_A} A) must exceed "
            f"pickup current ({pickup_current_A} A)"
        )

    if curve_type == CurveType.DEFINITE_TIME:
        return time_dial_setting

    A, B, p = _CURVE_CONSTANTS[curve_type]
    M = (fault_current_A / pickup_current_A) ** p - 1.0
    return time_dial_setting * (A / M + B)


# ── Coordination check ─────────────────────────────────────────────


def coordination_check(
    upstream: OvercurrentRelay,
    downstream: OvercurrentRelay,
    fault_current_A: float,
    min_margin_s: float = 0.3,
) -> dict:
    """Check grading margin between upstream and downstream relays.

    The upstream relay must operate slower than the downstream relay
    by at least ``min_margin_s`` seconds at the given fault current.

    Parameters
    ----------
    upstream : OvercurrentRelay
        Upstream (backup) relay.
    downstream : OvercurrentRelay
        Downstream (primary) relay.
    fault_current_A : float
        Fault current for the coordination study [A].
    min_margin_s : float
        Minimum required grading margin [s]. Default 0.3 s. Must be
        finite and not negative: a negative margin would pass a pair
        whose upstream relay operates first.

    Returns
    -------
    dict
        Keys: ``pass`` (bool), ``margin_s`` (float),
        ``upstream_time_s`` (float), ``downstream_time_s`` (float).

    Raises
    ------
    ValueError
        If ``min_margin_s`` is not finite or is negative, or as
        :func:`inverse_time_curve` raises.
    """
    _require_finite("min_margin_s", min_margin_s)
    if min_margin_s < 0:
        raise ValueError(f"min_margin_s must not be negative, got {min_margin_s}")
    _require_finite("fault_current_A", fault_current_A)

    def trip_time(relay: OvercurrentRelay) -> float:
        # Ideal instantaneous element, excluding breaker opening time.
        if relay.instantaneous_pickup_A is not None and fault_current_A >= relay.instantaneous_pickup_A:
            return 0.0
        return inverse_time_curve(
            fault_current_A, relay.pickup_current_A, relay.time_dial_setting, relay.curve_type,
        )

    t_up = trip_time(upstream)
    t_down = trip_time(downstream)
    margin = t_up - t_down
    return {
        "pass": within_limit(min_margin_s, margin),
        "margin_s": margin,
        "upstream_time_s": t_up,
        "downstream_time_s": t_down,
    }


# ── Time-current intersection ──────────────────────────────────────


def time_current_intersection(
    relay1: OvercurrentRelay,
    relay2: OvercurrentRelay,
    current_range: tuple[float, float],
    tolerance: float = 1e-3,
    max_iterations: int = 100,
) -> tuple[float, float] | None:
    """Find the current at which two relays have equal operating time.

    Scan the timed curves in ascending log-current order and bisect the
    first bracket. A tangency or two roots within one interval can be missed.

    Parameters
    ----------
    relay1 : OvercurrentRelay
        First timed curve with finite positive pickup and dial.
    relay2 : OvercurrentRelay
        Second timed curve with finite positive pickup and dial.
    current_range : tuple[float, float]
        Two finite nonnegative real bounds in A. The lower bound is
        clipped above pickup. An empty effective interval returns None.
    tolerance : float
        Finite positive real convergence tolerance on current [A].
    max_iterations : int
        Nonnegative integer bisection limit. Zero disables bisection.

    Returns
    -------
    tuple[float, float] | None
        (intersection_current_A, operating_time_s) or None if no
        intersection is bracketed in the given range.
    """
    bounds = validate.non_negative_values("current_range", current_range)
    if bounds.shape != (2,):
        raise ValueError("current_range must contain exactly two scalar bounds")
    i_lo, i_hi = bounds.tolist()
    tolerance = validate.positive("tolerance", tolerance)
    validate.non_negative("max_iterations", max_iterations)
    try:
        max_iterations = operator.index(max_iterations)
    except TypeError as exc:
        raise TypeError("max_iterations must be an integer") from exc

    curves = []
    for relay in (relay1, relay2):
        if not isinstance(relay, OvercurrentRelay) or not isinstance(relay.curve_type, CurveType):
            raise TypeError("Each relay must be an OvercurrentRelay with a CurveType")
        pickup = validate.positive("pickup_current_A", relay.pickup_current_A)
        dial = validate.positive("time_dial_setting", relay.time_dial_setting)
        curves.append((pickup, dial, relay.curve_type))

    first, second = curves
    # Both relays must operate throughout the effective search interval.
    i_lo = max(i_lo, max(first[0], second[0]) * 1.01)
    if i_lo >= i_hi:
        return None

    def _delta(current: float) -> float:
        return inverse_time_curve(current, *first) - inverse_time_curve(current, *second)

    def crossing(current: float) -> tuple[float, float]:
        return current, inverse_time_curve(current, *first)

    d_lo = _delta(i_lo)
    if d_lo == 0:
        return crossing(i_lo)

    # Equal endpoint signs can enclose more than one crossing.
    start = i_lo
    intervals = 256
    for k in range(1, intervals + 1):
        current = i_hi if k == intervals else start * (i_hi / start) ** (k / intervals)
        delta = _delta(current)
        if delta == 0:  # an exact root, the upper endpoint included, only once the scan reaches it
            return crossing(current)
        if d_lo * delta < 0:
            i_hi = current
            break
        i_lo, d_lo = current, delta
    else:
        return None

    for _ in range(max_iterations):
        i_mid = (i_lo + i_hi) / 2.0
        d_mid = _delta(i_mid)

        if d_mid == 0 or (i_hi - i_lo) / 2.0 < tolerance:
            return crossing(i_mid)

        if d_lo * d_mid < 0:
            i_hi = i_mid
        else:
            i_lo = i_mid
            d_lo = d_mid

    return None
