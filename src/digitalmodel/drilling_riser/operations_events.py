"""Storm hang-off and loss-of-position screens for a generic drilling riser.

Companion to :mod:`digitalmodel.drilling_riser.operations_envelope`.

Hang-off: the disconnected riser is a uniform elastic bar, moved at the top by the
vessel and carrying the lower marine riser package as an end mass. Near its axial
natural period the tension swing grows and the riser can go into compression.

Loss of position: one-degree-of-freedom drift of the vessel under wind, current and
mean wave-drift force, with or without a thrust fault. Mean wave drift is bounded by
full reflection, ``rho g Hs^2 / 16`` per metre (compare issue #4864). Watch circles
follow ABS, Guidance Notes on Drilling Riser Analysis (2017), Section 11: find the
point of disconnect, then step back by the disconnect time and the preparation time.

Screening only. Riser restoring force, yaw and slow wave-drift variation are left out.
"""

from __future__ import annotations

import cmath
import math
from dataclasses import dataclass
from typing import Optional

import numpy as np

from digitalmodel.common.validate import positive
from digitalmodel.common import validate as _v

G = 9.80665


@dataclass(frozen=True)
class HungRiser:
    length_m: float
    axial_stiffness_n: float  #: EA
    moving_mass_kg_m: float  #: mass that moves axially, per metre
    weight_in_water_n_m: float
    end_mass_kg: float  #: package mass with entrained and added water
    end_weight_n: float  #: package weight in water
    damping_ratio: float = 0.05

    @property
    def static_top_tension_n(self) -> float:
        return self.weight_in_water_n_m * self.length_m + self.end_weight_n

    def natural_period_s(self) -> float:
        """First axial period: x tan(x) = (riser mass) / (end mass).

        Raises ValueError unless length, stiffness and both masses are finite
        and positive: a zero length has no period, not a period of 0 s.
        """
        for name in ("length_m", "axial_stiffness_n", "moving_mass_kg_m", "end_mass_kg"):
            positive(name, getattr(self, name))
        target = self.moving_mass_kg_m * self.length_m / self.end_mass_kg
        low, high = 1e-9, math.pi / 2 - 1e-9
        for _ in range(200):
            mid = 0.5 * (low + high)
            low, high = (mid, high) if mid * math.tan(mid) < target else (low, mid)
        speed = math.sqrt(self.axial_stiffness_n / self.moving_mass_kg_m)
        return 2.0 * math.pi * self.length_m / (low * speed)

    def tension_per_metre_heave(self, period_s: float, nodes: int = 201) -> np.ndarray:
        """Dynamic tension amplitude along the riser (top first) for 1 m heave amplitude."""
        if period_s <= 0:
            raise ValueError("period_s must be positive")
        omega = 2.0 * math.pi / period_s
        ea = self.axial_stiffness_n * (1.0 + 2.0j * self.damping_ratio)
        k = omega * cmath.sqrt(self.moving_mass_kg_m / ea)
        kl = k * self.length_m
        inertia = omega**2 * self.end_mass_kg
        b = (inertia * cmath.cos(kl) + ea * k * cmath.sin(kl)) / (
            ea * k * cmath.cos(kl) - inertia * cmath.sin(kl)
        )
        s = np.linspace(0.0, self.length_m, nodes)
        return np.abs(ea * k * (-np.sin(k * s) + b * np.cos(k * s)))

    def heave_limit_m(self, period_s: float, top_rating_n: float) -> tuple[float, str]:
        """Heave amplitude that first gives compression or reaches the top rating."""
        swing = self.tension_per_metre_heave(period_s)
        s = np.linspace(0.0, self.length_m, swing.size)
        static = self.static_top_tension_n - self.weight_in_water_n_m * s
        compression = float((static / swing).min())
        rating = (top_rating_n - self.static_top_tension_n) / float(swing[0])
        if rating <= 0:
            return 0.0, "top_rating"
        return (compression, "compression") if compression <= rating else (rating, "top_rating")


@dataclass(frozen=True)
class DriftVessel:
    """Vessel presented to the weather on one heading."""

    displacement_kg: float
    added_mass_ratio: float
    wind_area_m2: float
    wind_coefficient: float
    current_area_m2: float
    current_coefficient: float
    exposed_length_m: float
    wave_drift_coefficient: float  #: share of the full-reflection force, 0 to 1

    def __post_init__(self) -> None:
        if not 0.0 <= self.wave_drift_coefficient <= 1.0:
            raise ValueError("wave_drift_coefficient must be between 0 and 1")

    @property
    def effective_mass_kg(self) -> float:
        return self.displacement_kg * (1.0 + self.added_mass_ratio)


@dataclass(frozen=True)
class Weather:
    wind_m_s: float
    current_m_s: float
    hs_m: float


@dataclass(frozen=True)
class DriftTrack:
    time_s: np.ndarray
    offset_m: np.ndarray
    speed_m_s: np.ndarray

    def time_to(self, offset_m: float) -> Optional[float]:
        """First time at or beyond radius ``offset_m``; ``None`` if it is never reached.

        ``offset_m`` is a finite, nonnegative radius [m].
        """
        _v.non_negative("offset_m", offset_m)
        hit = np.flatnonzero(np.abs(self.offset_m) >= offset_m)
        if hit.size == 0:
            return None
        i = int(hit[0])
        if i == 0:
            return float(self.time_s[0])
        x0, x1 = self.offset_m[i - 1], self.offset_m[i]
        f = (math.copysign(offset_m, x1) - x0) / (x1 - x0)
        return float(self.time_s[i - 1] + f * (self.time_s[i] - self.time_s[i - 1]))

    def offset_at(self, time_s: float) -> float:
        return float(np.interp(time_s, self.time_s, self.offset_m))


def environmental_force_n(
    vessel: DriftVessel,
    weather: Weather,
    vessel_speed_m_s: float = 0.0,
    *,
    water_density: float = 1025.0,
    air_density: float = 1.225,
) -> float:
    """Collinear wind, current and mean wave-drift force on a vessel moving at a speed."""
    _v.positive("water_density", water_density)
    _v.positive("air_density", air_density)
    for name in ("wind_area_m2", "wind_coefficient", "current_area_m2", "current_coefficient",
                 "exposed_length_m"):
        _v.non_negative(f"vessel.{name}", getattr(vessel, name))
    _v.finite("weather.wind_m_s", weather.wind_m_s)
    _v.finite("weather.current_m_s", weather.current_m_s)
    _v.non_negative("weather.hs_m", weather.hs_m)
    _v.finite("vessel_speed_m_s", vessel_speed_m_s)
    wind = weather.wind_m_s - vessel_speed_m_s
    current = weather.current_m_s - vessel_speed_m_s
    air = 0.5 * air_density * vessel.wind_coefficient * vessel.wind_area_m2
    water = 0.5 * water_density * vessel.current_coefficient * vessel.current_area_m2
    drift = water_density * G * weather.hs_m**2 / 16.0 * vessel.exposed_length_m
    return (
        air * wind * abs(wind)
        + water * current * abs(current)
        + drift * vessel.wave_drift_coefficient
    )


def simulate_drift(
    vessel: DriftVessel,
    weather: Weather,
    *,
    duration_s: float = 600.0,
    step_s: float = 0.5,
    initial_offset_m: float = 0.0,
    fault_thrust_n: float = 0.0,
    fault_duration_s: float = math.inf,
) -> DriftTrack:
    """Drift-off (``fault_thrust_n = 0``) or drive-off, by fixed-step Runge-Kutta.

    ``fault_thrust_n`` is the unwanted thrust [N], finite and signed. It stops
    after ``fault_duration_s`` [s], which is nonnegative or ``+inf`` (the
    default: the fault never stops). A NaN, negative or ``-inf`` cutoff is
    refused: a missing cutoff must not silently remove the fault.
    ``duration_s`` and ``step_s`` are finite and positive; ``initial_offset_m``
    is finite. Booleans, None, complex and NumPy time values are refused.
    """
    _v.positive("duration_s", duration_s)
    _v.positive("step_s", step_s)
    _v.finite("initial_offset_m", initial_offset_m)
    _v.finite("fault_thrust_n", fault_thrust_n)
    if _v.real("fault_duration_s", fault_duration_s) != math.inf:
        _v.non_negative("fault_duration_s", fault_duration_s)
    _v.positive("vessel.effective_mass_kg", vessel.effective_mass_kg)
    # Split at a thrust discontinuity and retain the final partial interval.
    t = np.append(np.arange(0.0, duration_s, step_s), duration_s)
    if 0 < fault_duration_s < duration_s:
        t = np.union1d(t, [fault_duration_s])
    n = len(t) - 1
    x, v = np.empty(n + 1), np.empty(n + 1)
    x[0], v[0] = initial_offset_m, 0.0
    mass = vessel.effective_mass_kg

    def acceleration(speed: float, thrust_n: float) -> float:
        return (environmental_force_n(vessel, weather, speed) + thrust_n) / mass

    for i in range(n):
        h, vi = t[i + 1] - t[i], v[i]
        thrust_n = fault_thrust_n if t[i] < fault_duration_s else 0.0
        k1 = acceleration(vi, thrust_n)
        k2 = acceleration(vi + h * k1 / 2, thrust_n)
        k3 = acceleration(vi + h * k2 / 2, thrust_n)
        k4 = acceleration(vi + h * k3, thrust_n)
        x[i + 1] = x[i] + h * (vi + h * (k1 + k2 + k3) / 6)
        v[i + 1] = vi + h * (k1 + 2 * k2 + 2 * k3 + k4) / 6
    return DriftTrack(t, x, v)


@dataclass(frozen=True)
class WatchCircles:
    """Offsets and times for one scenario. Red is the last point to start the EDS."""

    status: str  #: ``ok``, ``limit_not_reached`` or ``not_enough_time``
    disconnect_offset_m: float
    disconnect_time_s: Optional[float]
    red_offset_m: Optional[float]
    red_time_s: Optional[float]
    yellow_offset_m: Optional[float]
    yellow_time_s: Optional[float]


def watch_circles(
    track: DriftTrack,
    disconnect_offset_m: float,
    *,
    disconnect_sequence_s: float,
    preparation_s: float,
) -> WatchCircles:
    """Step back from the point of disconnect by the EDS time, then the preparation time."""
    if disconnect_sequence_s < 0 or preparation_s < 0:
        raise ValueError("times must be non-negative")
    _v.non_negative("disconnect_sequence_s", disconnect_sequence_s)
    _v.non_negative("preparation_s", preparation_s)
    _v.non_negative("disconnect_offset_m", disconnect_offset_m)
    for name in ("time_s", "offset_m", "speed_m_s"):
        if not np.isfinite(np.asarray(getattr(track, name), dtype=float)).all():
            raise ValueError(f"track.{name} must be finite")
    at = track.time_to(disconnect_offset_m)
    if at is None:
        return WatchCircles("limit_not_reached", disconnect_offset_m, *([None] * 5))
    red = at - disconnect_sequence_s
    if red <= 0:
        return WatchCircles("not_enough_time", disconnect_offset_m, at, *([None] * 4))
    yellow = max(0.0, red - preparation_s)
    return WatchCircles(
        "ok", disconnect_offset_m, at,
        abs(track.offset_at(red)), red, abs(track.offset_at(yellow)), yellow,
    )
