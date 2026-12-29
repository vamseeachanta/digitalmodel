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
from scipy.interpolate import CubicHermiteSpline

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
        """Positive displacement, nonnegative hull inputs and reflection in [0, 1]."""
        _v.positive("displacement_kg", self.displacement_kg)
        for name in ("added_mass_ratio", "wind_area_m2", "wind_coefficient",
                     "current_area_m2", "current_coefficient", "exposed_length_m"):
            _v.non_negative(name, getattr(self, name))
        _v.in_range("wave_drift_coefficient", self.wave_drift_coefficient, 0, 1)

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
    """Paired, one-dimensional finite real samples with strictly increasing times.

    Offsets and speeds are signed. Queries use the current contents of all
    three arrays, including edits made in place since the preceding query.
    """

    time_s: np.ndarray
    offset_m: np.ndarray
    speed_m_s: np.ndarray

    def _curve(self) -> Optional[CubicHermiteSpline]:
        """Interpolate the current samples when at least two are available."""
        times = _v.finite_values("track.time_s", self.time_s)
        offsets = _v.finite_values("track.offset_m", self.offset_m)
        speeds = _v.finite_values("track.speed_m_s", self.speed_m_s)
        if times.ndim != 1 or offsets.shape != times.shape or speeds.shape != times.shape:
            raise ValueError("track times, offsets and speeds must be paired 1-D samples")
        if times.size < 2:
            return None
        # Matching both position and velocity preserves a turn inside a step.
        return CubicHermiteSpline(times, offsets, speeds, extrapolate=False)

    def time_to(self, offset_m: float) -> Optional[float]:
        """First contact with either side of a finite, nonnegative radius in metres."""
        offset_m = _v.non_negative("offset_m", offset_m)
        curve = self._curve()
        if len(self.time_s) == 0:
            return None
        if abs(float(self.offset_m[0])) >= offset_m:
            return float(self.time_s[0])
        if curve is None:
            return None
        # Solve both signed boundaries so the first of two contacts wins.
        hits = [float(t) for x in (-offset_m, offset_m)
                for t in curve.solve(x) if math.isfinite(t)]
        return min(hits, default=None)

    def offset_at(self, time_s: float) -> float:
        """Offset at a finite real time in seconds, clamped to a nonempty track."""
        time_s = _v.finite("time_s", time_s)
        curve = self._curve()
        if len(self.time_s) == 0:
            raise ValueError("an empty track has no offset")
        if curve is None or time_s <= self.time_s[0]:
            return float(self.offset_m[0])
        if time_s >= self.time_s[-1]:
            return float(self.offset_m[-1])
        return float(curve(time_s))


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

    Duration and step are positive seconds. Initial offset (m), fault thrust
    (N), wind and current (m/s) are signed. Wave height (m) is nonnegative.
    All are finite real numbers. The nonnegative fault duration (s) also
    accepts positive infinity for continuous thrust. Vessel inputs must
    satisfy DriftVessel and give a positive finite effective mass.
    """
    duration_s = _v.positive("duration_s", duration_s)
    step_s = _v.positive("step_s", step_s)
    initial_offset_m = _v.finite("initial_offset_m", initial_offset_m)
    fault_thrust_n = _v.finite("fault_thrust_n", fault_thrust_n)
    fault_duration_s = _v.real("fault_duration_s", fault_duration_s)
    if fault_duration_s != math.inf:
        _v.non_negative("fault_duration_s", fault_duration_s)
    if not isinstance(vessel, DriftVessel) or not isinstance(weather, Weather):
        raise TypeError("vessel and weather must be DriftVessel and Weather")
    mass = _v.positive("vessel.effective_mass_kg", vessel.effective_mass_kg)
    weather = Weather(_v.finite("weather.wind_m_s", weather.wind_m_s),
                      _v.finite("weather.current_m_s", weather.current_m_s),
                      _v.non_negative("weather.hs_m", weather.hs_m))
    # Each interpolated segment must stay within one continuous thrust phase.
    t = np.union1d(np.arange(0.0, duration_s, step_s), [duration_s])
    if 0 < fault_duration_s < duration_s:
        t = np.union1d(t, [fault_duration_s])
    x, v = np.empty_like(t), np.empty_like(t)
    x[0], v[0] = initial_offset_m, 0.0

    def acceleration(speed: float, thrust_n: float) -> float:
        return (environmental_force_n(vessel, weather, speed) + thrust_n) / mass

    for i, h in enumerate(np.diff(t)):
        vi = v[i]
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
    """Radii and times for one scenario. Red is the last point to start the EDS."""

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
    """Return watch-circle radii by stepping back from disconnect on a signed track.

    The DriftTrack must pair finite 1-D real times, offsets and speeds with
    strictly increasing times. The disconnect radius (m) and both durations
    (s) must be finite, nonnegative real scalars.
    """
    disconnect_sequence_s = _v.non_negative("disconnect_sequence_s", disconnect_sequence_s)
    preparation_s = _v.non_negative("preparation_s", preparation_s)
    disconnect_offset_m = _v.non_negative("disconnect_offset_m", disconnect_offset_m)
    for name in ("time_s", "offset_m", "speed_m_s"):
        _v.finite_values(f"track.{name}", getattr(track, name, None))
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
