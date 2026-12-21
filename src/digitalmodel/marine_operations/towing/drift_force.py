"""Horizontal barge loads in a common, earth-fixed coordinate system."""

import math
from dataclasses import dataclass

from digitalmodel.tug.constants import AIR_DENSITY_T_M3, SEAWATER_DENSITY_T_M3

from ._validation import nonnegative, positive

Vector = tuple[float, float]


@dataclass(frozen=True)
class Flow:
    """Velocity towards (x, y), projected area normal to flow and drag coefficient."""

    velocity_m_s: Vector
    area_m2: float
    drag_coefficient: float

    def __post_init__(self) -> None:
        nonnegative(area_m2=self.area_m2, drag_coefficient=self.drag_coefficient)
        if len(self.velocity_m_s) != 2 or not all(
            map(math.isfinite, self.velocity_m_s)
        ):
            raise ValueError("velocity_m_s must have two finite components")

    def drag_n(self, tow_velocity_m_s: Vector, density_kg_m3: float) -> Vector:
        """Quadratic drag in the direction of fluid velocity relative to the tow."""
        positive(density_kg_m3=density_kg_m3)
        vx, vy = tow_velocity_m_s
        if not math.isfinite(vx) or not math.isfinite(vy):
            raise ValueError("tow velocity must be finite")
        u, v = self.velocity_m_s[0] - vx, self.velocity_m_s[1] - vy
        scale = 0.5 * density_kg_m3 * self.drag_coefficient * self.area_m2
        scale *= math.hypot(u, v)
        return scale * u, scale * v


@dataclass(frozen=True)
class DriftForce:
    """Individual and combined environmental forces on the towed vessel."""

    current_n: Vector
    wind_n: Vector
    wave_drift_n: Vector

    @property
    def total_n(self) -> Vector:
        return (
            self.current_n[0] + self.wind_n[0] + self.wave_drift_n[0],
            self.current_n[1] + self.wind_n[1] + self.wave_drift_n[1],
        )

    @property
    def resultant_n(self) -> float:
        return math.hypot(*self.total_n)


def drift_force(
    *,
    current: Flow,
    wind: Flow,
    tow_velocity_m_s: Vector = (0.0, 0.0),
    wave_drift_n: Vector = (0.0, 0.0),
    water_density_kg_m3: float = 1000 * SEAWATER_DENSITY_T_M3,
    air_density_kg_m3: float = 1000 * AIR_DENSITY_T_M3,
) -> DriftForce:
    """Sum signed current, wind and independently supplied wave drift vectors."""
    if len(wave_drift_n) != 2 or not all(map(math.isfinite, wave_drift_n)):
        raise ValueError("wave_drift_n must have two finite components")
    return DriftForce(
        current.drag_n(tow_velocity_m_s, water_density_kg_m3),
        wind.drag_n(tow_velocity_m_s, air_density_kg_m3),
        wave_drift_n,
    )
