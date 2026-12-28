"""Horizontal barge loads in a common, earth-fixed coordinate system."""

import math
from dataclasses import dataclass

from digitalmodel.tug.constants import AIR_DENSITY_T_M3, SEAWATER_DENSITY_T_M3

from ._validation import nonnegative, number, positive, vector

Vector = tuple[float, float]


@dataclass(frozen=True)
class Flow:
    """Velocity towards (x, y), projected area normal to flow and drag coefficient.

    Each field takes real scalars (Python or NumPy integers and floats,
    Decimal, Fraction, 0-d numeric arrays) and is stored as float: velocity
    components finite, area and drag coefficient finite and nonnegative.
    Booleans, complex values, text, None and dates raise ValueError (#6920).
    """

    velocity_m_s: Vector
    area_m2: float
    drag_coefficient: float

    def __post_init__(self) -> None:
        nonnegative(area_m2=self.area_m2, drag_coefficient=self.drag_coefficient)
        object.__setattr__(self, "velocity_m_s", vector("velocity_m_s", self.velocity_m_s))
        object.__setattr__(self, "area_m2", number("area_m2", self.area_m2))
        object.__setattr__(
            self, "drag_coefficient", number("drag_coefficient", self.drag_coefficient)
        )

    def drag_n(self, tow_velocity_m_s: Vector, density_kg_m3: float) -> Vector:
        """Quadratic drag in the direction of fluid velocity relative to the tow.

        Density must be a finite positive real scalar; a force that overflows
        a float raises ValueError.
        """
        positive(density_kg_m3=density_kg_m3)
        density = number("density_kg_m3", density_kg_m3)
        vx, vy = vector("tow_velocity_m_s", tow_velocity_m_s)
        u, v = self.velocity_m_s[0] - vx, self.velocity_m_s[1] - vy
        scale = 0.5 * density * self.drag_coefficient * self.area_m2
        scale *= math.hypot(u, v)
        force = scale * u, scale * v
        _finite_result("drag force", force)
        return force


@dataclass(frozen=True)
class DriftForce:
    """Individual and combined environmental forces on the towed vessel."""

    current_n: Vector
    wind_n: Vector
    wave_drift_n: Vector

    def __post_init__(self) -> None:
        for name in ("current_n", "wind_n", "wave_drift_n"):
            object.__setattr__(self, name, vector(name, getattr(self, name)))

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
    """Sum signed current, wind and independently supplied wave drift vectors.

    Velocities and wave drift take two finite real components; densities are
    finite positive real scalars. Inputs are refused as in :class:`Flow`, and
    a component, total or resultant that overflows a float raises ValueError.
    """
    wave = vector("wave_drift_n", wave_drift_n)
    loads = DriftForce(
        current.drag_n(tow_velocity_m_s, water_density_kg_m3),
        wind.drag_n(tow_velocity_m_s, air_density_kg_m3),
        wave,
    )
    _finite_result("total drift force", loads.total_n)
    _finite_result("drift force resultant", (loads.resultant_n,))
    return loads


def _finite_result(name: str, force: Vector) -> None:
    if not all(map(math.isfinite, force)):
        raise ValueError(f"{name} overflows a float; check the input magnitudes")
