"""Derived operability quantities from a MotionForecast (digitalmodel #1359).

Turns the 6-DOF ``MotionForecast`` (#1358) into the time-domain quantities that
marine operations actually gate on, at a structure-interface point of interest.

All governing series are **magnitudes** (``|velocity|``, ``hypot(roll,pitch)``,
``|excursion|``) so a symmetric limit is applied correctly and a large *downward*
velocity swing cannot slip past a below-limit check.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from typing import Callable, Dict, Tuple

import numpy as np

from digitalmodel.common.validate import finite_values

from .measured import MeasuredMotion
from .models import MotionForecast
from .reconstruct import _vertical_component, time_derivative, vertical_motion_at

Offset = Tuple[float, float, float]


@dataclass
class GoverningSeries:
    """A governing quantity over time (magnitude), with its unit."""

    name: str
    t: np.ndarray
    values: np.ndarray  # magnitude, >= 0
    unit: str


# ----- individual quantities -------------------------------------------------

def vertical_velocity_magnitude(motion: MotionForecast | MeasuredMotion, offset: Offset) -> np.ndarray:
    """Vertical speed at a finite (x, y, z) offset in metres.

    Forecasts map heave, pitch and roll to one finite value per increasing time.
    One sample suffices only for analytic velocity. Measured dropouts
    propagate through differences for the NO-GO check in measured_status.
    """
    offset = finite_values("offset", offset)
    if offset.shape != (3,):
        raise ValueError("offset must contain three coordinates")
    t = finite_values("time", motion.t)
    if t.ndim != 1 or not t.size or np.any(t[1:] <= t[:-1]):
        raise ValueError("time must be a nonempty strictly increasing vector")
    if isinstance(motion, MeasuredMotion):
        return np.abs(time_derivative(t, vertical_motion_at(motion, offset)))
    velocity = getattr(motion, "velocity", None)
    source = motion.dof if velocity is None else velocity
    if not isinstance(source, Mapping):
        raise ValueError("velocity or displacement history must map component names to series")
    components = {}
    for name in ("heave", "pitch", "roll"):
        values = finite_values(name, source.get(name))
        if values.shape != t.shape:
            raise ValueError(f"{name} must have one value per time sample")
        components[name] = values
    vertical = _vertical_component(components, offset)
    return np.abs(time_derivative(t, vertical) if velocity is None else vertical)


def vertical_excursion_magnitude(motion: MotionForecast, offset: Offset) -> np.ndarray:
    """|vertical displacement| at a rigid-body point (m)."""
    return np.abs(vertical_motion_at(motion, offset))


def heave_velocity_magnitude(motion: MotionForecast | MeasuredMotion) -> np.ndarray:
    """Forecasts map heave to one finite value per strictly increasing time.

    Analytic velocity permits one sample. Displacement needs at least two.
    Measured dropouts propagate through differences for measured_status.
    """
    t = finite_values("time", motion.t)
    if t.ndim != 1 or not t.size or np.any(t[1:] <= t[:-1]):
        raise ValueError("time must be a nonempty strictly increasing vector")
    if isinstance(motion, MeasuredMotion):
        return np.abs(time_derivative(t, motion.dof["heave"]))
    velocity = getattr(motion, "velocity", None)
    source = motion.dof if velocity is None else velocity
    if not isinstance(source, Mapping):
        raise ValueError("velocity or displacement history must map component names to series")
    heave = finite_values("heave", source.get("heave"))
    if heave.shape != t.shape:
        raise ValueError("heave must have one value per time sample")
    return np.abs(time_derivative(t, heave) if velocity is None else heave)


def inclination_deg(motion: MotionForecast) -> np.ndarray:
    """Resultant deck inclination hypot(roll, pitch) (deg, >= 0)."""
    return np.hypot(motion.dof["roll"], motion.dof["pitch"])


# ----- governing-quantity dispatch ------------------------------------------
# Each entry maps a governing key -> (callable(motion, offset) -> series, unit).
# offset is ignored by quantities defined at the motion origin.

_GOVERNING: Dict[str, Tuple[Callable[[MotionForecast, Offset], np.ndarray], str]] = {
    "crane_tip_vertical_velocity": (vertical_velocity_magnitude, "m/s"),
    "gangway_tip_vertical_velocity": (vertical_velocity_magnitude, "m/s"),
    "gangway_tip_excursion": (vertical_excursion_magnitude, "m"),
    "top_connection_vertical_velocity": (vertical_velocity_magnitude, "m/s"),
    "helideck_inclination": (lambda m, off: inclination_deg(m), "deg"),
    "helideck_heave_velocity": (lambda m, off: heave_velocity_magnitude(m), "m/s"),
}


def available_governing() -> Tuple[str, ...]:
    return tuple(_GOVERNING)


def compute_governing(
    motion: MotionForecast, governing: str, offset: Offset = (0.0, 0.0, 0.0)
) -> GoverningSeries:
    """Compute a named governing quantity (magnitude series) from a motion."""
    if governing not in _GOVERNING:
        raise ValueError(
            f"unknown governing quantity {governing!r}; "
            f"available: {', '.join(available_governing())}"
        )
    fn, unit = _GOVERNING[governing]
    return GoverningSeries(name=governing, t=motion.t, values=fn(motion, offset), unit=unit)
