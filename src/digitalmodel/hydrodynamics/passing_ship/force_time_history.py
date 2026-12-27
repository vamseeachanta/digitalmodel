"""ForceTimeHistory: time series of passing ship forces (WRK-131 Phase 2).

As a ship passes, it moves along the track.  At each time step the relative
longitudinal position (stagger) between the ships changes as::

    stagger(t) = x_start + U * t

where ``U`` is the passing ship speed and ``x_start`` is the initial position.
Forces are computed at each stagger value using PassingShipCalculator.

Typical usage::

    from digitalmodel.hydrodynamics.passing_ship.calculator import (
        PassingShipCalculator,
    )
    from digitalmodel.hydrodynamics.passing_ship.force_time_history import (
        ForceTimeHistory,
        generate_time_history,
    )

    calc = PassingShipCalculator(moored_vessel, passing_vessel)
    fth = generate_time_history(calc, speed_ms=2.0, separation_m=100.0)

    print(fth.peak_sway)
    df = fth.to_dataframe()
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from pathlib import Path
from typing import Optional, Union

import numpy as np

from digitalmodel.common import validate


@dataclass
class ForceTimeHistory:
    """Time series of surge/sway/yaw forces from a single passing ship event.

    Attributes:
        time:       Time array (s), shape ``(N,)``. Starts at 0.
        surge:      Surge force array (N), shape ``(N,)``.
        sway:       Sway force array (N), shape ``(N,)``.
        yaw:        Yaw moment array (N·m), shape ``(N,)``.
        stagger:    Longitudinal stagger array (m), shape ``(N,)``.
        separation: Lateral separation used (m).
        speed:      Passing ship speed used (m/s).
    """

    time: np.ndarray
    surge: np.ndarray
    sway: np.ndarray
    yaw: np.ndarray
    stagger: np.ndarray
    separation: float
    speed: float

    # ------------------------------------------------------------------
    # Scalar peak properties
    # ------------------------------------------------------------------

    @property
    def peak_surge(self) -> float:
        """Absolute peak surge force (N)."""
        return float(np.max(np.abs(self.surge)))

    @property
    def peak_sway(self) -> float:
        """Absolute peak sway force (N)."""
        return float(np.max(np.abs(self.sway)))

    @property
    def peak_yaw(self) -> float:
        """Absolute peak yaw moment (N·m)."""
        return float(np.max(np.abs(self.yaw)))

    # ------------------------------------------------------------------
    # Export helpers
    # ------------------------------------------------------------------

    def to_dataframe(self):
        """Return forces as a pandas DataFrame.

        Columns: ``time``, ``surge``, ``sway``, ``yaw``, ``stagger``.

        Returns:
            pandas.DataFrame with one row per time step.
        """
        import pandas as pd

        return pd.DataFrame(
            {
                "time": self.time,
                "surge": self.surge,
                "sway": self.sway,
                "yaw": self.yaw,
                "stagger": self.stagger,
            }
        )

    def to_csv(self, path: Union[str, Path]) -> Path:
        """Write the time history to a CSV file.

        Args:
            path: Destination path for the CSV file.

        Returns:
            Path object pointing to the written file.
        """
        path = Path(path)
        df = self.to_dataframe()
        df.to_csv(path, index=False)
        return path


# ---------------------------------------------------------------------------
# Generator function
# ---------------------------------------------------------------------------


def generate_time_history(
    calculator,
    speed_ms: float,
    separation_m: float,
    dt: Optional[float] = None,
    x_start_factor: float = -2.0,
    x_end_factor: float = 2.0,
    n_points: Optional[int] = None,
) -> ForceTimeHistory:
    """Generate a force time history for a single passing ship event.

    The passing ship starts at ``x_start = x_start_factor * LOA_moored``
    forward of the moored vessel and traverses to
    ``x_end = x_end_factor * LOA_moored``, advancing by
    ``speed_ms * dt`` metres per step. With ``n_points`` the window is
    instead split into exactly ``n_points`` equal steps (the end point is
    not sampled, as with ``dt``) and ``dt`` follows from the step length.

    Args:
        calculator:     Configured PassingShipCalculator instance.
        speed_ms:       Passing ship speed (m/s); must be positive.
        separation_m:   Lateral centreline-to-centreline separation (m);
                        must be positive.
        dt:             Time step (s); 1.0 s when neither ``dt`` nor
                        ``n_points`` is given.
        x_start_factor: Multiple of moored LOA for the initial stagger;
                        typically -2.0 (ship starts 2 LOA astern).
        x_end_factor:   Multiple of moored LOA for the final stagger;
                        typically +2.0 (ship ends 2 LOA ahead).
        n_points:       Number of samples over the window; a whole number
                        of at least 2 (Python or NumPy integer, or a whole
                        float). Give ``dt`` or ``n_points``, not both.
                        The peaks are the largest sampled values, so a
                        coarse count under-reads them: for 200 m hulls 60 m
                        apart at 3 m/s, 11 samples give peak sway 27 % low
                        and 100 samples (step LOA/25) under 0.4 % low.

    Returns:
        ForceTimeHistory containing the complete time series.

    Raises:
        ValueError: If ``speed_ms``, ``separation_m`` or ``dt`` is not finite
                    and positive, if the window is not finite or does not run
                    forward, or if fewer than two samples span it (PS-10);
                    if both ``dt`` and ``n_points`` are given, or if
                    ``n_points`` is not a whole number of at least 2.
                    The calculator refuses a separation that does not exceed
                    the combined half-beams.
        TypeError:  If ``n_points`` is not a real scalar (bool refused).
    """
    for value in (speed_ms, separation_m, dt, x_start_factor, x_end_factor):
        if isinstance(value, (bool, np.bool_)):
            raise TypeError("history inputs must be real numbers")
    if n_points is not None:
        if dt is not None:
            raise ValueError("give dt or n_points, not both")
        count = validate.finite("n_points", n_points)
        if count < 2 or count != int(count):
            raise ValueError(
                f"n_points must be a whole number of at least 2, got {n_points!r}"
            )
        n_points = int(count)
    elif dt is None:
        dt = 1.0
    for name, value in (
        ("speed_ms", speed_ms), ("separation_m", separation_m), ("dt", dt)
    ):
        if value is None:
            if name == "dt":
                continue
            raise TypeError(f"{name} must be a real number, got None")
        if not (math.isfinite(value) and value > 0):
            raise ValueError(f"{name} must be positive and finite, got {value}")
    if not (
        math.isfinite(x_start_factor)
        and math.isfinite(x_end_factor)
        and x_end_factor > x_start_factor
    ):
        raise ValueError(
            "x_end_factor must be finite and greater than x_start_factor, "
            f"got {x_start_factor} to {x_end_factor}"
        )

    loa = calculator.moored_vessel.length
    x_start = x_start_factor * loa
    x_end = x_end_factor * loa

    if n_points is not None:
        step = (x_end - x_start) / n_points
        dt = step / speed_ms
        stagger_values = x_start + step * np.arange(n_points)
    else:
        step = speed_ms * dt
        stagger_values = np.arange(x_start, x_end, step)

    if len(stagger_values) < 2:
        raise ValueError(
            f"dt={dt} s gives a {step} m step, which does not sample the "
            f"{x_end - x_start} m passage; reduce dt"
        )

    times = (stagger_values - x_start) / speed_ms

    surges: list[float] = []
    sways: list[float] = []
    yaws: list[float] = []

    for stagger in stagger_values:
        forces = calculator.calculate_forces(
            stagger=float(stagger),
            separation=separation_m,
            velocity=speed_ms,
        )
        surges.append(forces["surge"])
        sways.append(forces["sway"])
        yaws.append(forces["yaw"])

    return ForceTimeHistory(
        time=times,
        surge=np.array(surges),
        sway=np.array(sways),
        yaw=np.array(yaws),
        stagger=stagger_values,
        separation=separation_m,
        speed=speed_ms,
    )


__all__ = [
    "ForceTimeHistory",
    "generate_time_history",
]
