# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Peak ground acceleration, velocity and displacement of one record (#1182).

Ground velocity and displacement come from the supplied acceleration by the
cumulative trapezoidal rule (scipy ``cumulative_trapezoid``), starting from
rest: v(t0) = 0 and d(t0) = 0. This is the same kinematic integration as the
response_spectrum workflow (``compute_kinematics``), not an equation-of-motion
solve. PGA = max|a|, PGV = max|v| and PGD = max|d|, in SI units.

No baseline correction or filtering is applied here. A record with an offset
or a long-period drift integrates to a growing displacement, so PGD in
particular depends on the processing chosen by the caller; correct the record
first (``digitalmodel.seismic.baseline``) and report that choice with PGD.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np
from scipy.integrate import cumulative_trapezoid

from digitalmodel.common.validate import finite_values


@dataclass(frozen=True)
class PeakGroundMotion:
    """Peak absolute ground motion of one record (SI)."""

    pga_m_s2: float
    pgv_m_s: float
    pgd_m: float


def peak_ground_motion(
    time_s: list[float] | np.ndarray,
    ground_acceleration_m_s2: list[float] | np.ndarray,
) -> PeakGroundMotion:
    """PGA, PGV and PGD of one acceleration record (module docstring).

    Args:
        time_s: Finite, strictly increasing sample times (s), 1-D, at least
            two samples; uneven spacing is allowed. Real numbers only:
            booleans, complex, masked, time-typed and text entries refused.
        ground_acceleration_m_s2: Finite acceleration samples (m/s²), same
            length as time_s, with the same real-number restriction.

    Raises:
        TypeError: Non-real samples in either input.
        ValueError: Non-finite samples, arrays that are not 1-D or differ in
            length, fewer than two samples, or times that do not increase.
    """
    time = finite_values("time_s", time_s)
    acc = finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2)
    if time.ndim != 1 or acc.shape != time.shape or time.size < 2:
        raise ValueError(
            "time_s and ground_acceleration_m_s2 must be 1-D, same length, >= 2"
        )
    if np.any(np.diff(time) <= 0.0):
        raise ValueError("time_s must be strictly increasing")
    velocity = cumulative_trapezoid(acc, time, initial=0.0)
    displacement = cumulative_trapezoid(velocity, time, initial=0.0)
    return PeakGroundMotion(
        pga_m_s2=float(np.max(np.abs(acc))),
        pgv_m_s=float(np.max(np.abs(velocity))),
        pgd_m=float(np.max(np.abs(displacement))),
    )
