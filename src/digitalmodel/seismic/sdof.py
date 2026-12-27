# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Pure linear SDOF response to prescribed ground acceleration, in SI units.

The equation is m*u'' + c*u' + k*u = -m*ag, where u is relative to the
moving base, w = 2*pi/T, k = m*w² and c = 2*zeta*m*w. Dividing by m gives
u'' + 2*zeta*w*u' + w²*u = -ag, so mass cancels at fixed T and zeta.

Time stepping. The ground acceleration is taken as linear between samples
(the usual piecewise-linear interpolation of a digitized record). Then the
state z = (u, v, ag, slope) obeys the linear system z' = A z exactly, with
ag' = slope and slope' = 0 on each interval, so one sample step is the
matrix exponential exp(A*h) (``_ramp_step``). The response at the samples
is the exact solution for that interpolated load, to rounding: there is no
period elongation or phase drift, whatever the record length. Accuracy then
depends only on how well the samples represent the ground motion; the
spectra still require h <= T/10. The earlier Newmark average-acceleration
recursion (gamma = 1/2, beta = 1/4; OpenSees documentation, "Newmark
Method": https://opensees.github.io/OpenSeesDocumentation/user/manual/analysis/integrator/Newmark.html)
lags by about (w*h)**2/12 rad per radian, 3.3 % of the period at
h = T/10; it is no longer used.
The initial acceleration is obtained from the equilibrium equation.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite, finite_values


@dataclass(frozen=True)
class SDOFResult:
    """SI response samples at the unchanged input time origin.

    Displacement (m), velocity (m/s) and relative acceleration (m/s²) refer
    to motion relative to the base. Absolute acceleration (m/s²) is relative
    acceleration plus the supplied ground acceleration. Arrays are newly
    allocated; the frozen container does not make their contents immutable.
    """

    time_s: np.ndarray
    relative_displacement_m: np.ndarray
    relative_velocity_m_s: np.ndarray
    relative_acceleration_m_s2: np.ndarray
    absolute_acceleration_m_s2: np.ndarray


def _ramp_step(stiffness, damping, influence, h):
    """Exact one-step propagator for linear ground acceleration over ``h``.

    The state z = (u, v, ag, slope) obeys z' = A z exactly when ag varies
    linearly between samples (ag' = slope, slope' = 0), so the step is
    exp(A*h). It is evaluated by scaling and squaring: h is split into 2**s
    parts with r*h/2**s <= 1/8, where r is the spectral radius of the free
    system (w when lightly damped, about c when overdamped); exp(A*t) - I is summed
    as a Taylor series to 20 terms (truncation below 1e-35 relative), and
    D -> 2D + D**2 squares it back, which avoids cancellation in I + D. No
    time-stepping phase error accumulates. Returns the first 2n rows.
    """
    n = len(influence)
    stiffness = np.atleast_2d(np.asarray(stiffness, dtype=float))
    damping = np.atleast_2d(np.asarray(damping, dtype=float))
    system = np.zeros((2*n + 2, 2*n + 2))
    system[:n, n:2*n] = np.eye(n)
    system[n:2*n, :n] = -stiffness
    system[n:2*n, n:2*n] = -damping
    system[n:2*n, -2] = -influence
    system[-2, -1] = 1
    # Spectral radius of the free system: w for light damping, up to c when
    # overdamped.
    rate = max(float(np.max(np.abs(np.linalg.eigvals(system[:2*n, :2*n])))), 1e-300)
    squarings = max(0, math.ceil(math.log2(8.0 * rate * h))) if rate * h > 0.125 else 0
    scaled = system * (h / 2.0**squarings)
    eye = np.eye(len(system))
    term, delta = eye, np.zeros_like(eye)
    for order in range(1, 21):
        term = term @ scaled / order
        delta = delta + term
    for _ in range(squarings):
        delta = 2 * delta + delta @ delta
    return (eye + delta)[:-2]


def integrate_sdof(
    time_s: list[float] | np.ndarray,
    ground_acceleration_m_s2: list[float] | np.ndarray,
    *,
    natural_period_s: float,
    damping_ratio: float = 0.0,
    mass_kg: float = 1.0,
    initial_displacement_m: float = 0.0,
    initial_velocity_m_s: float = 0.0,
    method: str = "average_acceleration",
) -> SDOFResult:
    """Integrate a linear base-driven oscillator without I/O or preprocessing.

    Args:
        time_s: Finite, increasing, uniformly spaced seconds, at least two.
            Uniformity allows a relative interval difference of 1e-8 and no
            absolute tolerance floor, including for very short time steps.
            This is an input validation tolerance, not an accuracy bound.
        ground_acceleration_m_s2: Finite base acceleration in m/s², with the
            same one-dimensional shape as time_s; no unit conversion occurs.
        natural_period_s: Positive finite undamped natural period in seconds.
        damping_ratio: Finite nonnegative fraction of critical damping;
            zero (the default), critical and overdamped cases are supported.
        mass_kg: Positive finite mass in kilograms; the default unit mass
            is a normalization since mass cancels from the base-driven ODE.
        initial_displacement_m: Finite relative displacement at time_s[0].
        initial_velocity_m_s: Finite relative velocity at time_s[0].
        method: Only "average_acceleration" is accepted, kept for callers
            that pass it; the step is the exact ramp propagator described in
            the module docstring.

    Returns:
        Relative displacement, velocity and acceleration, and absolute
        acceleration at every input time, including the equilibrium initial
        acceleration. The first time may be nonzero or negative; it is never
        reset. Neither input array is modified or shared with the result.

    Raises:
        ValueError: Invalid samples, physical inputs, unsupported method or
            arithmetic outside the representable floating-point range.
    """
    if method != "average_acceleration":
        raise ValueError("method must be average_acceleration")
    time = finite_values("time_s", time_s).copy()
    ground = finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2).copy()
    if time.ndim != 1 or ground.ndim != 1:
        raise ValueError("time_s and ground_acceleration_m_s2 must be one-dimensional")
    if time.size != ground.size:
        raise ValueError(
            "time_s and ground_acceleration_m_s2 must have the same length"
        )
    if time.size < 2:
        raise ValueError("time_s must contain at least two samples")
    if not np.all(np.isfinite(time)) or not np.all(np.isfinite(ground)):
        raise ValueError("time_s and ground_acceleration_m_s2 must be finite")
    with np.errstate(over="ignore"):
        steps = np.diff(time)
    if not np.all(np.isfinite(steps)):
        raise ValueError("time_s intervals must be finite")
    if np.any(steps <= 0.0):
        raise ValueError("time_s must be strictly increasing")
    # Policy: interval deviations greater than one part in 100 million fail.
    if not np.allclose(steps, steps[0], rtol=1e-8, atol=0.0):
        raise ValueError("time_s must use a uniform time step")

    period = _finite_scalar("natural_period_s", natural_period_s)
    mass = _finite_scalar("mass_kg", mass_kg)
    damping = _finite_scalar("damping_ratio", damping_ratio)
    u0 = _finite_scalar("initial_displacement_m", initial_displacement_m)
    v0 = _finite_scalar("initial_velocity_m_s", initial_velocity_m_s)
    if period <= 0.0:
        raise ValueError("natural_period_s must be positive")
    if mass <= 0.0:
        raise ValueError("mass_kg must be positive")
    if damping < 0.0:
        raise ValueError("damping_ratio must be nonnegative")

    u = np.empty_like(time)
    v = np.empty_like(time)
    u[0], v[0] = u0, v0
    h = steps[0]
    try:
        with np.errstate(over="raise", invalid="raise", divide="raise"):
            w = 2.0 * np.pi / period
            k, c = w*w, 2.0*damping*w
            step = _ramp_step(k, c, np.ones(1), h)
            for i in range(1, time.size):
                slope = (ground[i] - ground[i-1]) / h
                u[i], v[i] = step @ (u[i-1], v[i-1], ground[i-1], slope)
            a = -ground - c*v - k*u
            absolute = a + ground
    except (FloatingPointError, OverflowError) as exc:
        raise ValueError(
            "inputs exceed the floating-point range for SDOF response"
        ) from exc
    return SDOFResult(time, u, v, a, absolute)


def _finite_scalar(name: str, value: float) -> np.float64:
    """Return ``digitalmodel.common.validate.finite(name, value)`` as float64.

    Booleans, None, text, complex, NumPy time values (np.timedelta64 is a
    NumPy integer subtype) and masked entries are refused by the shared
    validator; its TypeError is re-raised as the ValueError this module
    documents (#7124).
    """
    try:
        return np.float64(finite(name, value))
    except TypeError as exc:
        raise ValueError(f"{name} must be a finite real scalar: {exc}") from exc
