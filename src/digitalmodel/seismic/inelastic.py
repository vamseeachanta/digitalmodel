# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Elastoplastic SDOF response to prescribed ground acceleration, in SI units.

Per unit mass the equation is u'' + 2*zeta*w*u' + fs(u)/m = -ag, with
w = 2*pi/T and an elastic-perfectly-plastic spring: fs/m = w²*(u - up),
clipped to +/- w²*uy, where uy is the yield displacement and up the
plastic (permanent) displacement. Viscous damping uses the elastic w.

Time stepping is the Newmark average-acceleration scheme of
:mod:`digitalmodel.seismic.sdof` (gamma = 1/2, beta = 1/4). The residual of
each step is monotone and piecewise linear in u[n+1]: the elastic trial is
solved first, and if its force exceeds yield the step is solved again with
fs = +/- fy, which is the exact root of that residual. Yield is detected at
step ends only; the yield point is not located within a step, so the time
step must be fine relative to T. The ductility demand is max|u| / uy.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite, finite_values, non_negative, positive


@dataclass(frozen=True)
class ElastoplasticResult:
    """SI response at the input times; the arrays are newly allocated.

    Displacement (m), velocity (m/s), relative and absolute acceleration
    (m/s²) and restoring force per unit mass (m/s²) refer to motion relative
    to the base. ``plastic_displacement_m`` is the permanent set after each
    sample; ``ductility_demand`` is max|u| / uy (below 1 if it never yields).
    """

    time_s: np.ndarray
    relative_displacement_m: np.ndarray
    relative_velocity_m_s: np.ndarray
    relative_acceleration_m_s2: np.ndarray
    absolute_acceleration_m_s2: np.ndarray
    restoring_force_per_mass_m_s2: np.ndarray
    plastic_displacement_m: np.ndarray
    ductility_demand: float


def integrate_elastoplastic_sdof(
    time_s: list[float] | np.ndarray,
    ground_acceleration_m_s2: list[float] | np.ndarray,
    *,
    natural_period_s: float,
    yield_displacement_m: float,
    damping_ratio: float = 0.0,
    initial_displacement_m: float = 0.0,
    initial_velocity_m_s: float = 0.0,
) -> ElastoplasticResult:
    """Integrate an elastic-perfectly-plastic base-driven oscillator.

    Args:
        time_s: Finite, strictly increasing, uniformly spaced 1-D seconds,
            at least two (relative step tolerance 1e-8, as integrate_sdof).
        ground_acceleration_m_s2: Finite base acceleration (m/s²), same
            1-D length as time_s.
        natural_period_s: Positive finite elastic period (s).
        yield_displacement_m: Positive finite yield displacement uy (m).
        damping_ratio: Finite fraction of critical damping, >= 0.
        initial_displacement_m: Finite relative displacement at time_s[0];
            it must not exceed uy in magnitude (the spring starts elastic).
        initial_velocity_m_s: Finite relative velocity at time_s[0].

    Raises:
        TypeError: A scalar that is not a real number (bool, None, complex,
            text, time values).
        ValueError: Non-finite, non-real or mismatched samples, a nonuniform
            or non-increasing time axis, or a scalar outside its domain.
    """
    time = np.array(finite_values("time_s", time_s), dtype=float, copy=True)
    ground = np.array(
        finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2),
        dtype=float, copy=True,
    )
    period = positive("natural_period_s", natural_period_s)
    uy = positive("yield_displacement_m", yield_displacement_m)
    zeta = non_negative("damping_ratio", damping_ratio)
    u0 = finite("initial_displacement_m", initial_displacement_m)
    v0 = finite("initial_velocity_m_s", initial_velocity_m_s)
    if time.ndim != 1 or ground.ndim != 1:
        raise ValueError("time_s and ground_acceleration_m_s2 must be one-dimensional")
    if time.size != ground.size:
        raise ValueError("time_s and ground_acceleration_m_s2 must have the same length")
    if time.size < 2:
        raise ValueError("time_s must contain at least two samples")
    steps = np.diff(time)
    if np.any(steps <= 0.0):
        raise ValueError("time_s must be strictly increasing")
    if not np.allclose(steps, steps[0], rtol=1e-8, atol=0.0):
        raise ValueError("time_s must use a uniform time step")
    if abs(u0) > uy:
        raise ValueError("initial_displacement_m must not exceed yield_displacement_m")

    h = float(steps[0])
    w = 2.0 * np.pi / period
    k = w * w  # stiffness per unit mass
    c = 2.0 * zeta * w  # damping per unit mass
    fy = k * uy  # yield force per unit mass
    gamma, beta = 0.5, 0.25
    # Effective stiffness of the inertia and damping terms in u[n+1].
    a_eff = 1.0 / (beta * h * h) + c * gamma / (beta * h)

    n = time.size
    u, v, a = np.empty(n), np.empty(n), np.empty(n)
    fs, up = np.empty(n), np.empty(n)
    u[0], v[0], up[0] = u0, v0, 0.0
    fs[0] = k * u0
    a[0] = -ground[0] - c * v0 - fs[0]
    for i in range(1, n):
        u_pred = u[i - 1] + h * v[i - 1] + (0.5 - beta) * h * h * a[i - 1]
        v_pred = v[i - 1] + (1.0 - gamma) * h * a[i - 1]
        # Residual R(x) = a_eff*(x - u_pred) + c*v_pred + fs(x) + ag = 0.
        rhs = -ground[i] - c * v_pred + a_eff * u_pred
        plastic = up[i - 1]
        x = (rhs + k * plastic) / (a_eff + k)
        force = k * (x - plastic)
        if abs(force) > fy:
            force = np.copysign(fy, force)
            x = (rhs - force) / a_eff
            plastic = x - force / k
        u[i], fs[i], up[i] = x, force, plastic
        a[i] = (x - u_pred) / (beta * h * h)
        v[i] = v_pred + gamma * h * a[i]
    if not (np.all(np.isfinite(u)) and np.all(np.isfinite(a))):
        raise ValueError("inputs exceed the floating-point range for SDOF response")
    return ElastoplasticResult(
        time_s=time,
        relative_displacement_m=u,
        relative_velocity_m_s=v,
        relative_acceleration_m_s2=a,
        absolute_acceleration_m_s2=a + ground,
        restoring_force_per_mass_m_s2=fs,
        plastic_displacement_m=up,
        ductility_demand=float(np.max(np.abs(u)) / uy),
    )
