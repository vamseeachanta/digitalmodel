# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Linear multi-DOF response to one prescribed ground acceleration, in SI units.

The equation is M*u'' + C*u' + K*u = -M*r*ag, where u is relative to the
moving base and r is the influence vector (ones for a shear building
excited along its storey axis). It extends ``sdof.integrate_sdof`` to
coupled matrices with the same implicit average-acceleration Newmark step
(gamma = 1/2, beta = 1/4; see the ``sdof`` module docstring and the OpenSees
"Newmark Method" page cited there). Each step solves
(M + gamma*h*C + beta*h²*K) a[n+1] = -M*r*ag[n+1] - C*v_pred - K*u_pred.
The solver starts from rest; the initial acceleration is -r*ag[0].
Full-FEA runs through AQWA/ANSYS are outside this module (issue #1187).
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values
from digitalmodel.seismic.sdof import _ramp_step


@dataclass(frozen=True)
class MDOFResult:
    """Response samples, one row per time and one column per DOF.

    Displacement (m), velocity (m/s) and acceleration (m/s²) are relative to
    the base; absolute acceleration adds r*ag to the relative acceleration.
    """

    time_s: np.ndarray
    relative_displacement_m: np.ndarray
    relative_velocity_m_s: np.ndarray
    relative_acceleration_m_s2: np.ndarray
    absolute_acceleration_m_s2: np.ndarray


def integrate_mdof(
    time_s,
    ground_acceleration_m_s2,
    *,
    mass_kg,
    stiffness_n_m,
    damping_n_s_m=None,
    influence=None,
    method: str = "average_acceleration",
) -> MDOFResult:
    """Integrate a linear base-driven MDOF system from rest.

    Accepted domain: ``time_s`` finite, strictly increasing and uniform
    (relative step difference at most 1e-8), at least two samples;
    ``ground_acceleration_m_s2`` finite, same length. ``mass_kg`` is a
    finite symmetric positive-definite n x n matrix; ``stiffness_n_m`` and
    ``damping_n_s_m`` (default zero) are finite symmetric positive
    semi-definite n x n matrices; ``influence`` (default ones) is a finite
    length-n vector. Booleans, NaN, inf, None, complex, masked, time and
    text values are refused through ``digitalmodel.common.validate``.
    Inputs whose arithmetic overflows the float64 range are refused with
    ValueError, also under ``-W error``. The returned ``time_s`` is a copy,
    not shared with the caller's array.

    Raises:
        ValueError: any input outside that domain, or an unsupported method.
    """
    if method != "average_acceleration":
        raise ValueError("method must be average_acceleration")
    time = finite_values("time_s", time_s)
    ground = finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2)
    if time.ndim != 1 or ground.ndim != 1 or time.size != ground.size:
        raise ValueError("time_s and ground_acceleration_m_s2 must be 1-D, same length")
    if time.size < 2:
        raise ValueError("time_s must contain at least two samples")
    with np.errstate(over="ignore"):
        steps = np.diff(time)  # An overflow to inf is refused just below.
    if not np.all(np.isfinite(steps)) or np.any(steps <= 0.0):
        raise ValueError("time_s must be strictly increasing with finite steps")
    if not np.allclose(steps, steps[0], rtol=1e-8, atol=0.0):
        raise ValueError("time_s must use a uniform time step")

    mass = _symmetric("mass_kg", mass_kg, None)
    n = mass.shape[0]
    try:
        np.linalg.cholesky(mass)
        if np.linalg.matrix_rank(mass / np.max(np.abs(mass))) < n:
            raise ValueError("mass_kg must be positive definite")
    except np.linalg.LinAlgError as exc:
        raise ValueError("mass_kg must be positive definite") from exc
    stiffness = _symmetric("stiffness_n_m", stiffness_n_m, n)
    damping = (
        np.zeros((n, n)) if damping_n_s_m is None
        else _symmetric("damping_n_s_m", damping_n_s_m, n)
    )
    r = np.ones(n) if influence is None else finite_values("influence", influence)
    if r.shape != (n,):
        raise ValueError(f"influence must have length {n}")

    h = steps[0]
    u = np.zeros((time.size, n))
    v = np.zeros((time.size, n))
    try:
        with np.errstate(over="raise", invalid="raise", divide="raise"):
            load = mass @ r
            step = _ramp_step(np.linalg.solve(mass, stiffness),
                              np.linalg.solve(mass, damping), r, h)
            for i in range(1, time.size):
                slope = (ground[i] - ground[i-1]) / h
                state = step @ np.concatenate((u[i-1], v[i-1], [ground[i-1], slope]))
                u[i], v[i] = state[:n], state[n:]
            rhs = -np.outer(ground, load) - v @ damping.T - u @ stiffness.T
            a = np.linalg.solve(mass, rhs.T).T
            absolute = a + np.outer(ground, r)
    except (FloatingPointError, OverflowError) as exc:
        raise ValueError("inputs exceed the floating-point range") from exc
    return MDOFResult(time.copy(), u, v, a, absolute)


def _symmetric(name: str, value, n: int | None) -> np.ndarray:
    """Return a finite, square, symmetric, positive semi-definite matrix."""
    matrix = finite_values(name, value)
    if matrix.ndim != 2 or matrix.shape[0] != matrix.shape[1] or matrix.shape[0] == 0:
        raise ValueError(f"{name} must be a non-empty square matrix")
    if n is not None and matrix.shape != (n, n):
        raise ValueError(f"{name} must be {n} x {n} like mass_kg")
    scale = np.max(np.abs(matrix))
    with np.errstate(over="ignore"):  # An inf difference fails the test.
        symmetric = np.allclose(matrix, matrix.T, rtol=0.0, atol=1e-12 * scale)
    if not symmetric:
        raise ValueError(f"{name} must be symmetric")
    if np.any(np.diag(matrix) < 0) or np.min(np.linalg.eigvalsh(matrix)) < -1e-12 * scale:
        raise ValueError(f"{name} must be positive semi-definite")
    return matrix
