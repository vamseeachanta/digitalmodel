"""Cummins radiation-memory equation for one DOF (digitalmodel #1358).

The time-domain equation of motion of a floating body in one DOF is::

    (M + A_inf) x''(t) + integral_0^t K(t - s) x'(s) ds + C x(t) = F(t)

(W. E. Cummins, 1962, David Taylor Model Basin Report 1661). The
retardation kernel comes from the radiation damping, and the added mass at
infinite frequency from Ogilvie's relation (T. F. Ogilvie, 1964, Fifth
Symposium on Naval Hydrodynamics)::

    K(t)  = (2/pi) * integral_0^inf B(w) cos(w t) dw
    A_inf = A(w) + (1/w) * integral_0^inf K(t) sin(w t) dt

Coupling between DOFs (matrix A_inf, K and C) and a state-space fit of the
kernel are not part of this module.
"""

from __future__ import annotations

import numpy as np

from digitalmodel.common import validate


def _trapezoid(y: np.ndarray, x: np.ndarray, axis: int = -1) -> np.ndarray:
    dx = np.diff(x)
    lo = np.take(y, range(len(x) - 1), axis=axis)
    hi = np.take(y, range(1, len(x)), axis=axis)
    return np.sum((lo + hi) * dx / 2.0, axis=axis)


def _vector(name: str, values: object, *, min_size: int = 1, non_negative: bool = False) -> np.ndarray:
    check = validate.non_negative_values if non_negative else validate.finite_values
    array = check(name, values)
    if array.ndim != 1 or array.size < min_size:
        raise ValueError(f"{name} must be one-dimensional with at least {min_size} values")
    return array


def _grid(name: str, values: object) -> np.ndarray:
    """A strictly increasing grid of at least two non-negative values."""
    grid = _vector(name, values, min_size=2, non_negative=True)
    if np.any(np.diff(grid) <= 0.0):
        raise ValueError(f"{name} must be strictly increasing")
    return grid


def retardation_kernel(omega: object, damping: object, t: object) -> np.ndarray:
    """Retardation kernel ``K(t)`` from the radiation damping ``B(omega)``.

    Accepted input: ``omega`` (rad/s) a strictly increasing 1-D grid of at
    least two non-negative finite values; ``damping`` (N s/m or the DOF's
    unit) the same length, finite and non-negative; ``t`` (s) a 1-D array
    of finite non-negative times. ``B`` is treated as zero outside the grid
    (trapezoid rule). Returns ``K`` at each ``t``.
    """
    w = _grid("omega", omega)
    b = _vector("damping", damping, non_negative=True)
    if b.shape != w.shape:
        raise ValueError("damping must have the same length as omega")
    times = _vector("t", t, non_negative=True)
    return 2.0 / np.pi * _trapezoid(b[None, :] * np.cos(np.outer(times, w)), w)


def added_mass_infinite(omega: object, added_mass: object, t: object, kernel: object) -> float:
    """Added mass at infinite frequency by Ogilvie's relation, mean over ``omega``.

    Accepted input: ``omega`` (rad/s) strictly increasing, finite and > 0;
    ``added_mass`` the same length, finite (it may be negative); ``t`` (s)
    a strictly increasing grid of non-negative times from the kernel's
    start; ``kernel`` finite, the same length as ``t``.
    """
    w = _grid("omega", omega)
    if w[0] <= 0.0:
        raise ValueError("Ogilvie's relation needs omega > 0")
    a = _vector("added_mass", added_mass)
    times = _grid("t", t)
    k = _vector("kernel", kernel)
    if a.shape != w.shape or k.shape != times.shape:
        raise ValueError("added_mass must match omega and kernel must match t")
    memory = _trapezoid(k[None, :] * np.sin(np.outer(w, times)), times) / w
    return float(np.mean(a + memory))


def simulate_cummins(
    mass: object, a_inf: object, stiffness: object, kernel: object, dt: object, force: object,
) -> np.ndarray:
    """Displacement from the Cummins equation, starting at rest.

    Accepted input: ``mass`` finite and > 0; ``a_inf`` and ``stiffness``
    finite and >= 0; ``kernel`` finite, 1-D, sampled at ``0, dt, 2 dt, ...``
    and zero after its last sample; ``dt`` (s) finite and > 0; ``force``
    finite, 1-D, at least two samples at the same step. Integration is
    Newmark average acceleration with the memory integral by the trapezoid
    rule. Returns ``x`` at each force sample.
    """
    mass = validate.positive("mass", mass)
    m = mass + validate.non_negative("a_inf", a_inf)
    c = validate.non_negative("stiffness", stiffness)
    k = _vector("kernel", kernel)
    dt = validate.positive("dt", dt)
    f = _vector("force", force, min_size=2)
    n = f.size
    x, v, acc = np.zeros(n), np.zeros(n), np.zeros(n)
    acc[0] = f[0] / m
    k0 = k[0]
    lag = np.zeros(n)
    lag[: min(n, k.size)] = k[: min(n, k.size)]
    for i in range(n - 1):
        j = i + 1
        # Memory from v_0 .. v_i; v_j's share 0.5*dt*K0*v_j is implicit.
        hist = dt * (np.dot(lag[j - 1:0:-1], v[1:j]) + 0.5 * lag[j] * v[0])
        xp = x[i] + dt * v[i] + dt * dt / 4.0 * acc[i]
        vp = v[i] + dt / 2.0 * acc[i]
        acc[j] = (f[j] - c * xp - 0.5 * dt * k0 * vp - hist) / (
            m + c * dt * dt / 4.0 + k0 * dt * dt / 4.0)
        x[j] = xp + dt * dt / 4.0 * acc[j]
        v[j] = vp + dt / 2.0 * acc[j]
    return x
