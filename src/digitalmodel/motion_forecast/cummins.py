"""Cummins radiation-memory equation, one DOF and coupled (digitalmodel #1358).

The time-domain equation of motion of a floating body in one DOF is::

    (M + A_inf) x''(t) + integral_0^t K(t - s) x'(s) ds + C x(t) = F(t)

(W. E. Cummins, 1962, David Taylor Model Basin Report 1661). The
retardation kernel comes from the radiation damping, and the added mass at
infinite frequency from Ogilvie's relation (T. F. Ogilvie, 1964, Fifth
Symposium on Naval Hydrodynamics)::

    K(t)  = (2/pi) * integral_0^inf B(w) cos(w t) dw
    A_inf = A(w) + (1/w) * integral_0^inf K(t) sin(w t) dt

:func:`cummins_forecast` feeds it the wave excitation force of a phased
forecast, transferred through an excitation-force RAO the same way
:mod:`.reconstruct` transfers a motion RAO. :func:`retardation_kernel_matrix`
and :func:`simulate_cummins_coupled` solve the same equation with coupled
DOFs (matrix M, A_inf, C and K), and :func:`cummins_forecast_coupled`
drives that solver with the excitation force of each DOF. A state-space
fit of the kernel is not part of this module.
"""

from __future__ import annotations

from collections.abc import Sequence

import numpy as np

from digitalmodel.common import validate

from .models import DOF_NAMES, ROTATION_DOFS, MotionForecast, WaveForecast
from .reconstruct import wavenumber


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


def retardation_kernel_matrix(omega: object, damping: object, t: object) -> np.ndarray:
    """Retardation kernel matrix ``K(t)`` from the damping matrix ``B(omega)``.

    Accepted input: ``omega`` as in :func:`retardation_kernel`; ``damping``
    finite, shape ``(len(omega), n, n)`` (off-diagonal terms may be
    negative); ``t`` (s) a 1-D array of finite non-negative times. Returns
    ``K`` with shape ``(len(t), n, n)``.
    """
    w = _grid("omega", omega)
    b = validate.finite_values("damping", damping)
    if b.ndim != 3 or b.shape[0] != w.size or b.shape[1] != b.shape[2]:
        raise ValueError(f"damping must have shape (len(omega), n, n), got {b.shape}")
    times = _vector("t", t, non_negative=True)
    weights = np.moveaxis(b, 0, -1)[None] * np.cos(np.outer(times, w))[:, None, None, :]
    return 2.0 / np.pi * _trapezoid(weights, w)


def _square(name: str, values: object, n: int) -> np.ndarray:
    array = validate.finite_values(name, values)
    if array.shape != (n, n):
        raise ValueError(f"{name} must be a square ({n}, {n}) matrix, got {array.shape}")
    return array


def simulate_cummins_coupled(
    mass: object, a_inf: object, stiffness: object, kernel: object, dt: object, force: object,
) -> np.ndarray:
    """Displacements of coupled DOFs from the Cummins equation, starting at rest.

    Solves ``(M + A_inf) x'' + int_0^t K(t - s) x'(s) ds + C x = F`` with
    the same Newmark average-acceleration scheme as :func:`simulate_cummins`;
    with diagonal matrices it gives the one-DOF result for each DOF.

    Accepted input: ``mass`` an ``(n, n)`` finite, symmetric, positive
    definite matrix; ``a_inf`` and ``stiffness`` ``(n, n)`` finite matrices
    (not required symmetric); ``kernel`` finite, shape ``(nk, n, n)`` with
    ``nk >= 1``, sampled at ``0, dt, 2 dt, ...`` and zero after its last
    sample; ``dt`` (s) finite and > 0; ``force`` finite, shape ``(nt, n)``
    with ``nt >= 2``. ``M + A_inf`` and the Newmark matrix must be
    non-singular. Returns ``x`` with shape ``(nt, n)``.
    """
    m = validate.finite_values("mass", mass)
    if m.ndim != 2 or m.shape[0] != m.shape[1]:
        raise ValueError(f"mass must be a square matrix, got shape {m.shape}")
    n = m.shape[0]
    if not np.allclose(m, m.T, rtol=1e-9, atol=0.0):
        raise ValueError("mass must be symmetric")
    if np.any(np.linalg.eigvalsh(m) <= 0.0):
        raise ValueError("mass must be positive definite")
    m_tot = m + _square("a_inf", a_inf, n)
    c = _square("stiffness", stiffness, n)
    k = validate.finite_values("kernel", kernel)
    if k.ndim != 3 or k.shape[0] < 1 or k.shape[1:] != (n, n):
        raise ValueError(f"kernel must have shape (nk >= 1, {n}, {n}), got {k.shape}")
    dt = validate.positive("dt", dt)
    f = validate.finite_values("force", force)
    if f.ndim != 2 or f.shape[0] < 2 or f.shape[1] != n:
        raise ValueError(f"force must have shape (nt >= 2, {n}), got {f.shape}")
    nt = f.shape[0]
    k0 = k[0]
    try:
        acc0 = np.linalg.solve(m_tot, f[0])
        eff_inv = np.linalg.inv(m_tot + (c + k0) * dt * dt / 4.0)
    except np.linalg.LinAlgError as exc:
        raise ValueError("M + A_inf or the Newmark matrix is singular") from exc
    x, v, acc = np.zeros((nt, n)), np.zeros((nt, n)), np.zeros((nt, n))
    acc[0] = acc0
    lag = np.zeros((nt, n, n))
    lag[: min(nt, k.shape[0])] = k[: min(nt, k.shape[0])]
    for i in range(nt - 1):
        j = i + 1
        # Memory from v_0 .. v_i; v_j's share 0.5*dt*K0*v_j is implicit.
        hist = dt * (np.einsum("mab,mb->a", lag[j - 1:0:-1], v[1:j]) + 0.5 * lag[j] @ v[0])
        xp = x[i] + dt * v[i] + dt * dt / 4.0 * acc[i]
        vp = v[i] + dt / 2.0 * acc[i]
        acc[j] = eff_inv @ (f[j] - c @ xp - 0.5 * dt * k0 @ vp - hist)
        x[j] = xp + dt * dt / 4.0 * acc[j]
        v[j] = vp + dt / 2.0 * acc[j]
    return x


def _to_forecast_units(dof: str, x: np.ndarray) -> np.ndarray:
    """Solver output to the MotionForecast convention: rotations rad -> deg."""
    return np.rad2deg(x) if dof in ROTATION_DOFS else x


def _excitation_force(forecast: WaveForecast, force_rao, dofs: tuple, dt: object,
                      asset_location: object):
    """Excitation force of each DOF in ``dofs`` at the asset, on the forecast grid.

    Accepts the forecast, force RAO, time step and locations documented in
    :func:`cummins_forecast`, with a nonempty tuple of distinct DOF names.
    Returns ``(t, force, loc, t0, horizon)`` with ``force`` of shape
    ``(len(t), len(dofs))``.
    """
    if not isinstance(dofs, tuple):
        raise TypeError("dofs must be an ordered tuple of DOF names")
    if not dofs:
        raise ValueError("dofs must name at least one DOF")
    for name in dofs:
        if not isinstance(name, str) or name not in DOF_NAMES:
            raise ValueError(f"unknown dof {name!r}; expected one of {DOF_NAMES}")
    if len(set(dofs)) != len(dofs):
        raise ValueError(f"dofs must be distinct, got {dofs}")
    dt = validate.positive("dt", dt)
    loc = validate.finite_values("asset_location", asset_location)
    if loc.shape != (2,):
        raise ValueError(f"asset_location must be (x, y), got {asset_location!r}")
    if not forecast.components:
        raise ValueError("forecast has no wave components")
    t0 = validate.finite("origin_time", forecast.origin_time)
    horizon = validate.positive("horizon", forecast.horizon)
    ref = validate.finite_values("phase_reference_location",
                                 forecast.phase_reference_location)
    if ref.shape != (2,):
        raise ValueError(f"phase_reference_location must be (x, y), got shape {ref.shape}")
    depth = forecast.water_depth
    if depth is not None:
        depth = validate.real("water_depth", depth)
    if horizon < dt:
        raise ValueError(f"horizon {horizon} s is shorter than one dt = {dt} s")
    end = validate.finite("origin_time + horizon", t0 + horizon)
    # Allow one ULP in the step count (0.3 / 0.1 rounds just below 3).
    steps = validate.finite("horizon / dt", horizon / dt)
    n = int(np.nextafter(steps, np.inf)) + 1
    t = t0 + dt * np.arange(n)
    t[-1] = min(t[-1], end)
    if np.any(t[1:] <= t[:-1]):
        raise ValueError("forecast times must be strictly increasing")
    force = np.zeros((n, len(dofs)))
    for c in forecast.components:
        omega = validate.non_negative("component omega", c.omega)
        amp, phase, heading = (validate.finite(f"component {f}", getattr(c, f))
                               for f in ("amplitude", "phase", "heading"))
        brad = np.deg2rad(heading)
        proj = np.cos(brad) * (loc[0] - ref[0]) + np.sin(brad) * (loc[1] - ref[1])
        arg = omega * t + phase - wavenumber(omega, depth) * proj
        for j, dof in enumerate(dofs):
            name = f"force RAO for {dof} at omega={omega}"
            response = force_rao.H(dof, omega, heading)
            # A transfer can carry phase. Validate both parts before any
            # conversion that could discard a mask or parse a string.
            if np.ma.is_masked(response):
                raise ValueError(f"{name} must not be masked")
            if isinstance(response, (complex, np.complexfloating)) or (
                isinstance(response, np.ndarray) and response.dtype.kind == "c"
            ):
                h = complex(validate.finite(name, response.real),
                            validate.finite(name, response.imag))
            else:
                h = validate.finite(name, response)
            if amp == 0 or h == 0:
                continue
            if omega >= np.pi / dt:
                raise ValueError(f"{name} must be below the Nyquist frequency for dt={dt}")
            force[:, j] += amp * abs(h) * np.cos(arg + np.angle(h))
    return t, force, loc, t0, horizon


def cummins_forecast(
    forecast: WaveForecast, force_rao, dof: str, *, mass: object, a_inf: object,
    stiffness: object, kernel: object, dt: object,
    asset_location: object = (0.0, 0.0),
) -> MotionForecast:
    """One-DOF motion from the Cummins equation driven by a phased forecast.

    The excitation force at the asset is::

        F(t) = sum_i a_i |H_F(w_i, b_i)| cos(w_i t + phi_i - k_i d_i + arg H_F)

    with ``d_i`` the reference-to-asset offset projected on heading ``b_i``
    (deg, going-to) and ``k_i`` from :func:`.reconstruct.wavenumber`. It is
    sampled at ``origin_time + n dt`` up to the horizon and passed to
    :func:`simulate_cummins`. The body starts at rest at ``origin_time``, so
    the first part of the record holds the start-up transient; metadata
    flags this with ``starts_at_rest``.

    Accepted input: ``forecast`` with at least one component whose
    ``omega`` is finite and >= 0 and ``amplitude``, ``phase`` and
    ``heading`` are finite, ``origin_time`` finite and ``horizon`` finite
    and >= ``dt``. The end time must be finite and grid times strictly
    increasing. Both ``phase_reference_location`` and ``asset_location``
    are finite real pairs (m). Depth is positive, with None or positive
    infinity for deep water. ``force_rao.H(dof, omega, heading)`` returns
    an unmasked finite real or complex scalar (force per metre of wave
    amplitude). Each nonzero excitation requires ``omega < pi / dt``.
    ``dof`` is a name from ``DOF_NAMES``. Supply ``mass``, ``a_inf``,
    ``stiffness``, ``kernel`` and ``dt`` as in :func:`simulate_cummins`.
    A rotation is solved in radians and returned in degrees, as
    :class:`MotionForecast` holds rotations.
    """
    t, force, loc, t0, horizon = _excitation_force(forecast, force_rao, (dof,), dt,
                                                    asset_location)
    force = force[:, 0]
    x = simulate_cummins(mass, a_inf, stiffness, kernel, dt, force)
    return MotionForecast(
        t=t, dof={dof: _to_forecast_units(dof, x)}, origin_time=t0, horizon=horizon,
        metadata={"method": "cummins", "starts_at_rest": True, "force": force,
                  "asset_location": (float(loc[0]), float(loc[1])),
                  "n_components": len(forecast.components)},
    )


def cummins_forecast_coupled(
    forecast: WaveForecast, force_rao, dofs, *, mass: object, a_inf: object,
    stiffness: object, kernel: object, dt: object,
    asset_location: object = (0.0, 0.0),
) -> MotionForecast:
    """Coupled-DOF motion from the Cummins equation driven by a phased forecast.

    Builds the excitation force of each DOF in ``dofs`` as
    :func:`cummins_forecast` does, stacks them in the order of ``dofs`` and
    passes them to :func:`simulate_cummins_coupled`. Row and column ``j`` of
    ``mass``, ``a_inf``, ``stiffness`` and ``kernel`` belong to ``dofs[j]``.
    The body starts at rest at ``origin_time`` (``starts_at_rest`` in
    metadata). The matrices and force RAO are in consistent SI units, with
    rotations in radians (moments in N m, rotational stiffness in N m/rad);
    rotations in the returned :class:`MotionForecast` are converted to
    degrees, its unit convention.

    Accepted input: ``dofs`` a non-empty ordered sequence of distinct names
    from ``DOF_NAMES`` (excluding bare strings). Supply ``forecast``, ``force_rao``,
    ``asset_location`` and ``dt`` as in :func:`cummins_forecast`; ``mass``,
    ``a_inf``, ``stiffness`` and ``kernel`` as in
    :func:`simulate_cummins_coupled` with ``n = len(dofs)``.
    """
    if isinstance(dofs, (str, bytes)) or not isinstance(dofs, (Sequence, np.ndarray)):
        raise TypeError("dofs must be an ordered sequence of DOF names")
    names = tuple(dofs)
    t, force, loc, t0, horizon = _excitation_force(forecast, force_rao, names, dt,
                                                    asset_location)
    x = simulate_cummins_coupled(mass, a_inf, stiffness, kernel, dt, force)
    return MotionForecast(
        t=t, dof={name: _to_forecast_units(name, x[:, j]) for j, name in enumerate(names)},
        origin_time=t0, horizon=horizon,
        metadata={"method": "cummins_coupled", "starts_at_rest": True,
                  "force": {name: force[:, j] for j, name in enumerate(names)},
                  "dofs": names,
                  "asset_location": (float(loc[0]), float(loc[1])),
                  "n_components": len(forecast.components)},
    )
