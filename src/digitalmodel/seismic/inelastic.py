# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Elastoplastic and bilinear SDOF response to ground acceleration, in SI units.

Per unit mass the equation is u'' + 2*zeta*w*u' + fs(u)/m = -ag, with
w = 2*pi/T and k = w². The spring is bilinear with kinematic hardening:
fs/m = k*(u - up), kept within alpha*k*u +/- (1 - alpha)*k*uy, where uy is
the yield displacement, up the plastic (permanent) displacement and alpha
the post-yield stiffness ratio. alpha = 0 (the default) is the
elastic-perfectly-plastic spring, |fs/m| <= k*uy; alpha = 1 is linear.
Viscous damping uses the elastic w.

Time stepping is the Newmark average-acceleration scheme of
:mod:`digitalmodel.seismic.sdof` (gamma = 1/2, beta = 1/4). The residual of
each step is monotone and piecewise linear in u[n+1]: the elastic trial is
solved first, and if its force leaves the band the step is solved again on
the bounding line fs = alpha*k*u +/- (1 - alpha)*fy, which is the exact
root of that residual. Yield is detected at
step ends only; the yield point is not located within a step, so the time
step must be fine relative to T. The ductility demand is max|u| / uy.

Constant-ductility spectrum (Chopra, Dynamics of Structures, 4th ed., 2012,
Chapter 7): for each period, u0 is the peak elastic deformation and the
normalized strength fybar = uy / u0 is the largest value at which the
ductility demand reaches the target mu; the reduction factor is
Ry = 1 / fybar and the yield pseudo-acceleration Ay = w²*uy. fybar is
scanned down a geometric grid from 1 and the first bracket is bisected, so
a crossing that falls and rises again between two grid points is missed.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import (
    finite, finite_values, in_range, non_negative, positive, real,
)
from digitalmodel.seismic.sdof import integrate_sdof


def _post_yield_ratio(value: object) -> float:
    """Post-yield stiffness ratio in [0, 1], edges snapped (see docstring)."""
    alpha = finite("post_yield_stiffness_ratio", value)
    if math.isclose(alpha, 1.0, rel_tol=1e-9):
        return 1.0
    if math.isclose(alpha, 0.0, abs_tol=1e-12):
        return 0.0
    return in_range("post_yield_stiffness_ratio", alpha, 0.0, 1.0)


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
    post_yield_stiffness_ratio: float = 0.0,
) -> ElastoplasticResult:
    """Integrate a bilinear (by default elastoplastic) base-driven oscillator.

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
        post_yield_stiffness_ratio: alpha, the post-yield over the elastic
            stiffness, a finite real in [0, 1]; values within 1e-9 of 1
            (relative) or 1e-12 of 0 count as the edge.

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
    alpha = _post_yield_ratio(post_yield_stiffness_ratio)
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
        offset = force - alpha * k * x
        if abs(offset) > (1.0 - alpha) * fy:
            # On the bounding line fs = alpha*k*x + side*(1 - alpha)*fy.
            side = (1.0 - alpha) * np.copysign(fy, offset)
            x = (rhs - side) / (a_eff + alpha * k)
            force = alpha * k * x + side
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


@dataclass(frozen=True)
class ConstantDuctilitySpectrum:
    """Per-period strength for one target ductility and damping ratio (SI).

    ``strength_ratio`` is fybar = uy / u0, ``reduction_factor`` Ry = 1/fybar,
    ``yield_pseudo_acceleration_m_s2`` Ay = w²*uy, ``elastic_sd_m`` u0 and
    ``achieved_ductility`` the demand at the returned strength.
    """

    period_s: np.ndarray
    damping_ratio: float
    target_ductility: float
    strength_ratio: np.ndarray
    reduction_factor: np.ndarray
    yield_displacement_m: np.ndarray
    yield_pseudo_acceleration_m_s2: np.ndarray
    elastic_sd_m: np.ndarray
    achieved_ductility: np.ndarray


def constant_ductility_spectrum(
    time_s: list[float] | np.ndarray,
    ground_acceleration_m_s2: list[float] | np.ndarray,
    periods_s: list[float] | np.ndarray,
    *,
    target_ductility: float,
    damping_ratio: float = 0.05,
    min_strength_ratio: float = 1e-3,
    grid_points: int = 120,
    post_yield_stiffness_ratio: float = 0.0,
) -> ConstantDuctilitySpectrum:
    """Solve, per period, the largest strength giving the target ductility.

    Args:
        time_s, ground_acceleration_m_s2: As integrate_elastoplastic_sdof.
        periods_s: Positive finite periods (s); dt must not exceed T/10.
        target_ductility: Finite mu >= 1; mu = 1 returns fybar = 1.
        damping_ratio: Finite fraction of critical damping, >= 0.
        min_strength_ratio: Lowest fybar scanned, in (0, 1).
        grid_points: Integer scan points from 1 down to min_strength_ratio,
            at least 2.
        post_yield_stiffness_ratio: alpha in [0, 1], as
            integrate_elastoplastic_sdof; 0 is elastoplastic.

    Raises:
        TypeError: A scalar that is not a real number (bool, None, complex,
            text, time values), or a non-integer grid_points.
        ValueError: Out-of-domain inputs, a record with zero elastic
            response at a period, or a target not reached at
            min_strength_ratio.
    """
    periods = finite_values("periods_s", periods_s).ravel()
    if periods.size == 0 or np.any(periods <= 0.0):
        raise ValueError("periods_s must hold at least one positive period")
    mu = real("target_ductility", target_ductility)
    if not (np.isfinite(mu) and (mu >= 1.0 or math.isclose(mu, 1.0, rel_tol=1e-9))):
        raise ValueError(f"target_ductility must be finite and >= 1, got {mu!r}")
    if math.isclose(mu, 1.0, rel_tol=1e-9):
        mu = 1.0
    zeta = non_negative("damping_ratio", damping_ratio)
    alpha = _post_yield_ratio(post_yield_stiffness_ratio)
    low = in_range("min_strength_ratio", min_strength_ratio, 0.0, 1.0,
                   low_inclusive=False, high_inclusive=False)
    if isinstance(grid_points, (bool, np.bool_)) or not isinstance(
        grid_points, (int, np.integer)
    ):
        raise TypeError(f"grid_points must be an integer, got {grid_points!r}")
    if grid_points < 2:
        raise ValueError("grid_points must be at least 2")
    time = finite_values("time_s", time_s)
    if time.ndim == 1 and time.size >= 2:
        dt = float(time[1] - time[0])
        if dt > periods.min() / 10.0 * (1.0 + 1e-9):
            raise ValueError(
                f"time step {dt:g} s exceeds T/10 for the shortest period "
                f"{periods.min():g} s"
            )
    grid = np.geomspace(1.0, low, int(grid_points))
    out = np.empty((5, periods.size))
    for j, period in enumerate(periods):
        elastic = integrate_sdof(
            time_s, ground_acceleration_m_s2,
            natural_period_s=float(period), damping_ratio=zeta,
        )
        u0 = float(np.max(np.abs(elastic.relative_displacement_m)))
        if not u0 > 0.0:
            raise ValueError(f"elastic response is zero at period {period:g} s")

        def demand(ratio: float) -> float:
            return integrate_elastoplastic_sdof(
                time_s, ground_acceleration_m_s2, natural_period_s=float(period),
                yield_displacement_m=ratio * u0, damping_ratio=zeta,
                post_yield_stiffness_ratio=alpha,
            ).ductility_demand

        def reached(value: float) -> bool:
            return value >= mu or math.isclose(value, mu, rel_tol=1e-9)

        if mu == 1.0:
            ratio, achieved = 1.0, demand(1.0)
        else:
            hi, lo, found = 1.0, None, None
            for ratio in grid[1:]:
                value = demand(float(ratio))
                if reached(value):
                    lo, found = float(ratio), value
                    break
                hi = float(ratio)
            if lo is None:
                raise ValueError(
                    f"target_ductility {mu:g} not reached at period {period:g} s "
                    f"down to strength ratio {low:g}"
                )
            for _ in range(60):  # invariant: demand(lo) >= mu > demand(hi)
                if hi - lo <= 1e-10 * hi:
                    break
                mid = 0.5 * (lo + hi)
                value = demand(mid)
                if reached(value):
                    lo, found = mid, value
                else:
                    hi = mid
            ratio, achieved = lo, found
        w = 2.0 * np.pi / period
        out[:, j] = (ratio, ratio * u0, w * w * ratio * u0, u0, achieved)
    return ConstantDuctilitySpectrum(
        period_s=periods,
        damping_ratio=zeta,
        target_ductility=mu,
        strength_ratio=out[0],
        reduction_factor=1.0 / out[0],
        yield_displacement_m=out[1],
        yield_pseudo_acceleration_m_s2=out[2],
        elastic_sd_m=out[3],
        achieved_ductility=out[4],
    )
