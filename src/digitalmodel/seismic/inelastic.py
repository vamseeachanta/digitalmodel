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

Loads vary linearly between samples. On each branch (elastic, or on the
bounding line fs = alpha*k*u +/- (1 - alpha)*fy) the equation is linear,
so the response is advanced exactly with the matrix exponential of
:func:`digitalmodel.seismic.sdof._ramp_step`, the propagator that
``integrate_sdof`` uses; no time-stepping phase error accumulates. Each
sample is split into internal steps of at most T/320. Yield onset and
unloading (velocity reversal on the bounding line) are located inside an
internal step by a safeguarded Newton solve on the exact series in time, and the step goes
on along the new branch. An onset that enters and leaves the band between
two internal-step ends is missed; that overshoot is below
1 - cos(pi/320) = 4.8e-5 of the amplitude. The ductility demand is
max|u| / uy over internal-step ends and events. Without yielding the
history equals ``integrate_sdof`` to rounding.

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
from digitalmodel.seismic.sdof import _ramp_step, integrate_sdof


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
    sample; ``ductility_demand`` is the peak |u| over internal steps and
    yield events divided by uy (below 1 if it never yields); it is at least
    max|u| over the samples divided by uy.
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

    u, v, a, fs, up = np.empty((5, time.size))
    peak = _response(ground, float(steps[0]), period, zeta, uy, alpha, u0, v0,
                     (u, v, a, fs, up))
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
        ductility_demand=float(peak / uy),
    )


def _substeps(dt, period, zeta):
    """Internal steps per sample: T/320 or finer, and short enough for the series.

    Yield and unloading are located inside each internal step. The count
    keeps w*h <= 2*pi/320 so an onset hidden between internal-step ends
    leaves an overshoot below 1 - cos(pi/320) = 4.8e-5 of the amplitude,
    and r*h <= 1/8 (r the spectral radius) for the event series.
    """
    w = 2 * math.pi / period
    rate = w * max(1.0, zeta + math.sqrt(max(zeta*zeta - 1.0, 0.0)))
    count = max(1, math.ceil(320 * dt / period), math.ceil(8 * rate * dt))
    if count > 4096:
        raise ValueError("time step too coarse for converged inelastic response")
    return count


def _series(stiffness, damping, h, rate):
    """(A*h)**n/n!, first two rows, for state (u, v, ag, slope).

    Terms stop at the first n with (r*h)**(n+1)/(n+1)! < 1e-20, r the
    spectral radius; r*h <= 1/8 needs at most 14 terms.
    """
    system = np.array([[0., 1., 0., 0.], [-stiffness, -damping, -1., 0.],
                       [0., 0., 0., 1.], [0., 0., 0., 0.]]) * h
    out, term, bound, n = [], np.eye(4), 1.0, 0
    while True:
        n += 1
        term = term @ system / n
        out.append(term[:2].copy())
        bound *= rate * h / (n + 1)
        if bound < 1e-20 or n >= 30:
            return np.array(out)


def _coefficients(series, z):
    """Per-candidate polynomial coefficients c_n of (u, v)(theta) - (u, v)(0)."""
    return np.einsum("nij,mj->nmi", series, z)


def _advance(coefficients, z, theta):
    """State rows (u, v) after a fraction theta of the step (Horner)."""
    acc = coefficients[-1]
    for c in coefficients[-2::-1]:
        acc = acc * theta[:, None] + c
    return z[:, :2] + acc * theta[:, None]


def _root(coefficients, z, weights, const, high):
    """Root in (0, high] of f = weights . (u, v)(theta) + const, f(0) and f(high) of opposite sign.

    f is a polynomial in theta; safeguarded Newton keeps a sign bracket and
    falls back to bisection when a step leaves it.
    """
    poly = coefficients @ weights  # (terms, m)
    f0 = z[:, :2] @ weights + const
    orders = np.arange(1, len(poly) + 1)[:, None]

    def value(theta):
        acc, slope = poly[-1], poly[-1] * orders[-1]
        for c, n in zip(poly[-2::-1], orders[-2::-1]):
            acc = acc * theta + c
            slope = slope * theta + c * n
        return f0 + acc * theta, slope

    low = np.zeros_like(high)
    f_high = value(high)[0]
    theta = np.clip(high * f0 / np.where(f0 != f_high, f0 - f_high, 1.0), 0, high)
    for _ in range(60):
        f, df = value(theta)
        below = np.sign(f) == np.sign(f0)
        low, high = np.where(below, theta, low), np.where(below, high, theta)
        with np.errstate(divide="ignore", invalid="ignore"):
            step = theta - f / df
        inside = np.isfinite(step) & (step >= low) & (step <= high)
        new = np.where(inside, step, 0.5 * (low + high))
        if np.all(np.abs(new - theta) <= 1e-12 * np.maximum(high, 1e-300)):
            return new
        theta = new
    return theta


class _Column:
    """Propagators and series of one period, damping and post-yield ratio."""

    def __init__(self, dt, period, zeta, alpha):
        self.count = _substeps(dt, period, zeta)
        self.h = dt / self.count
        w = 2 * math.pi / period
        self.k, self.c, self.alpha = w*w, 2*zeta*w, alpha
        self.elastic = _ramp_step(self.k, self.c, np.ones(1), self.h)
        self.plastic = _ramp_step(alpha*self.k, self.c, np.ones(1), self.h)
        rate = w * max(1.0, zeta + math.sqrt(max(zeta*zeta - 1.0, 0.0)))
        self.elastic_series = _series(self.k, self.c, self.h, rate)
        self.plastic_series = _series(alpha*self.k, self.c, self.h, rate)


def _events(col, x, v, p, b, half, load, slope):
    """Advance candidates through one internal step that holds a branch change.

    Segments run on the current branch to the end of the step or to the
    first event, located by safeguarded Newton on the exact series: yield onset on the elastic branch,
    velocity reversal on a yield branch. Returns x, v, p, b and the peak
    |u| over the segment ends.
    """
    k, alpha, h = col.k, col.alpha, col.h
    remaining = np.ones(x.size)
    peak = np.abs(x)
    for _ in range(4):
        active = remaining > 0
        if not active.any():
            return x, v, p, b, peak
        b = np.where(active & (b * v < 0), 0., b)  # reversed at the segment start
        start = load + slope * h * (1 - remaining)
        side = b * half
        z_el = np.stack((x - p, v, start, np.full(x.size, slope)), 1)
        z_pl = np.stack((x, v, start + side, np.full(x.size, slope)), 1)
        c_el = _coefficients(col.elastic_series, z_el)
        c_pl = _coefficients(col.plastic_series, z_pl)
        end_el = _advance(c_el, z_el, remaining)
        end_pl = _advance(c_pl, z_pl, remaining)
        elastic, yielding = active & (b == 0), active & (b != 0)
        x_new = np.where(elastic, end_el[:, 0] + p, end_pl[:, 0])
        v_new = np.where(elastic, end_el[:, 1], end_pl[:, 1])
        offset = k*((1-alpha)*x_new - p)
        onset = elastic & (np.abs(offset) > half)
        unload = yielding & (b * v_new < 0)
        done = active & ~onset & ~unload
        x, v = np.where(done, x_new, x), np.where(done, v_new, v)
        p = np.where(done & yielding, (1-alpha)*x - side/k, p)
        remaining = np.where(done, 0., remaining)
        if onset.any():
            i = np.flatnonzero(onset)
            sign = np.sign(offset[i])
            # offset = k*((1 - alpha)*(y + p) - p) with y = u - p.
            const = -k*alpha*p[i] - sign*half[i]
            t = _root(c_el[:, i], z_el[i], np.array([k*(1-alpha), 0.]), const, remaining[i])
            st = _advance(c_el[:, i], z_el[i], t)
            x[i], v[i], b[i] = st[:, 0] + p[i], st[:, 1], sign
            remaining[i] -= t
        if unload.any():
            i = np.flatnonzero(unload)
            t = _root(c_pl[:, i], z_pl[i], np.array([0., 1.]), 0., remaining[i])
            st = _advance(c_pl[:, i], z_pl[i], t)
            x[i], v[i], b[i] = st[:, 0], st[:, 1], 0.
            p[i] = (1-alpha)*x[i] - side[i]/k
            remaining[i] -= t
        peak = np.maximum(peak, np.abs(x))
    if np.any(remaining > 0):
        raise ValueError("too many yield events inside one internal step")
    return x, v, p, b, peak


def _scalar(col, ground, dt, x, v, half, history):
    """The loop of ``_response`` for one yield value, in Python floats."""
    k, c, h, alpha = col.k, col.c, col.h, col.alpha
    finite_half = half if math.isfinite(half) else 0.
    (e00, e01, e02, e03), (e10, e11, e12, e13) = col.elastic.tolist()
    (q00, q01, q02, q03), (q10, q11, q12, q13) = col.plastic.tolist()
    p = b = 0.
    peak = abs(x)
    ground = [float(item) for item in ground]
    for i in range(1, len(ground)):
        slope = (ground[i] - ground[i-1]) / dt
        for j in range(col.count):
            load = ground[i-1] + slope * h * j
            if b == 0:
                y = x - p
                x_new = e00*y + e01*v + e02*load + e03*slope + p
                v_new = e10*y + e11*v + e12*load + e13*slope
                p_new = p
                event = abs(k*((1-alpha)*x_new - p)) > half
            else:
                side = b * finite_half
                g = load + side
                x_new = q00*x + q01*v + q02*g + q03*slope
                v_new = q10*x + q11*v + q12*g + q13*slope
                p_new = (1-alpha)*x_new - side/k
                event = b*v < 0 or b*v_new < 0
            if event:
                xs, vs, ps, bs, tops = _events(col, np.array([x]), np.array([v]),
                                               np.array([p]), np.array([b]),
                                               np.array([half]), load, slope)
                x_new, v_new, p_new, b = float(xs[0]), float(vs[0]), float(ps[0]), float(bs[0])
                peak = max(peak, float(tops[0]))
            x, v, p = x_new, v_new, p_new
            if abs(x) > peak:
                peak = abs(x)
        if history is not None:
            force = k*(x - p) if b == 0 else alpha*k*x + b*finite_half
            for row, value in zip(history, (x, v, -ground[i] - c*v - force, force, p)):
                row[i] = value
    return peak


def _response(ground, dt, period, zeta, uy, alpha, x=0., v=0., history=None):
    """Exact piecewise-linear response for one yield value or a vector of candidates.

    Between events each branch is linear and the load is a ramp, so it is
    advanced with exp(A*h) (``sdof._ramp_step``): elastic, k(u - up) with
    state (u - up, v, ag, slope), or yielding, alpha*k*u + s with
    s = +/-(1 - alpha)*k*uy added to ag. Internal steps that hold a branch
    change go through ``_events``. Returns the peak |u| over internal step
    ends and events, a float for a scalar uy and an array otherwise.
    """
    col = _Column(dt, period, zeta, alpha)
    k, c, h = col.k, col.c, col.h
    vector = np.ndim(uy) > 0
    uy = np.atleast_1d(np.asarray(uy, dtype=float))
    m = uy.size
    half = np.where(np.isinf(uy), np.inf, (1-alpha)*k*uy)
    finite_half = np.where(np.isfinite(half), half, 0.)
    x, v = np.full(m, float(x)), np.full(m, float(v))
    p, b = np.zeros(m), np.zeros(m)
    (e00, e01, e02, e03), (e10, e11, e12, e13) = col.elastic.tolist()
    (q00, q01, q02, q03), (q10, q11, q12, q13) = col.plastic.tolist()
    peak = np.abs(x)

    def record(i, load):
        force = np.where(b == 0, k*(x - p), alpha*k*x + b*finite_half)
        for row, value in zip(history, (x, v, -load - c*v - force, force, p)):
            row[i] = value[0]

    if history is not None:
        record(0, ground[0])
    if not vector:
        top = _scalar(col, ground, dt, float(x[0]), float(v[0]), float(half[0]), history)
        return max(float(peak[0]), top)
    for i in range(1, len(ground)):
        slope = (ground[i] - ground[i-1]) / dt
        for j in range(col.count):
            load = ground[i-1] + slope * h * j
            side = b * finite_half
            y = x - p
            xe = e00*y + e01*v + e02*load + e03*slope + p
            ve = e10*y + e11*v + e12*load + e13*slope
            g = load + side
            xp = q00*x + q01*v + q02*g + q03*slope
            vp = q10*x + q11*v + q12*g + q13*slope
            elastic = b == 0
            x_new = np.where(elastic, xe, xp)
            v_new = np.where(elastic, ve, vp)
            event = np.where(elastic, np.abs(k*((1-alpha)*xe - p)) > half,
                             (b*v < 0) | (b*vp < 0))
            p_new = np.where(elastic, p, (1-alpha)*x_new - side/k)
            if event.any():
                n = np.flatnonzero(event)
                (x_new[n], v_new[n], p_new[n], b[n], top) = _events(
                    col, x[n], v[n], p[n], b[n], half[n], load, slope)
                peak[n] = np.maximum(peak[n], top)
            x, v, p = x_new, v_new, p_new
            peak = np.maximum(peak, np.abs(x))
        if history is not None:
            record(i, ground[i])
    if not np.all(np.isfinite(peak)):
        raise ValueError("inputs exceed the floating-point range for SDOF response")
    return peak if vector else float(peak[0])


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
            at least 2. The refined scan uses at least 1191 points.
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
    # Refine each default log interval tenfold before accepting a bracket.
    grid = np.geomspace(1.0, low, max(1191, int(grid_points)))
    ground = finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2)
    out = np.empty((5, periods.size))
    for j, period in enumerate(periods):
        integrate_sdof(time, ground, natural_period_s=float(period), damping_ratio=zeta)
        u0 = _response(ground, dt, float(period), zeta, math.inf, 0.)
        if not u0 > 0.0:
            raise ValueError(f"elastic response is zero at period {period:g} s")

        def demand(ratio: float) -> float:
            return _response(ground, dt, float(period), zeta, ratio*u0, alpha) / (ratio*u0)

        def reached(value: float) -> bool:
            return value >= mu or math.isclose(value, mu, rel_tol=1e-9)

        if mu == 1.0:
            ratio, achieved = 1.0, demand(1.0)
        else:
            strengths = grid * u0
            demands = _response(ground, dt, float(period), zeta, strengths, alpha) / strengths
            crossings = np.flatnonzero(demands[1:] >= mu*(1-1e-9))
            if not crossings.size:
                raise ValueError(
                    f"target_ductility {mu:g} not reached at period {period:g} s "
                    f"down to strength ratio {low:g}"
                )
            index = int(crossings[0])
            hi, lo = float(grid[index]), float(grid[index+1])
            found = demand(lo)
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
