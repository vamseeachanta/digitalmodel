"""Core: time-domain 6-DOF motion reconstruction (digitalmodel #1358).

For each phased wave component *i* the incident phase is propagated from the
forecast's ``phase_reference_location`` to the asset location using the
dispersion relation, then transferred through the asset RAO::

    theta_i(t) = omega_i*t + phi_i - k_i * (d_hat_i . (x_asset - x_ref))
                 + arg H_dof(omega_i, heading_i)
    x_dof(t)   = sum_i a_i * |H_dof(omega_i, heading_i)| * cos(theta_i(t))

The ``-k*Delta x`` term is the point of a *forecast*: a wave phased at a sensing
point must be propagated to where the asset actually is. Translations come out
in metres, rotations in degrees (``DisplacementRAO`` units).
"""

from __future__ import annotations
import math

from typing import Dict, Optional, Sequence, Tuple

import numpy as np

from .models import DOF_NAMES, GRAVITY, MotionForecast, WaveForecast


def _real(value, name: str) -> float:
    """``value`` as a float; refuse booleans, text and non-real types."""
    real = (int, float, np.integer, np.floating)
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    return float(value)


def wavenumber(omega: float, water_depth: Optional[float] = None) -> float:
    """Wavenumber k from the linear dispersion relation.

    Deep water (``water_depth`` is ``None`` or ``+inf``): ``k = omega^2 / g``.
    Finite depth: solve ``omega^2 = g k tanh(k h)`` for k, with
    g = ``GRAVITY`` = 9.80665 m/s^2.

    Accepted input: ``omega`` a finite real number >= 0 (``omega == 0``
    gives 0); ``water_depth`` ``None``, ``+inf`` or a finite real number > 0
    (Python or NumPy integer or float). NaN, zero, negative or ``-inf``
    depths, booleans, text and other types raise ``ValueError`` (#6395).

    The residual ``f(k) = g k tanh(k h) - omega^2`` is strictly increasing in k,
    so this uses **bisection** (guaranteed convergent, unlike the fixed-point map
    ``k <- omega^2/(g tanh(kh))`` which oscillates in shallow water) with a
    relative tolerance, and raises if it fails to converge.
    """
    # #5364: refuse NaN and values with no physical meaning.
    v = _real(omega, "omega")
    if not (math.isfinite(v) and v >= 0):
        raise ValueError(f"omega must be finite and >= 0, got {omega!r}")
    # #6395: a NaN, zero or negative depth is an error, not deep water.
    if water_depth is not None:
        h = _real(water_depth, "water_depth")
        if not h > 0:  # also false for NaN
            raise ValueError(f"water_depth must be > 0 or None, got {water_depth!r}")
        water_depth = None if math.isinf(h) else h
    omega = v
    if omega == 0:
        return 0.0
    k_deep = omega * omega / GRAVITY
    if water_depth is None:
        return k_deep

    def f(k: float) -> float:
        return GRAVITY * k * np.tanh(k * water_depth) - omega * omega

    # bracket: f(0+) < 0; grow hi until f(hi) > 0 (true k >= k_deep for finite h)
    lo, hi = 0.0, max(k_deep, 1.0 / water_depth)
    for _ in range(200):
        if f(hi) > 0:
            break
        hi *= 2.0
    else:  # pragma: no cover - unreachable for physical inputs
        raise RuntimeError(f"could not bracket wavenumber (omega={omega}, h={water_depth})")

    for _ in range(200):
        mid = 0.5 * (lo + hi)
        fm = f(mid)
        if abs(fm) <= 1e-10 * omega * omega or (hi - lo) <= 1e-12 * mid:
            return float(mid)
        if fm > 0:
            hi = mid
        else:
            lo = mid
    raise RuntimeError(
        f"wavenumber bisection did not converge (omega={omega}, h={water_depth})"
    )


def reconstruct_motion(
    forecast: WaveForecast,
    rao,
    *,
    asset_location: Tuple[float, float] = (0.0, 0.0),
    dt: float = 0.2,
    t_grid: Optional[Sequence[float]] = None,
    dofs: Sequence[str] = DOF_NAMES,
) -> MotionForecast:
    """Reconstruct 6-DOF asset motion over the predictable-zone horizon.

    Parameters
    ----------
    forecast:
        Phased incident-wave forecast (with ``phase_reference_location``).
        ``origin_time`` must be finite and ``horizon`` finite and positive,
        with a finite sum. No result can be issued for unknown predictable-zone
        bounds.
    rao:
        Object exposing ``H(dof, omega, heading) -> complex`` (see
        :mod:`.rao_adapter`).
    asset_location:
        (x, y) of the asset (m); the wave phase is propagated here from the
        forecast reference location.
    dt:
        Finite positive time step (s) for the default grid. Unused when
        ``t_grid`` is supplied.
    t_grid:
        Nonempty finite one-dimensional sequence of explicit times (s).
        Single-time evaluation and nonuniform sampling are supported.
        **Fail-closed**: any time outside
        ``[origin_time, origin_time + horizon]`` raises — no extrapolation
        beyond the predictable zone.

    Notes
    -----
    Component headings and the RAO's heading axis must share the *going-to*
    convention (deg from +x). Convert a source RAO's headings at ingest with
    :func:`.conventions.heading_going_to_deg` if it reports "coming-from".
    """
    if not forecast.components:
        raise ValueError("forecast has no wave components")
    t0 = forecast.origin_time
    if not np.isfinite(t0):
        raise ValueError("origin_time must be finite for the predictable zone")
    if not np.isfinite(forecast.horizon) or forecast.horizon <= 0:
        raise ValueError("horizon must be finite and positive for the predictable zone")
    t1 = t0 + forecast.horizon
    if not np.isfinite(t1):
        raise ValueError("origin_time + horizon must be finite for the predictable zone")
    if t_grid is None:
        if not np.isfinite(dt) or dt <= 0:
            raise ValueError("dt must be finite and positive for the default grid")
        n = max(2, int(round(forecast.horizon / dt)) + 1)
        t = np.linspace(t0, t1, n)
    else:
        try:
            t = np.asarray(t_grid, dtype=float)
        except (TypeError, ValueError) as exc:
            raise ValueError("t_grid must be a finite one-dimensional time sequence") from exc
        if t.ndim != 1 or t.size == 0:
            raise ValueError("t_grid must be a nonempty one-dimensional time sequence")
        if not np.all(np.isfinite(t)):
            raise ValueError("t_grid must contain only finite times")
        eps = 1e-9
        if t.min() < t0 - eps or t.max() > t1 + eps:
            raise ValueError(
                f"t_grid [{t.min():.3f}, {t.max():.3f}] exceeds predictable "
                f"zone [{t0:.3f}, {t1:.3f}] (fail-closed; no extrapolation)"
            )

    xr, yr = forecast.phase_reference_location
    xa, ya = asset_location
    dx, dy = xa - xr, ya - yr

    out: Dict[str, np.ndarray] = {d: np.zeros_like(t) for d in _distinct(dofs)}

    for comp in forecast.components:
        k = wavenumber(comp.omega, forecast.water_depth)
        brad = np.deg2rad(comp.heading)
        # projection of the reference->asset offset onto the propagation dir
        proj = np.cos(brad) * dx + np.sin(brad) * dy
        spatial_phase = -k * proj
        wave_phase = comp.omega * t + comp.phase + spatial_phase
        for d in dofs:
            H = rao.H(d, comp.omega, comp.heading)
            mag = abs(H)
            if mag == 0.0:
                continue
            out[d] += comp.amplitude * mag * np.cos(wave_phase + np.angle(H))

    return MotionForecast(
        t=t, dof=out, origin_time=t0, horizon=forecast.horizon,
        metadata={
            "asset_location": (xa, ya),
            "phase_reference_location": (xr, yr),
            "water_depth": forecast.water_depth,
            "n_components": len(forecast.components),
        },
    )


def vertical_motion_at(
    motion: MotionForecast, offset: Tuple[float, float, float]
) -> np.ndarray:
    """Vertical displacement (m) at a rigid-body point ``offset=(rx,ry,rz)``.

    Small-angle rigid-body kinematics referenced to the motion origin::

        z(r, t) = heave - rx*pitch + ry*roll     (angles in rad)

    Used for structure-interface points (crane tip, gangway tip, deployment
    point). ``rz`` is accepted for API symmetry (no vertical lever term).

    Accepted input: ``offset`` is three finite real numbers in m, checked with
    :func:`digitalmodel.common.validate.finite` (booleans, NaN, None, complex,
    timedelta and text are refused). A rotation is read only when its lever
    arm is nonzero (pitch when ``rx != 0``, roll when ``ry != 0``), so a
    forecast reconstructed without a rotation channel that has no leverage
    at this point is still evaluated (#8938).
    """
    from digitalmodel.common.validate import finite

    if isinstance(offset, (str, bytes)) or len(offset) != 3:
        raise ValueError(f"offset must be three numbers (rx, ry, rz), got {offset!r}")
    rx, ry, _rz = offset
    rx, ry, _rz = (finite(f"offset {axis}", value) for axis, value in zip("xyz", (rx, ry, _rz)))
    heave = motion.dof["heave"]
    pitch = np.deg2rad(motion.dof["pitch"]) if rx != 0.0 else 0.0
    roll = np.deg2rad(motion.dof["roll"]) if ry != 0.0 else 0.0
    return heave - rx * pitch + ry * roll


def time_derivative(t: np.ndarray, x: np.ndarray) -> np.ndarray:
    """Differentiate on an increasing grid, using three points where possible."""
    from digitalmodel.common.validate import finite_values

    t = finite_values("time", t)
    if t.ndim != 1 or t.size < 2 or np.any(t[1:] <= t[:-1]):
        raise ValueError("time must contain at least two strictly increasing samples")
    # Preserve NaNs in motion arrays so rolling_decision can issue NO-GO.
    if type(x) is not np.ndarray or x.dtype.kind not in "iuf":
        x = finite_values("series", x)
    if x.shape != t.shape:
        raise ValueError("series must have one value per time sample")
    if t.size == 2:
        return np.gradient(x, t)
    return np.gradient(x, t, edge_order=2)


def _distinct(dofs: Sequence[str]) -> Tuple[str, ...]:
    """DOF names as a tuple; a repeated name is refused (#7107 F25).

    A repeated DOF summed into one output key gave twice the motion.
    """
    names = tuple(dofs)
    if len(set(names)) != len(names):
        raise ValueError(f"dofs must be distinct, got {names}")
    return names
