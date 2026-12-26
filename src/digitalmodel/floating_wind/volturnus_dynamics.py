"""Small motions about a MoorPy equilibrium. SI units and exp(-i omega t)."""

from dataclasses import dataclass

import numpy as np
from scipy.interpolate import interp1d
from scipy.linalg import eigh
from scipy.optimize import root
from scipy.signal import find_peaks

from digitalmodel.marine_ops.fowt_quasi_static.mooring import (
    forces,
    mooring_system,
    stiffness,
)
from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum
from .volturnus_structure import Frame, _numeric


@dataclass
class System:
    mass: np.ndarray
    stiffness: np.ndarray
    damping: np.ndarray
    mean: np.ndarray


def _scalar(name, value, *, allow_zero=False):
    a = _numeric(name, value)
    if a.ndim or a < 0 or (not allow_zero and a == 0):
        raise ValueError(f"Invalid {name}")
    return float(a)


def _grid(panels):
    grid = _numeric("panel hz", panels["hz"])
    if grid.ndim != 1 or len(grid) < 2 or grid[0] <= 0 or not np.all(np.diff(grid) > 0):
        raise ValueError("Expected increasing positive panel hz")
    return grid


def symmetric(a):
    a = _numeric("matrix", a)
    if a.ndim < 2 or a.shape[-1] != a.shape[-2]:
        raise ValueError("Expected square matrices")
    return a / 2 + a.swapaxes(-1, -2) / 2


def passive(damping):
    """Project reciprocal damping to PSD in coordinates [v, R*omega].

    Use the outer column radius for the rotational velocity scale. Keep
    the original panel matrices for verification and project only for motion.
    """
    scale = np.array([1.0, 1.0, 1.0, 51.75, 51.75, 51.75])
    factors = np.outer(scale, scale)
    damping = symmetric(damping)
    if damping.shape[-2:] != (6, 6):
        raise ValueError("Expected 6 by 6 radiation damping")
    values, vectors = np.linalg.eigh(damping / factors)
    return (
        (vectors * np.maximum(values, 0)[..., None, :]) @ vectors.swapaxes(-1, -2)
    ) * factors


def linearize(basis, frame: Frame, panels, thrust=0.0, flexible=True):
    """Condense static elastic compliance and solve in the head-sea symmetry plane."""
    thrust = _scalar("thrust", thrust, allow_zero=True)
    if not isinstance(flexible, (bool, np.bool_)):
        raise ValueError("flexible must be boolean")
    n = 10 if flexible else 6
    m = frame.mass[:n, :n]
    k = frame.stiffness[:n, :n].copy()
    load = (frame.weight + thrust * frame.thrust)[:n]
    env = basis["environment"]
    load[2] += (
        _scalar("volume", panels["volume"])
        * env["gravity"]["value"]
        * env["water_density"]["value"]
    )
    lines = mooring_system(basis)
    plane = [0, 2, 4]

    def position(x):
        q = np.zeros(n)
        q[plane] = x
        if flexible:
            q[6:] = np.linalg.solve(k[6:, 6:], load[6:] - k[6:, :6] @ q[:6])
        return q

    def imbalance(x):
        q = position(x)
        return ((load - k @ q)[:6] + forces(lines, q[:6]))[plane] / [1e6, 1e6, 1e8]

    solution = root(imbalance, [12 if thrust else 0, 0, 0], options={"eps": 1e-10})
    if not np.all(abs(imbalance(solution.x)) <= 1e-6):
        raise RuntimeError(f"Mooring equilibrium failed: {solution.message}")
    mean = position(solution.x)
    k[:6, :6] += symmetric(stiffness(lines, mean[:6]))
    # Additional linear damping for the hull, 1 percent for fixed-base tower modes.
    ratio = _scalar(
        "additional_damping",
        basis["analysis"]["additional_damping"]["value"],
        allow_zero=True,
    )
    inertia = np.diag(m)[:6] + np.diag(panels["added"][0])
    if not (np.all(inertia > 0) and np.all(np.diag(k)[:6] >= 0)):
        raise ValueError("Invalid inertia or restoring stiffness for critical damping")
    damping = 2 * ratio * np.sqrt(inertia * np.diag(k)[:6])
    if flexible:
        damping = np.r_[damping, 0.02 * frame.fixed_omega]
    return System(m, k, np.diag(damping), mean)


def interpolate(panels, field, hz):
    grid = _grid(panels)
    hz = _numeric("hz", hz)
    if np.any(hz < grid[0]) or np.any(hz > grid[-1]):
        raise ValueError("hz outside panel coverage")
    values = _numeric(field, panels[field], complex_ok=field == "force")
    expected = (len(grid), 6) if field == "force" else (len(grid), 6, 6)
    if values.shape != expected:
        raise ValueError(f"Invalid {field} shape")
    return interp1d(grid, values, axis=0, bounds_error=True)(hz)


def operators(model, panels, hz):
    """Steady-state Cummins solution using the original frequency-domain data."""
    hz = _numeric("hz", hz)
    if hz.ndim != 1:
        raise ValueError("Expected a vector of hz")
    added = interpolate(panels, "added", hz)
    w = 2 * np.pi * hz[:, None, None]
    z = model.stiffness - w * w * model.mass - 1j * w * model.damping
    z[:, :6, :6] -= w * w * symmetric(added)
    z[:, :6, :6] -= (
        1j * w * interp1d(panels["hz"], passive(panels["damping"]), axis=0)(hz)
    )
    f = np.zeros(z.shape[:2], complex)
    f[:, :6] = interpolate(panels, "force", hz)
    return np.linalg.solve(z, f[..., None])[..., 0]


def tower_frequency(model, panels):
    """Undamped first FA root, with frequency-dependent added mass."""
    if len(model.mass) <= 6:
        raise ValueError("Tower frequency requires a flexible model")
    hz = 0.4
    for _ in range(20):
        mass = model.mass.copy()
        mass[:6, :6] += symmetric(interpolate(panels, "added", hz))
        values, vectors = eigh(model.stiffness, mass)
        # Mass-normalized fixed-interface coordinate 6 identifies FA1 participation.
        updated = np.sqrt(values[np.argmax(abs(vectors[6]))]) / (2 * np.pi)
        if abs(updated - hz) < 1.0e-8:
            return updated
        hz = updated
    raise RuntimeError("Tower root did not converge")


def retardation(panels, dt, memory):
    """Cosine transform K(t) = 4 integral B(2 pi f) cos(2 pi f t) df."""
    dt = _scalar("dt", dt)
    memory = _scalar("memory", memory)
    if memory < dt:
        raise ValueError("memory must span at least one dt")
    grid = _grid(panels)
    t = np.arange(round(memory / dt) + 1) * dt
    f = np.linspace(0.0, grid[-1], 2001)
    b = interp1d(
        np.r_[0.0, grid],
        np.concatenate([np.zeros((1, 6, 6)), passive(panels["damping"])]),
        axis=0,
    )(f)
    b[-1] *= 0.5
    kernel = 4 * f[1] * (np.cos(2 * np.pi * np.outer(t, f)) @ b.reshape(len(f), -1))
    # Cosine window at the far end to suppress the memory cutoff transient.
    window = (1 + np.cos(np.pi * np.clip(4 * t / memory - 3, 0, 1))) / 2
    return kernel.reshape(-1, 6, 6) * window[:, None, None]


def decay(model, panels, axis, duration, dt=0.1, memory=120.0):
    """Zero-velocity release. Implicit average-acceleration Newmark and trapezoidal memory."""
    if (
        isinstance(axis, bool)
        or not isinstance(axis, (int, np.integer))
        or not 0 <= axis < len(model.mean)
    ):
        raise ValueError("axis must index one coordinate")
    dt = _scalar("dt", dt)
    duration = _scalar("duration", duration)
    time = np.arange(round(duration / dt) + 1) * dt
    kernel = dt * retardation(panels, dt, memory)
    mass = model.mass.copy()
    mass[:6, :6] += symmetric(panels["added"][-1])
    k, c = model.stiffness, model.damping.copy()
    c[:6, :6] += 0.5 * kernel[0]
    inverse = np.linalg.inv(mass + dt / 2 * c + dt**2 / 4 * k)
    q = np.zeros_like(model.mean)
    q[axis] = 1.0
    v = np.zeros((len(time), len(q)))
    a = np.linalg.solve(mass, -k @ q)
    record = np.ones_like(time)
    kernel[-1] *= 0.5
    for i in range(1, len(time)):
        pred = q + dt * v[i - 1] + dt**2 / 4 * a
        speed = v[i - 1] + dt / 2 * a
        past = v[max(0, i - len(kernel) + 1) : i, :6][::-1]
        rhs = -k @ pred - c @ speed
        rhs[:6] -= np.einsum("tij,tj->i", kernel[1 : len(past) + 1], past)
        a = inverse @ rhs
        v[i] = speed + dt / 2 * a
        q = pred + dt**2 / 4 * a
        record[i] = q[axis]
    peaks = find_peaks(record, prominence=0.02)[0]
    if len(peaks) < 3:
        raise RuntimeError("Too few free-decay cycles")
    left, center, right = record[peaks - 1], record[peaks], record[peaks + 1]
    shift = 0.5 * (left - right) / (left - 2 * center + right)
    return time, record, np.median(np.diff(time[peaks] + dt * shift))


def sea(model, frame, panels, thrust, duration=3600, seed=37):
    """One periodic realization, common phases for the rigid and flexible cases."""
    thrust = _scalar("thrust", thrust, allow_zero=True)
    if (
        not isinstance(duration, (int, np.integer))
        or not 2 <= duration <= np.iinfo(np.intp).max // 4
    ):
        raise ValueError(
            "duration must be whole seconds spanning at least one wave bin"
        )
    if isinstance(seed, bool) or not isinstance(seed, (int, np.integer)) or seed < 0:
        raise ValueError("seed must be a nonnegative integer")
    duration = int(duration)
    # Integer ceil(T/50) and floor(T/2) keep both endpoints of 0.02–0.50 Hz.
    indices = np.arange((duration + 49) // 50, duration // 2 + 1)
    hz = indices / duration
    w = 2 * np.pi * hz
    waves = np.sqrt(2 * spectrum(w, 6.0, 10.0, 3.3) * 2 * np.pi / duration)
    waves = waves * np.exp(2j * np.pi * np.random.default_rng(seed).random(len(w)))
    q = operators(model, panels, hz)
    n = len(model.mass)
    gravity = frame.base_gravity[:n]
    mean = (
        thrust * (frame.thrust[4] - frame.base_z)
        + frame.weight[4]
        + gravity @ model.mean
    )
    # Sum moments of upper-body weight and D'Alembert loads at the tower cut.
    dynamic = q @ gravity + w * w * (q @ frame.base_inertia[:n])
    count = 4 * duration
    coeff = np.zeros(count // 2 + 1, complex)
    coeff[indices] = (waves * dynamic).conj() * count / 2
    return (mean + np.fft.irfft(coeff, n=count)) / 1e6
