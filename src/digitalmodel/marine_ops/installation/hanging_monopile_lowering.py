# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Time-domain lowering of a monopile from a jack-up in one irregular sea.

The mass, damping, stiffness and wave load of the frequency-domain model change with
the tip depth as the pile goes down. The run shows how the response builds up while a
natural period passes through the wave band, and how long it stays there.

Simplifications: the model stays linear, the gripper has no gap, a soil spring starts
without force at the pile's static position, and the momentum of water newly trapped
in the pile is left out.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

import numpy as np

from digitalmodel.marine_ops.installation.hanging_monopile import (
    System,
    damping_matrix,
    gripper_vector,
    jonswap,
    mass_matrix,
    natural_modes,
    position,
    stiffness_matrix,
    wave_field,
    wave_load,
)


@dataclass(frozen=True)
class Lowering:
    """Time histories of one lowering, with one column for each seed."""

    time_s: np.ndarray
    tip_depth_m: np.ndarray
    elevation_m: np.ndarray
    motion: np.ndarray
    gripper_force_N: np.ndarray
    coupled_periods_s: np.ndarray


def lowering_profile(stages: Sequence[dict], step_s: float) -> tuple[np.ndarray, np.ndarray]:
    """Time and tip depth for stages of ``{from_m, to_m, speed_m_s}`` joined end to end.

    A stage with equal ends needs ``hold_s`` and no speed.
    """
    if not stages:
        raise ValueError("a lowering needs at least one stage")
    if not math.isfinite(step_s) or step_s <= 0.0:
        raise ValueError("time step must be positive")
    times, depths = [0.0], [float(stages[0]["from_m"])]
    for stage in stages:
        start, end = float(stage["from_m"]), float(stage["to_m"])
        if abs(start - depths[-1]) > 1e-9:
            raise ValueError("each lowering stage must start where the last one ended")
        if end < start:
            raise ValueError("a lowering stage cannot raise the pile")
        duration = float(stage["hold_s"]) if end == start else (end - start) / float(stage["speed_m_s"])
        if not math.isfinite(duration) or duration <= 0.0:
            raise ValueError("a lowering stage needs a positive speed or hold time")
        times.append(times[-1] + duration)
        depths.append(end)
    time = np.arange(0.0, times[-1] + step_s / 2.0, step_s)
    return time, np.interp(time, times, depths)


def _wave_components(omega: np.ndarray, spectrum: np.ndarray, rng: np.random.Generator) -> np.ndarray:
    """Complex amplitudes with the variance of the spectrum and random phase."""
    width = np.gradient(omega)
    return np.sqrt(2.0 * spectrum * width) * np.exp(1j * rng.uniform(0.0, 2.0 * math.pi, omega.size))


def simulate(system: System, time_s: np.ndarray, tip_depth_m: np.ndarray, *, hs_m: float, tp_s: float,
             gamma: float = 3.3, seeds: Sequence[int] = (1,), components: int = 300,
             grid_m: float = 0.5) -> Lowering:
    """Integrate the equations of motion with the Newmark average-acceleration method.

    System matrices and wave loads are computed every ``grid_m`` of tip depth, and every
    0.05 m in the first 2 m of soil, then interpolated. Component frequencies are spaced at random so that
    the sea does not repeat. All seeds use the same frequencies and differ in phase.
    """
    time, depth = np.asarray(time_s, dtype=float), np.asarray(tip_depth_m, dtype=float)
    if time.shape != depth.shape or time.ndim != 1 or time.size < 2:
        raise ValueError("time and tip depth must be matching series")
    step = float(time[1] - time[0])
    if step <= 0.0 or not np.allclose(np.diff(time), step):
        raise ValueError("time steps must be equal and positive")

    if not len(seeds):
        raise ValueError("at least one seed is needed")
    if not math.isfinite(tp_s) or tp_s <= 0:
        raise ValueError("tp_s must be finite and positive")
    peak = 2.0 * math.pi / tp_s
    edges = np.linspace(0.45 * peak, 4.0 * peak, components + 1)
    omega = edges[:-1] + np.random.default_rng(0).uniform(0.0, 1.0, components) * np.diff(edges)
    spectrum = jonswap(omega, hs_m, tp_s, gamma)
    amplitude = np.stack([_wave_components(omega, spectrum, np.random.default_rng(seed)) for seed in seeds], axis=1)
    waves = wave_field(system, omega)

    low, high = float(depth.min()), float(depth.max())
    grid = set(np.linspace(low, high, max(2, math.ceil((high - low) / grid_m) + 1)))
    # The first metres of soil change the periods quickly, so the grid is finer there.
    seabed = system.site.water_depth_m
    grid.update(value for value in seabed + np.linspace(0.0, 2.0, 41) if low < value < high)
    nodes = np.array(sorted(grid))
    places = [position(system, value) for value in nodes]
    mass = np.array([mass_matrix(system, place) for place in places])
    stiffness = np.array([stiffness_matrix(system, place) for place in places])
    damping = np.array([damping_matrix(system, place) for place in places])
    # Node, frequency, freedom x seed: one matrix product then gives every load history.
    load = np.array([wave_load(system, place, waves) for place in places])
    load = (load[:, :, :, None] * amplitude[None, :, None, :]).reshape(nodes.size, components, -1)
    closing = np.array([gripper_vector(system, place) for place in places])
    # Periods vary sharply on soil entry. Solve once per requested depth,
    # including repeated samples of a stationary hold.
    levels, indices = np.unique(depth, return_inverse=True)
    periods = np.array([natural_modes(system, value).coupled_s for value in levels])[indices]

    left = np.clip(np.searchsorted(nodes, depth, side="right") - 1, 0, max(0, nodes.size - 2))
    right_node = np.minimum(left + 1, nodes.size - 1)
    part = (depth - nodes[left]) / (nodes[right_node] - nodes[left]) if nodes.size > 1 else np.zeros_like(depth)

    def blend(values: np.ndarray, index: slice = slice(None)) -> np.ndarray:
        ratio = part[index].reshape(-1, *([1] * (values.ndim - 1)))
        return (1.0 - ratio) * values[left[index]] + ratio * values[right_node[index]]

    count = len(seeds)
    force = np.empty((time.size, 3 * count))
    elevation = np.empty((time.size, count))
    for start in range(0, time.size, 2000):
        chunk = slice(start, start + 2000)
        wave = np.exp(1j * np.outer(time[chunk], omega))
        elevation[chunk] = (wave @ amplitude).real
        rows = left[chunk]
        for node in np.unique(rows):
            here = np.flatnonzero(rows == node)
            ratio = part[chunk][here][:, None]
            force[start + here] = ((1.0 - ratio) * (wave[here] @ load[node]).real
                                   + ratio * (wave[here] @ load[min(node + 1, nodes.size - 1)]).real)

    force = force.reshape(time.size, 3, count)

    m, c, k = blend(mass), blend(damping), blend(stiffness)
    effective = np.linalg.inv(k + 2.0 / step * c + 4.0 / step**2 * m)
    motion = np.zeros((time.size, 3, count))
    velocity = np.zeros((3, count))
    acceleration = np.linalg.solve(m[0], force[0])
    for i in range(1, time.size):
        last = motion[i - 1]
        right = (force[i] + m[i] @ (4.0 / step**2 * last + 4.0 / step * velocity + acceleration)
                 + c[i] @ (2.0 / step * last + velocity))
        motion[i] = effective[i] @ right
        change = motion[i] - last
        new_velocity = 2.0 / step * change - velocity
        acceleration = 4.0 / step**2 * change - 4.0 / step * velocity - acceleration
        velocity = new_velocity
    gripper = system.crane.gripper_stiffness_N_m * np.einsum("ijk,ij->ik", motion, blend(closing))
    return Lowering(time, depth, elevation, motion, gripper, periods)


def time_near_resonance(run: Lowering, tp_s: float, band: float) -> dict[str, float]:
    """Seconds that each coupled period stays within ``band`` of the peak wave period."""
    if not 0.0 < band < 1.0:
        raise ValueError("band must be between zero and one")
    if not math.isfinite(tp_s) or tp_s <= 0:
        raise ValueError("tp_s must be finite and positive")
    # Each sample represents the following interval. The last has no duration.
    intervals = np.diff(run.time_s)
    near = np.abs(run.coupled_periods_s[:-1] / tp_s - 1.0) <= band
    result = {f"mode_{i + 1}_s": float(intervals[near[:, i]].sum()) for i in range(near.shape[1])}
    result["any_mode_s"] = float(intervals[near.any(axis=1)].sum())
    return result
