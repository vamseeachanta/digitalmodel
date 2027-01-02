# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Nonlinear time-domain response of a layered soil column (#1185).

Each layer is one shear element between two lumped masses; node i is the top
of layer i, node 0 the free surface and node n the base. With
gamma_i = (u_{i+1} - u_i)/h_i, node masses m_0 = rho_0*h_0/2,
m_i = (rho_{i-1}*h_{i-1} + rho_i*h_i)/2 and m_n = rho_{n-1}*h_{n-1}/2:

    m_i*a_i = tau_i - tau_{i-1}                      (tau_{-1} = 0)
    m_n*a_n = -tau_{n-1} + rho_r*vs_r*(v_out - v_n)  (compliant base)

The base dashpot takes the rock-outcrop velocity v_out = 2*v_incident, a
semi-infinite elastic rock as in Joyner (1977), USGS Open-File Report 77-671. Stress follows the hyperbolic
backbone tau = G*g/(1 + |g|/g_ref), strength tau_max = G*g_ref, with the
Pyke (1979, J. Geotech. Eng. Div. 105(GT6), 715-726,
doi:10.1061/AJGEB6.0000820) unload-reload rule: from the last reversal (g_r, tau_r), loading
in direction d = +/-1,

    tau = tau_r + G*(g - g_r)/(1 + |g - g_r|/(c*g_ref)),  c = |d - tau_r/tau_max|,

so every branch tends to d*tau_max and |tau| stays below tau_max. Virgin
loading (g_r = tau_r = 0) is the backbone. There is no small-strain viscous
damping: all damping is hysteretic or radiated into the rock. Time stepping
is central difference (leapfrog), the base dashpot taken at the mid-step
velocity, with the record step split into substeps of at most
0.5*min(h/vs); the record is linear between samples and v_out is its
exact integral (the trapezoidal sum at the samples). The layers are the elements: split thick layers so that
h is at most about vs/(10*f_max).
"""

from __future__ import annotations

import math

import numpy as np

from digitalmodel.common.validate import finite_values, positive
from digitalmodel.seismic.site_response import _profile

_MAX_STEPS = 1 << 24


def _record(name: str, values: object) -> np.ndarray:
    array = finite_values(name, values)
    if array.ndim != 1 or array.size < 2:
        raise ValueError(f"{name} must be 1-D with at least 2 samples, got shape {array.shape}")
    return array


class _Pyke:
    """Vectorised Pyke hyperbolic stress state of one or more elements."""

    def __init__(self, modulus: np.ndarray, reference: np.ndarray):
        self.modulus, self.reference = modulus, reference
        self.strength = modulus * reference
        zeros = np.zeros_like(modulus)
        self.strain, self.stress = zeros.copy(), zeros.copy()
        self.direction, self.rev_strain, self.rev_stress = zeros.copy(), zeros.copy(), zeros.copy()

    def update(self, strain: np.ndarray) -> np.ndarray:
        move = np.sign(strain - self.strain)
        turn = (move != 0.0) & (move != self.direction)
        self.rev_strain = np.where(turn, self.strain, self.rev_strain)
        self.rev_stress = np.where(turn, self.stress, self.rev_stress)
        self.direction = np.where(move != 0.0, move, self.direction)
        scale = np.where(self.direction == 0.0, 1.0,
                         np.abs(self.direction - self.rev_stress / self.strength))
        delta = strain - self.rev_strain
        self.stress = self.rev_stress + self.modulus * delta / (1.0 + np.abs(delta) / (scale * self.reference))
        self.strain = strain.copy()
        return self.stress


def pyke_hyperbolic_stress(strain: object, *, shear_modulus_pa: float, reference_strain: float) -> np.ndarray:
    """Return the stress history of the hyperbolic Pyke rule for a strain path.

    Args:
        strain: 1-D, at least 2 finite shear strains (dimensionless), from rest.
        shear_modulus_pa: Finite positive small-strain modulus Gmax, in Pa.
        reference_strain: Finite positive tau_max/Gmax, dimensionless.

    Returns:
        Float array of the path's length: the shear stress, in Pa.

    Raises:
        ValueError: A strain is not finite or real, or the path is not 1-D
            with at least 2 entries; a scalar is not positive and finite.
        TypeError: A scalar is not a real number (booleans included).
    """
    path = _record("strain", strain)
    state = _Pyke(np.array([positive("shear_modulus_pa", shear_modulus_pa)]),
                  np.array([positive("reference_strain", reference_strain)]))
    return np.array([state.update(np.array([g]))[0] for g in path])


def nonlinear_column(
    acceleration_m_s2: object,
    time_step_s: float,
    *,
    thickness_m: object,
    shear_wave_speed_m_s: object,
    density_kg_m3: object,
    reference_strain: object,
) -> dict:
    """Return the nonlinear surface motion, layer strains and stresses.

    Args:
        acceleration_m_s2: 1-D, at least 2 finite rock-outcrop accelerations,
            in m/s2, starting from rest.
        time_step_s: Finite positive sample interval, in s.
        thickness_m: 1-D, n >= 1 finite positive layer thicknesses, in m.
        shear_wave_speed_m_s, density_kg_m3: 1-D, n+1 finite positive
            small-strain speeds (m/s) and densities (kg/m3), rock last.
        reference_strain: 1-D, n finite positive tau_max/Gmax per layer.

    Returns:
        Dict with ``surface_acceleration_m_s2`` (samples), ``strain`` and
        ``stress_pa`` (n, samples) at the record times, and ``substeps`` (int).

    Raises:
        ValueError: An input is not finite, not real, not positive or of the
            wrong shape, the run exceeds 2**24 steps, or the motion overflows.
        TypeError: The time step is not a real number (booleans included).
    """
    record = _record("acceleration_m_s2", acceleration_m_s2)
    step = positive("time_step_s", time_step_s)
    thickness = finite_values("thickness_m", thickness_m)
    if thickness.ndim != 1 or thickness.size == 0:
        raise ValueError(f"thickness_m must be 1-D with at least one layer, got shape {thickness.shape}")
    layers = thickness.size
    thickness = _profile("thickness_m", thickness, layers)
    speed = _profile("shear_wave_speed_m_s", shear_wave_speed_m_s, layers + 1)
    density = _profile("density_kg_m3", density_kg_m3, layers + 1)
    reference = _profile("reference_strain", reference_strain, layers)

    ratio = step / (0.5 * float(np.min(thickness / speed[:-1])))
    if ratio > _MAX_STEPS:
        raise ValueError(f"run exceeds {_MAX_STEPS} steps")
    substeps = max(1, round(ratio) if math.isclose(ratio, round(ratio), rel_tol=1e-9) else math.ceil(ratio))
    if substeps * (record.size - 1) > _MAX_STEPS:
        raise ValueError(f"run exceeds {_MAX_STEPS} steps")
    dt = step / substeps

    layer_mass = density[:-1] * thickness
    mass = np.append(layer_mass, 0.0) / 2.0 + np.append(0.0, layer_mass) / 2.0
    dashpot = density[-1] * speed[-1]
    soil = _Pyke(density[:-1] * speed[:-1] ** 2, reference)
    outcrop = np.concatenate(([0.0], np.cumsum(0.5 * step * (record[1:] + record[:-1]))))
    u, v = np.zeros(layers + 1), np.zeros(layers + 1)
    surface = np.zeros(record.size)
    strain, stress = np.zeros((layers, record.size)), np.zeros((layers, record.size))
    with np.errstate(over="ignore", invalid="ignore"):
        for k in range(substeps * (record.size - 1) + 1):
            j, part = divmod(k, substeps)
            tau = soil.update(np.diff(u) / thickness)
            if part == 0:
                surface[j], strain[:, j], stress[:, j] = tau[0] / mass[0], soil.strain, tau
            if j == record.size - 1:
                break
            frac = part / substeps
            v_out = outcrop[j] + step * frac * (record[j] + 0.5 * frac * (record[j + 1] - record[j]))
            force = np.append(tau, 0.0) - np.append(0.0, tau)
            v[:-1] += dt * force[:-1] / mass[:-1]
            v[-1] = (v[-1] * (mass[-1] - 0.5 * dashpot * dt) + dt * (force[-1] + dashpot * v_out)) / (
                mass[-1] + 0.5 * dashpot * dt)
            u += dt * v
    if not (np.isfinite(surface).all() and np.isfinite(stress).all() and np.isfinite(strain).all()):
        raise ValueError("motion exceeds floating-point range")
    return {"surface_acceleration_m_s2": surface, "strain": strain, "stress_pa": stress,
            "substeps": substeps}
