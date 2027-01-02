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
velocity; the record is linear between samples and v_out is its exact
integral (the trapezoidal sum at the samples). The layers are the elements:
split thick layers so that h is at most about vs/(10*f_max).

Step limit. The record step is split into equal substeps of at most
``max_substep_s``. Leapfrog is stable up to min(h/vs), and 0.5*min(h/vs) is
the largest substep accepted, but that step is not converged once the soil
yields. Near a strain stall the coarse step makes reversals of about 2e-11
strain, and each one starts a new Pyke branch at full stiffness G (PEER
2008/04, section 3.3, reports this hardening after small reversals).
Measured on 30 layers of 1 m (Vs 200 m/s, 1900 kg/m3, on 800 m/s rock), 27
records of 10 s at 5 ms (8 band-limited 0.3-10 Hz and one 1.7 + 4.3 Hz
two-sine, 2 m/s2 peak, each at reference strain 1e-4, 3e-4 and 1e-3),
against min(h/vs)/256, the largest miss in any layer's peak strain and in
surface PGA was 145 % and 7.8 % at min(h/vs)/16, 22 % and 3.8 % at /64,
and 3.9 % and 0.011 % at /128. On the four worst cases /256 was within
0.005 % of /1024. Coarser steps can agree with each other and still be
wrong (/32 and /64 agreed within 0.07 % on one record, both 21 % off), so
one halving is not a convergence check. The default is min(h/vs)/256, at
about 40 microseconds per substep for 30 layers. For another column or
record, rerun at a quarter of the substep and compare peak strains and PGA.
"""

from __future__ import annotations

import math

import numpy as np

from digitalmodel.common.validate import finite_values, positive
from digitalmodel.seismic.site_response import _profile

_MAX_STEPS = 1 << 24
_DEFAULT_SUBSTEP_FRACTION = 1.0 / 256.0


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
        self.span = reference.copy()  # c*g_ref of the current branch, c = 1 before any loading

    def update(self, strain: np.ndarray) -> np.ndarray:
        move = np.sign(strain - self.strain)
        turn = (move != 0.0) & (move != self.direction)
        if turn.any():
            self.rev_strain = np.where(turn, self.strain, self.rev_strain)
            self.rev_stress = np.where(turn, self.stress, self.rev_stress)
            self.direction = np.where(turn, move, self.direction)
            self.span = np.where(self.direction == 0.0, 1.0,
                                 np.abs(self.direction - self.rev_stress / self.strength)) * self.reference
        delta = strain - self.rev_strain
        self.stress = self.rev_stress + self.modulus * delta / (1.0 + np.abs(delta) / self.span)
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
            with at least 2 entries; a scalar is not positive and finite;
            the stress overflows.
        TypeError: A scalar is not a real number (booleans included).
    """
    path = _record("strain", strain)
    state = _Pyke(np.array([positive("shear_modulus_pa", shear_modulus_pa)]),
                  np.array([positive("reference_strain", reference_strain)]))
    with np.errstate(over="ignore", invalid="ignore"):
        stress = np.array([state.update(np.array([g]))[0] for g in path])
    if not np.isfinite(stress).all():
        raise ValueError("stress exceeds floating-point range")
    return stress


def nonlinear_column(
    acceleration_m_s2: object,
    time_step_s: float,
    *,
    thickness_m: object,
    shear_wave_speed_m_s: object,
    density_kg_m3: object,
    reference_strain: object,
    max_substep_s: float | None = None,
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
        max_substep_s: None (default min(h/vs)/256, see the module note) or a
            finite positive substep limit, in s, at most 0.5*min(h/vs).

    Returns:
        Dict with ``surface_acceleration_m_s2`` (samples), ``strain`` and
        ``stress_pa`` (n, samples) at the record times, and ``substeps`` (int).

    Raises:
        ValueError: An input is not finite, not real, not positive or of the
            wrong shape, ``max_substep_s`` exceeds 0.5*min(h/vs), the run
            exceeds 2**24 steps, or the motion overflows.
        TypeError: The time step or ``max_substep_s`` is not a real number
            (booleans included).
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

    with np.errstate(under="ignore"):
        transit = float(np.min(thickness / speed[:-1]))
    if transit == 0.0:
        raise ValueError("min(thickness_m/shear_wave_speed_m_s) underflows to zero")
    if max_substep_s is None:
        limit = transit * _DEFAULT_SUBSTEP_FRACTION
    else:
        limit = positive("max_substep_s", max_substep_s)
        if limit > 0.5 * transit:
            raise ValueError(f"max_substep_s must be at most 0.5*min(h/vs) = {0.5 * transit!r} s, got {limit!r}")
    ratio = step / limit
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
    u, v = np.zeros(layers + 1), np.zeros(layers + 1)
    surface = np.zeros(record.size)
    strain, stress = np.zeros((layers, record.size)), np.zeros((layers, record.size))
    with np.errstate(over="ignore", invalid="ignore"):
        outcrop = np.concatenate(([0.0], np.cumsum(0.5 * step * (record[1:] + record[:-1]))))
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
