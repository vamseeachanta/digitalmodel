"""Lift-wire checks for lowering a subsea structure to depth (issue #2427).

Solver-free screening, SI units throughout:

* spare wire on the drum for a hook depth, ``available - (tip height + hook depth)``;
* wire self-weight hanging from the crane tip, with the submerged length
  reduced by buoyancy, ``g mu (L_air + L_water (1 - rho_water / rho_wire))``;
* heave natural period of the object on the wire,
  ``T0 = 2 pi sqrt((M + A33 + mu L / 3) / k)`` with ``1/k = L/EA + 1/k_crane``.
  One third of the wire mass is Rayleigh's correction for a spring with
  distributed mass (classical vibration theory); the same form is used for deep
  water lowering in DNV-RP-H103 (assumed; clause not checked against the
  licensed text);
* the paid-out length at which ``T0`` equals a given wave period, so that the
  lowering passes through resonance there.

These are screening numbers. They do not replace the solver sweep of #2427.
"""

from __future__ import annotations

import math

from digitalmodel.common.validate import non_negative, positive

STANDARD_GRAVITY = 9.80665  # m/s2

__all__ = [
    "wire_length_margin",
    "wire_self_weight",
    "lowering_natural_period",
    "resonant_wire_length",
]


def wire_length_margin(available_wire_m, tip_height_above_water_m, hook_depth_m):
    """Spare wire (m) after paying out to ``hook_depth_m`` below the water.

    Domain: available wire positive; tip height and hook depth non-negative.
    A negative result means the drum is short by that length.
    """
    available = positive("available_wire_m", available_wire_m)
    tip = non_negative("tip_height_above_water_m", tip_height_above_water_m)
    depth = non_negative("hook_depth_m", hook_depth_m)
    return available - (tip + depth)


def wire_self_weight(mass_per_length_kg_m, length_in_air_m, length_in_water_m,
                     wire_density_kg_m3, water_density_kg_m3):
    """Wire weight (N) carried at the crane tip, submerged length net of buoyancy.

    Domain: mass per length, lengths non-negative; densities positive with the
    wire denser than the water.
    """
    mu = non_negative("mass_per_length_kg_m", mass_per_length_kg_m)
    in_air = non_negative("length_in_air_m", length_in_air_m)
    in_water = non_negative("length_in_water_m", length_in_water_m)
    rho_wire = positive("wire_density_kg_m3", wire_density_kg_m3)
    rho_water = positive("water_density_kg_m3", water_density_kg_m3)
    if rho_wire <= rho_water:
        raise ValueError("wire_density_kg_m3 must exceed water_density_kg_m3")
    return STANDARD_GRAVITY * mu * (in_air + in_water * (1.0 - rho_water / rho_wire))


def _crane_compliance(crane_stiffness_N_m):
    if crane_stiffness_N_m is None:
        return 0.0
    return 1.0 / positive("crane_stiffness_N_m", crane_stiffness_N_m)


def lowering_natural_period(mass_kg, added_mass_kg, axial_stiffness_N, wire_length_m,
                            wire_mass_per_length_kg_m=0.0, crane_stiffness_N_m=None):
    """Heave natural period (s) of the object hanging on ``wire_length_m`` of wire.

    Domain: mass, axial stiffness EA and wire length positive; added mass and
    wire mass per length non-negative; crane stiffness positive, or None for a
    rigid crane.
    """
    mass = positive("mass_kg", mass_kg)
    added = non_negative("added_mass_kg", added_mass_kg)
    ea = positive("axial_stiffness_N", axial_stiffness_N)
    length = positive("wire_length_m", wire_length_m)
    mu = non_negative("wire_mass_per_length_kg_m", wire_mass_per_length_kg_m)
    compliance = length / ea + _crane_compliance(crane_stiffness_N_m)
    return 2.0 * math.pi * math.sqrt((mass + added + mu * length / 3.0) * compliance)


def resonant_wire_length(wave_period_s, mass_kg, added_mass_kg, axial_stiffness_N,
                         wire_mass_per_length_kg_m=0.0, crane_stiffness_N_m=None):
    """Wire length (m) at which the heave natural period equals ``wave_period_s``.

    Solves ``(T/2pi)^2 = (M + A33 + mu L/3)(L/EA + 1/k_crane)`` for ``L > 0``.
    Returns None when the crane spring alone already gives a period at or
    above ``wave_period_s`` (no length reaches it). Domain as for
    :func:`lowering_natural_period`, with the wave period positive.
    """
    target = (positive("wave_period_s", wave_period_s) / (2.0 * math.pi)) ** 2
    mass = positive("mass_kg", mass_kg) + non_negative("added_mass_kg", added_mass_kg)
    ea = positive("axial_stiffness_N", axial_stiffness_N)
    mu = non_negative("wire_mass_per_length_kg_m", wire_mass_per_length_kg_m)
    crane = _crane_compliance(crane_stiffness_N_m)
    a = mu / (3.0 * ea)
    b = mass / ea + mu * crane / 3.0
    c = mass * crane - target
    if c >= 0.0:
        return None
    if a == 0.0:
        return -c / b
    # Stable root of a L^2 + b L + c = 0 with c < 0: the positive one.
    return 2.0 * -c / (b + math.sqrt(b * b - 4.0 * a * c))
