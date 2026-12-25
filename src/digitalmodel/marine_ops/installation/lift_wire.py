"""Lift-wire checks for lowering a subsea structure to depth (issue #2427).

Solver-free screening, SI units throughout:

* spare wire on the drum for a hook depth, ``available - (tip height + hook depth)``;
* wire self-weight hanging from the crane tip, with the submerged length
  reduced by buoyancy, ``g mu (L_air + L_water (1 - rho_water / rho_wire))``;
* heave natural period of the object on the wire,
  ``T0 = 2 pi sqrt((M + A33 + theta mu L) / k)`` with ``1/k = L/EA + 1/k_crane``
  (DNV-RP-H103, April 2011, 5.3.5.1). The wire mass factor is
  ``theta = (1/3 + eps + eps^2) / (1 + eps)^2`` with ``eps = EA / (L k_crane)``
  (5.3.5.2 with no sling spring); Rayleigh's energy method gives the same
  factor, ``(1 + f + f^2)/3`` with ``f = eps/(1 + eps)`` the share of the
  object's motion seen at the wire top. ``theta = 1/3`` only for a rigid crane
  tip; it tends to 1 as the crane spring becomes the soft one (5.3.5.3).
  The crane spring sits at the crane tip, above the wire. A sling spring at the
  object is not modelled and is not to be folded into ``crane_stiffness_N_m``:
  it would push ``theta`` towards 0, not towards 1;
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


def _wire_mass_factor(wire_compliance, crane_compliance):
    """DNV-RP-H103 5.3.5.2 factor theta for a spring at the crane tip only.

    Written with the top-motion share ``f = c_crane / (c_crane + L/EA)`` in [0, 1],
    so that a very soft crane cannot overflow ``eps = EA / (L k_crane)``.
    """
    f = crane_compliance / (wire_compliance + crane_compliance)
    return (1.0 + f + f * f) / 3.0


def lowering_natural_period(mass_kg, added_mass_kg, axial_stiffness_N, wire_length_m,
                            wire_mass_per_length_kg_m=0.0, crane_stiffness_N_m=None):
    """Heave natural period (s) of the object hanging on ``wire_length_m`` of wire.

    Domain: mass, axial stiffness EA and wire length positive; added mass and
    wire mass per length non-negative; crane stiffness positive, or None for a
    rigid crane. The crane spring sits at the crane tip (see the module notes).
    """
    mass = positive("mass_kg", mass_kg)
    added = non_negative("added_mass_kg", added_mass_kg)
    ea = positive("axial_stiffness_N", axial_stiffness_N)
    length = positive("wire_length_m", wire_length_m)
    mu = non_negative("wire_mass_per_length_kg_m", wire_mass_per_length_kg_m)
    crane = _crane_compliance(crane_stiffness_N_m)
    wire = length / ea
    theta = _wire_mass_factor(wire, crane)
    return 2.0 * math.pi * math.sqrt((mass + added + theta * mu * length) * (wire + crane))


def resonant_wire_length(wave_period_s, mass_kg, added_mass_kg, axial_stiffness_N,
                         wire_mass_per_length_kg_m=0.0, crane_stiffness_N_m=None):
    """Wire length (m) at which the heave natural period equals ``wave_period_s``.

    Solves ``(T/2pi)^2 = (M + A33 + theta mu L)(L/EA + 1/k_crane)`` for ``L > 0``,
    with ``theta`` as in :func:`lowering_natural_period`. With ``u = EA/k_crane``
    and ``s = L + u`` this is the cubic ``mu s^3 + 3M s^2 - 3 tau EA s - mu u^3 = 0``
    (``tau = (T/2pi)^2``, M including A33), whose left side increases for
    ``s > u``; in ``L`` it is convex and increasing past its one positive root.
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
    c = mass * crane - target
    if c >= 0.0:
        return None
    massless = -c / (mass / ea)
    if a == 0.0:
        return massless
    if crane == 0.0:
        # Rigid crane: theta = 1/3 and the equation is the quadratic a L^2 + b L + c = 0
        # with b = M/EA and c < 0. Stable form of its positive root.
        b = mass / ea
        return 2.0 * -c / (b + math.sqrt(b * b - 4.0 * a * c))
    # Crane spring: the cubic in L, divided by 3 EA,
    #   p(L) = a L^3 + (M/EA + mu c_k) L^2 + (2 M c_k + mu u c_k - tau) L + u c,
    # with c_k the crane compliance and u = EA c_k. p(0) = u c < 0 and p'' > 0 for
    # L > 0, so Newton's method from any point right of the root falls monotonically
    # onto it. Wire mass only lengthens the period, so the massless root is such a point.
    u = ea * crane
    c2 = mass / ea + mu * crane
    c1 = 2.0 * mass * crane + mu * u * crane - target
    c0 = u * c
    length = massless
    for _ in range(200):
        p = ((a * length + c2) * length + c1) * length + c0
        slope = (3.0 * a * length + 2.0 * c2) * length + c1
        if p <= 0.0 or slope <= 0.0:
            break
        step = p / slope
        if not length - step < length:
            break
        length -= step
    return length
