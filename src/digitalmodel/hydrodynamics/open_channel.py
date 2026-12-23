"""Open-channel closed forms (#6304).

Froude number and flow regime, specific energy, critical depth, alternate
and sequent (Belanger) depths with the head loss of a hydraulic jump, and
Froude similarity ratios. Rectangular-channel forms take the discharge per
unit width ``q`` (m^2/s) and the depth ``y`` (m). SI units throughout.

Every depth, discharge and scale must be finite and > 0: a zero discharge
has no flow regime, and a zero depth has no Froude number. NumPy number
types are accepted; results are Python floats.

The Belanger sequent depth follows from continuity and the momentum balance
for a horizontal, frictionless rectangular channel with hydrostatic pressure
at both sections. ``solvers.openfoam.validation.free_surface_closed_form``
(#5619) checks its solved hydraulic jump against the same equation; the
tests check that both modules agree.
"""

from __future__ import annotations

import math

from scipy.optimize import brentq

from digitalmodel.naval_architecture._checks import finite, positive

GRAVITY = 9.81  # m/s^2, the value the OpenFOAM free-surface references use

SUBCRITICAL = "subcritical"
CRITICAL = "critical"
SUPERCRITICAL = "supercritical"


def froude_number(velocity: float, hydraulic_depth: float, g: float = GRAVITY) -> float:
    """Froude number ``Fr = V / sqrt(g*D)``.

    Args:
        velocity: Mean velocity (m/s); signed, its magnitude is used.
        hydraulic_depth: ``D = A/T``, flow area over top width (m, > 0).
            For a rectangular channel ``D`` is the flow depth.
    """
    finite(velocity=velocity)
    positive(hydraulic_depth=hydraulic_depth, g=g)
    return abs(float(velocity)) / math.sqrt(float(g) * float(hydraulic_depth))


def froude_number_rectangular(q: float, y: float, g: float = GRAVITY) -> float:
    """Froude number ``q / sqrt(g*y**3)`` of a rectangular-channel section."""
    positive(q=q, y=y, g=g)
    return float(q) / math.sqrt(float(g) * float(y) ** 3)


def depth_for_froude(q: float, froude: float, g: float = GRAVITY) -> float:
    """Depth (m) at which discharge ``q`` flows at Froude number ``froude``."""
    positive(q=q, froude=froude, g=g)
    return (float(q) ** 2 / (float(g) * float(froude) ** 2)) ** (1.0 / 3.0)


def flow_regime(froude: float, rel_tol: float = 1e-9) -> str:
    """``"subcritical"`` (Fr < 1), ``"critical"`` (Fr = 1) or ``"supercritical"``.

    Fr within ``rel_tol`` of 1 counts as critical.
    """
    positive(froude=froude)
    fr = float(froude)
    if math.isclose(fr, 1.0, rel_tol=rel_tol):
        return CRITICAL
    return SUBCRITICAL if fr < 1.0 else SUPERCRITICAL


def specific_energy(q: float, y: float, g: float = GRAVITY) -> float:
    """Specific energy ``E = y + q**2 / (2*g*y**2)`` (m), rectangular channel."""
    positive(q=q, y=y, g=g)
    q, y = float(q), float(y)
    return y + q * q / (2.0 * float(g) * y * y)


def critical_depth(q: float, g: float = GRAVITY) -> float:
    """Critical depth ``y_c = (q**2/g)**(1/3)`` (m), where E is least and Fr = 1."""
    positive(q=q, g=g)
    return (float(q) ** 2 / float(g)) ** (1.0 / 3.0)


def alternate_depth(q: float, y: float, g: float = GRAVITY) -> float:
    """Depth (m) on the other branch of the specific-energy curve, same ``E``.

    A supercritical depth gives the subcritical alternate depth and the
    reverse; the critical depth is its own alternate.
    """
    energy = specific_energy(q, y, g)
    q, y, g = float(q), float(y), float(g)
    yc = critical_depth(q, g)
    if math.isclose(y, yc, rel_tol=1e-12):
        return yc

    def residual(depth: float) -> float:
        return specific_energy(q, depth, g) - energy

    if y < yc:
        # E(yc) < E and E(E) > E, so the subcritical root lies in (yc, E).
        lo, hi = yc, energy
    else:
        # At y = q/sqrt(2 g E) the velocity head alone equals E.
        lo, hi = q / math.sqrt(2.0 * g * energy), yc
    return float(brentq(residual, lo, hi, xtol=1e-14, rtol=1e-14))


def sequent_depth(q: float, y: float, g: float = GRAVITY) -> float:
    """Conjugate depth by Belanger, ``y2 = y1/2 * (sqrt(1 + 8*Fr1**2) - 1)`` (m).

    The relation is symmetric: a supercritical depth gives the subcritical
    depth after the jump, and that depth gives the supercritical one back.
    """
    fr = froude_number_rectangular(q, y, g)
    return 0.5 * float(y) * (math.sqrt(1.0 + 8.0 * fr * fr) - 1.0)


def jump_head_loss(q: float, y1: float, g: float = GRAVITY) -> float:
    """Head lost in a jump from depth ``y1``, ``(y2 - y1)**3 / (4*y1*y2)`` (m).

    Equals ``E(y1) - E(y2)`` with ``y2`` the Belanger sequent depth.

    Raises:
        ValueError: If ``y1`` is subcritical; a jump needs supercritical inflow.
    """
    fr1 = froude_number_rectangular(q, y1, g)
    if fr1 < 1.0:
        raise ValueError(f"a hydraulic jump needs supercritical inflow (Fr1 >= 1), got Fr1 = {fr1}")
    y1 = float(y1)
    y2 = sequent_depth(q, y1, g)
    return (y2 - y1) ** 3 / (4.0 * y1 * y2)


def froude_similarity_ratios(scale: float) -> dict:
    """Prototype-to-model ratios under Froude similarity at length scale ``scale``.

    For a 1:55 model ``scale = 55``. Ratios: length lambda, velocity and time
    lambda**0.5, discharge lambda**2.5, force lambda**3 (same fluid density in
    model and prototype). The velocity ratio equals the one used by
    ``naval_architecture.resistance.froude_speed_scaling``.

    Froude similarity scales gravity, not viscosity or surface tension. The
    Reynolds and Weber numbers of the model are far smaller than the
    prototype's, so small models of aerated flows (spillways, jumps, plunging
    jets) entrain less air than the prototype.
    """
    positive(scale=scale)
    lam = float(scale)
    root = math.sqrt(lam)
    return {
        "length": lam,
        "velocity": root,
        "time": root,
        "discharge": lam ** 2.5,
        "force": lam ** 3,
    }
