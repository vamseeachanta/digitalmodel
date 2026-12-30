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

from digitalmodel.common.validate import in_range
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
    rel_tol = in_range("rel_tol", rel_tol, 0, 1, high_inclusive=False)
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

    ``E = y + h`` with velocity head ``h = q**2/(2*g*y**2)``, so the cubic
    ``x**3 - E*x**2 + h*y**2 = 0`` has the root ``x = y``. Factoring it out
    leaves ``x**2 - h*x - h*y = 0``, whose positive root
    ``x = (h + sqrt(h**2 + 4*h*y))/2`` is the alternate depth. The closed form
    has no subtraction of nearly equal energies, so it stays on the correct
    branch next to the critical depth, where a bracketing solver on ``E``
    cannot separate the two roots.
    """
    positive(q=q, y=y, g=g)
    q, y, g = float(q), float(y), float(g)
    h = q * q / (2.0 * g * y * y)
    return 0.5 * (h + math.sqrt(h * h + 4.0 * h * y))


def sequent_depth(q: float, y: float, g: float = GRAVITY) -> float:
    """Conjugate depth by Belanger, ``y2 = y1/2 * (sqrt(1 + 8*Fr1**2) - 1)`` (m).

    The relation is symmetric: a supercritical depth gives the subcritical
    depth after the jump, and that depth gives the supercritical one back.
    """
    fr = froude_number_rectangular(q, y, g)
    # Rationalised, (sqrt(1 + 8F**2) - 1)/2 = 4F**2/(sqrt(1 + 8F**2) + 1):
    # the subtraction loses every digit when 8F**2 is below machine epsilon.
    f2 = fr * fr
    return 4.0 * float(y) * f2 / (math.sqrt(1.0 + 8.0 * f2) + 1.0)


def jump_head_loss(q: float, y1: float, g: float = GRAVITY, rel_tol: float = 1e-9) -> float:
    """Head lost in a jump from depth ``y1``, ``(y2 - y1)**3 / (4*y1*y2)`` (m).

    Equals ``E(y1) - E(y2)`` with ``y2`` the Belanger sequent depth.

    Inflow that ``flow_regime`` calls critical (Fr1 within ``rel_tol`` of 1,
    such as ``y1 = critical_depth(q)``, where Fr1 rounds to 0.9999999999999998)
    gives the limiting loss of 0 m: the conjugate depths coincide.

    Raises:
        ValueError: If ``y1`` is subcritical; a jump needs supercritical inflow.
    """
    fr1 = froude_number_rectangular(q, y1, g)
    regime = flow_regime(fr1, rel_tol=rel_tol)
    if regime == CRITICAL:
        return 0.0
    if regime == SUBCRITICAL:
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
