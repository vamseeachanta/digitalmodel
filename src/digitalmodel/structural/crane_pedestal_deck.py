"""Crane pedestal deck insert plate check (W2 step 3, #6733).

Shear stress in the deck insert plate along the cut around the pedestal
perimeter, where a thin circular pedestal of diameter ``D`` passes its crane
reactions into a deck insert plate of thickness ``t``: axial force ``N``,
overturning moment ``M``, horizontal shear ``V`` and slewing torque ``T``.
Any consistent units (e.g. N and m). Signs of the loads do not matter;
magnitudes are used.

Thin-walled tube line loads (force per unit length of perimeter; Gere and
Goodno, Mechanics of Materials, 8th ed., 2013; section numbers assumed, not
checked against the book), the ``t -> 0`` limit of the step 1 shell stresses:

* vertical: axial ``N / (pi D)`` plus peak bending ``4 M / (pi D^2)``;
* horizontal: peak transverse shear flow ``2 V / (pi D)`` plus torsion flow
  ``2 T / (pi D^2)``;
* resultant ``q = sqrt(q_vert^2 + q_hor^2)``: the peaks are combined as if
  they act at one point, an upper bound on the line load at any point;
* shear stress ``tau = q / t`` and utilisation ``UC = tau / allowable_shear``.

The deck is assumed to take the whole reaction through the insert plate at the
perimeter cut; brackets, under-deck girders and plate bending are not
modelled. The allowable shear stress is an input: the user takes it from the
governing rule (for example the ABS lifting appliance guide in force for the
crane); this module states no rule value.

Accepted domain: real, finite scalars (Python or NumPy, not boolean); the
pedestal diameter, the insert thickness and the allowable shear stress are
positive; loads are any finite value.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import finite, positive

__all__ = ["DeckInsertResult", "deck_insert_check"]


@dataclass(frozen=True)
class DeckInsertResult:
    vertical_line_load: float
    horizontal_line_load: float
    line_load: float
    shear_stress: float
    utilisation: float


def deck_insert_check(
    pedestal_diameter: float,
    insert_thickness: float,
    axial_force: float,
    bending_moment: float,
    shear_force: float,
    torque: float,
    allowable_shear: float,
) -> DeckInsertResult:
    """Peak perimeter line load, shear stress and utilisation of a deck insert plate."""
    d = positive("pedestal_diameter", pedestal_diameter)
    t = positive("insert_thickness", insert_thickness)
    n = abs(finite("axial_force", axial_force))
    m = abs(finite("bending_moment", bending_moment))
    v = abs(finite("shear_force", shear_force))
    tq = abs(finite("torque", torque))
    allow = positive("allowable_shear", allowable_shear)

    q_vert = n / (math.pi * d) + 4.0 * m / (math.pi * d * d)
    q_hor = 2.0 * v / (math.pi * d) + 2.0 * tq / (math.pi * d * d)
    q = math.hypot(q_vert, q_hor)
    tau = q / t
    return DeckInsertResult(q_vert, q_hor, q, tau, tau / allow)
