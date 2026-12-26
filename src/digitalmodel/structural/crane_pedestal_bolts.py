"""Crane pedestal flange bolt group check (W2 step 2, #6733).

Forces in the most loaded bolt of a ring of ``n`` equal bolts, equally spaced
on a bolt circle of diameter ``Db``, under the crane reactions at the flange:
axial force ``N`` (uplift positive, compression negative), overturning moment
``M``, horizontal shear ``V`` and slewing torque ``T``. Any consistent units
(e.g. N and m). The signs of ``M``, ``V`` and ``T`` do not matter.

Elastic bolt group method with a rigid flange: each bolt force is proportional
to its distance from the bolt group centroid (Budynas and Nisbett, Shigley's
Mechanical Engineering Design, 10th ed., 2015; section numbers assumed, not
checked against the book). For ``n >= 3`` equally spaced bolts
``sum(y_i^2) = n Db^2 / 8`` and ``sum(r_i^2) = n Db^2 / 4``, so:

* bolt tension ``Ft = max(4 |M| / (n Db) + N / n, 0)``;
* bolt shear ``Fv = |V| / n + 2 |T| / (n Db)``: the direct and torsional shares
  are added as if they align at one bolt, an upper bound on the vector sum;
* utilisations ``Ft / tension_capacity`` and ``Fv / shear_capacity`` and the
  elliptical interaction ``(Ft / Ft_cap)^2 + (Fv / Fv_cap)^2``.

Flange contact (a compression neutral axis offset from the centroid), prying
and preload are not modelled. The bolt capacities are inputs: the user takes
them from the governing rule (for example the ABS lifting appliance guide in
force for the crane); this module states no rule value.

Accepted domain: real, finite scalars (Python or NumPy, not boolean); the bolt
circle diameter and the capacities are positive; the bolt count is a whole
number of at least 3; loads are any finite value.
"""

from __future__ import annotations

from dataclasses import dataclass

from digitalmodel.common.validate import finite, positive

__all__ = ["BoltGroupResult", "bolt_group_check"]


@dataclass(frozen=True)
class BoltGroupResult:
    bolt_tension: float
    bolt_shear: float
    tension_utilisation: float
    shear_utilisation: float
    interaction: float


def bolt_group_check(
    bolt_circle_diameter: float,
    bolt_count: int,
    axial_force: float,
    bending_moment: float,
    shear_force: float,
    torque: float,
    tension_capacity: float,
    shear_capacity: float,
) -> BoltGroupResult:
    """Most loaded bolt forces and utilisations of a pedestal flange bolt ring."""
    db = positive("bolt_circle_diameter", bolt_circle_diameter)
    n = positive("bolt_count", bolt_count)
    if n != int(n) or n < 3:
        raise ValueError(f"bolt_count must be a whole number of at least 3, got {bolt_count!r}")
    axial = finite("axial_force", axial_force)
    m = abs(finite("bending_moment", bending_moment))
    v = abs(finite("shear_force", shear_force))
    tq = abs(finite("torque", torque))
    ft_cap = positive("tension_capacity", tension_capacity)
    fv_cap = positive("shear_capacity", shear_capacity)

    ft = max(4.0 * m / (n * db) + axial / n, 0.0)
    fv = v / n + 2.0 * tq / (n * db)
    tu = ft / ft_cap
    su = fv / fv_cap
    return BoltGroupResult(ft, fv, tu, su, tu * tu + su * su)
