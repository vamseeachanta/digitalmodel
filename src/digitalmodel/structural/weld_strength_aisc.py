"""Weld group shear flow by the elastic method, with AISC 360-10 ASD strengths.

Welds are treated as lines (unit throat), so section properties are per unit
throat (length**3 for inertia) and loads become shear flow (force per unit
length). The elastic (vector) method of the AISC Steel Construction Manual,
14th ed., Part 8, is used:

* direct shear flow from a force component ``F``: ``r_p = F / L_total``
  (Manual Eq. 8-6);
* shear flow from a moment ``M`` at a weld point a distance ``c`` from the
  axis: ``r_m = M c / I`` with ``I`` the line inertia about that axis, or the
  polar moment ``I_p = I_x + I_y`` for torsion (Manual Eqs. 8-9b, 8-10b);
* the components in each direction are summed and combined as a vector,
  ``r = sqrt((r_px + r_mx)**2 + (r_py + r_my)**2 + (r_pz + r_mz)**2)``
  (Manual Eq. 8-11b extended to three components).

Available strength per unit length, ASD (AISC 360-10, Section J2.4):

* weld metal ``0.6 F_EXX t_e / Omega`` (Eq. J2-3 with Table J2.5,
  ``Omega = 2.00``);
* base metal ``F_nBM t / Omega`` (Eq. J2-2), with ``F_nBM`` and ``Omega``
  supplied by the user from the applicable limit state (Section J4).

Flare-bevel-groove welds (AISC 360-10 Table J2.2): the effective throat is a
fraction of the bend or bar radius ``R`` that depends on the welding process,
``5/16 R`` for SMAW and self-shielded FCAW and ``5/8 R`` for GMAW and
gas-shielded FCAW, for a weld filled level with the round surface. The table
gives no groove throat when ``R`` is under 3/8 in. (10 mm); there only a
reinforcing fillet over the filled joint counts. Pass ``unit`` to apply that
limit.

Any consistent units may be used.
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Set
from dataclasses import dataclass
from typing import Iterable, Sequence

from digitalmodel.common._screening import (
    require_finite,
    require_non_negative,
    require_positive,
)

ASD_OMEGA_WELD = 2.0
FLARE_BEVEL_SMAW_COEFFICIENT = 5.0 / 16.0
FLARE_BEVEL_COEFFICIENTS = {
    "SMAW": 5.0 / 16.0,
    "FCAW-S": 5.0 / 16.0,
    "GMAW": 5.0 / 8.0,
    "FCAW-G": 5.0 / 8.0,
}
FLARE_BEVEL_MIN_RADIUS = {"in": 0.375, "mm": 10.0}


def flare_bevel_groove_throat(radius: float, process: str = "SMAW", *,
                              coefficient: float | None = None,
                              unit: str | None = None) -> float:
    """Effective throat ``k * R`` of a flare-bevel-groove weld (AISC 360-10 Table J2.2).

    ``k`` is 5/16 for ``"SMAW"`` and ``"FCAW-S"`` and 5/8 for ``"GMAW"`` and
    ``"FCAW-G"``; pass ``coefficient`` to override it for another process.
    With ``unit`` set to ``"in"`` or ``"mm"``, a radius under 3/8 in. (10 mm)
    raises ``ValueError``, because the table credits no groove throat there.
    """
    if coefficient is None:
        try:
            coefficient = FLARE_BEVEL_COEFFICIENTS[process.upper()]
        except (AttributeError, KeyError):
            raise ValueError(
                f"process must be one of {sorted(FLARE_BEVEL_COEFFICIENTS)} or give coefficient"
            ) from None
    radius = require_positive("radius", radius)
    coefficient = require_positive("coefficient", coefficient)
    if unit is not None:
        if not isinstance(unit, str) or unit not in FLARE_BEVEL_MIN_RADIUS:
            raise ValueError("unit must be 'in' or 'mm'")
        if radius < FLARE_BEVEL_MIN_RADIUS[unit]:
            raise ValueError("radius below 3/8 in. (10 mm): only a reinforcing fillet weld counts")
    return coefficient * radius


def _asd_factor(omega: float) -> float:
    omega = require_finite("omega", omega)
    if omega < 1.0:
        raise ValueError("omega must be at least 1 to keep allowable strength within nominal strength")
    return omega


def weld_metal_allowable_shear_flow(fexx: float, throat: float, omega: float = ASD_OMEGA_WELD) -> float:
    """ASD weld-metal shear strength per unit length, ``0.6 F_EXX t_e / Omega``."""
    fexx = require_positive("fexx", fexx)
    throat = require_positive("throat", throat)
    omega = _asd_factor(omega)
    return 0.6 * fexx * throat / omega


def base_metal_allowable_shear_flow(nominal_stress: float, thickness: float, omega: float) -> float:
    """ASD base-metal strength per unit length, ``F_nBM t / Omega`` (Eq. J2-2)."""
    nominal_stress = require_positive("nominal_stress", nominal_stress)
    thickness = require_positive("thickness", thickness)
    omega = _asd_factor(omega)
    return nominal_stress * thickness / omega


@dataclass(frozen=True)
class LineSegments:
    """``count`` identical straight weld lines of ``length``.

    ``offset`` is the distance from the axis considered to the mid-point of
    each line. ``across`` is True when the lines run perpendicular to that
    axis (they then add their own ``L**3/12``); lines parallel to the axis
    add only ``L * offset**2`` (thin-line idealisation).
    """

    length: float
    count: int = 1
    offset: float = 0.0
    across: bool = False

    def __post_init__(self) -> None:
        count = require_positive("count", self.count)
        if not count.is_integer():
            raise ValueError("count must be a whole number")
        if not isinstance(self.across, bool):
            raise ValueError("across must be a boolean")
        object.__setattr__(self, "length", require_positive("length", self.length))
        object.__setattr__(self, "offset", require_finite("offset", self.offset))
        object.__setattr__(self, "count", int(count))


def _segments(parts: Iterable[LineSegments]) -> tuple[LineSegments, ...]:
    try:
        segments = tuple(parts)
    except TypeError as exc:
        raise ValueError("parts must be an iterable of LineSegments") from exc
    if not segments or not all(isinstance(p, LineSegments) for p in segments):
        raise ValueError("parts must contain one or more LineSegments")
    return segments


def line_group_length(parts: Iterable[LineSegments]) -> float:
    """Total weld length ``sum(count * length)``."""
    return sum(p.count * p.length for p in _segments(parts))


def line_group_inertia(parts: Iterable[LineSegments]) -> float:
    """Line moment of inertia about an axis (length**3 per unit throat)."""
    total = 0.0
    for p in _segments(parts):
        own = p.length**3 / 12.0 if p.across else 0.0
        total += p.count * (own + p.length * p.offset**2)
    return total


def direct_shear_flow(force: float, total_length: float) -> float:
    """Direct shear flow ``F / L_total``."""
    total_length = require_positive("total_length", total_length)
    force = require_finite("force", force)
    return force / total_length


def moment_shear_flow(moment: float, distance: float, inertia: float) -> float:
    """Shear flow ``M c / I`` from a moment at distance ``c`` from its axis."""
    inertia = require_positive("inertia", inertia)
    moment = require_finite("moment", moment)
    distance = require_finite("distance", distance)
    return moment * distance / inertia


def resultant_shear_flow(direct: Sequence[float], moment: Sequence[float]) -> float:
    """Vector sum of direct and moment shear-flow components (x, y, z)."""
    try:
        if any(isinstance(v, (Mapping, Set, str, bytes, bytearray)) for v in (direct, moment)):
            raise ValueError("direct and moment must be ordered numeric sequences")
        if not 1 <= len(direct) <= 3 or len(direct) != len(moment):
            raise ValueError("direct and moment must have the same one to three components")
    except TypeError as exc:
        raise ValueError("direct and moment must be sequences") from exc
    return math.hypot(*(
        require_finite("direct", a) + require_finite("moment", b)
        for a, b in zip(direct, moment)
    ))


def utilization(demand: float, capacity: float) -> float:
    """Demand divided by available strength."""
    capacity = require_positive("capacity", capacity)
    demand = require_non_negative("demand", demand)
    return demand / capacity
