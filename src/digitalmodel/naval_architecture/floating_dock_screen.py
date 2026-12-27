"""Screen dock-plus-ship transverse stability through a floating-dock lift (#5868).

The dock is a box pontoon with two box wing walls; the docked ship's lower body is
a box of the parallel midbody sitting on keel blocks. Each stage is one dock draft
with the ship on the blocks. The screen returns the ballast that floats the system
at that draft, the block reaction, and the fluid metacentric height of the
combined rigid body, GM = KB + BM - KG - FSM / displacement.

Geometry is closed form: displaced volume, centre of buoyancy and the waterplane
second moment of each box come from the box dimensions alone, so every value has a
`closed-form` comparator. The waterplane changes as the waterline falls: ship and
wing walls, then wing walls only once the ship's keel emerges, then the full
pontoon once the pontoon deck emerges. The wing-walls-only band is where the dock
has the least waterplane and carries the ship's weight highest.

Units: metres, tonnes (mass), tonne-metres. Heights are above the dock bottom
unless named otherwise; the ship KG is above the ship's keel.

Not covered, and not established by a pass here: trim and longitudinal lift,
keel-block loads along the ship, dock longitudinal bending, ship hull form outside
the parallel midbody, wind heel, and any acceptance criterion. The minimum-GM
value is a screening quantity; the governing GM limit depends on the dock's class
rules or operating manual and is a caller input.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
from numbers import Real
from typing import Iterable, Sequence

from digitalmodel.naval_architecture.reference_constants import RHO_SEAWATER_T_M3

__all__ = [
    "FloatingDock",
    "DockedShip",
    "DockStage",
    "LiftScreen",
    "dock_stage",
    "screen_lift",
    "free_surface_moment_rectangular",
]


def _finite(name: str, value: float, *, positive: bool = False) -> None:
    if isinstance(value, bool) or not isinstance(value, Real) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite real number, excluding booleans")
    if positive and value <= 0.0:
        raise ValueError(f"{name} must be positive")
    if not positive and value < 0.0:
        raise ValueError(f"{name} must be nonnegative")


@dataclass(frozen=True)
class FloatingDock:
    """Box pontoon plus two box wing walls, symmetric about the centreline."""

    length_m: float
    breadth_m: float
    pontoon_depth_m: float
    wall_width_m: float
    wall_top_m: float
    lightship_t: float
    lightship_kg_m: float

    def __post_init__(self) -> None:
        for name in ("length_m", "breadth_m", "pontoon_depth_m", "wall_width_m",
                     "wall_top_m", "lightship_t", "lightship_kg_m"):
            _finite(name, getattr(self, name), positive=True)
        if 2.0 * self.wall_width_m >= self.breadth_m:
            raise ValueError("two wing walls must be narrower than the dock breadth")
        if self.wall_top_m <= self.pontoon_depth_m:
            raise ValueError("wall_top_m must be above the pontoon deck")


@dataclass(frozen=True)
class DockedShip:
    """Box approximation of the ship's lower body, on blocks of a set height."""

    length_m: float
    breadth_m: float
    mass_t: float
    kg_above_keel_m: float
    block_height_m: float

    def __post_init__(self) -> None:
        for name in ("length_m", "breadth_m", "mass_t", "kg_above_keel_m"):
            _finite(name, getattr(self, name), positive=True)
        _finite("block_height_m", self.block_height_m)


@dataclass(frozen=True)
class DockStage:
    """One draft of the lift, with the ship on the blocks."""

    draft_m: float
    waterplane: str
    displacement_t: float
    ballast_t: float
    block_reaction_t: float
    kb_m: float
    bm_m: float
    kg_m: float
    free_surface_correction_m: float
    gm_fluid_m: float
    feasible: bool
    note: str


@dataclass(frozen=True)
class LiftScreen:
    """Every stage of a lift and the stage of least fluid GM among feasible ones."""

    stages: tuple[DockStage, ...]
    governing: DockStage | None
    gm_limit_m: float
    passes: bool | None


def free_surface_moment_rectangular(
    tanks: Iterable[tuple[float, float]], rho_t_m3: float = RHO_SEAWATER_T_M3
) -> float:
    """Free-surface moment (t m) of slack rectangular tanks, rho * sum(l * b**3 / 12).

    Each tank is (length along the dock, breadth across it), metres. The breadth is
    the dimension that matters for transverse stability.
    """
    _finite("rho_t_m3", rho_t_m3, positive=True)
    total = 0.0
    for length, breadth in tanks:
        _finite("tank length", length, positive=True)
        _finite("tank breadth", breadth, positive=True)
        total += length * breadth**3 / 12.0
    return rho_t_m3 * total


def _wall_second_moment(dock: FloatingDock) -> float:
    b, w, length = dock.breadth_m, dock.wall_width_m, dock.length_m
    offset = b / 2.0 - w / 2.0
    return 2.0 * (length * w**3 / 12.0 + length * w * offset**2)


def dock_stage(
    dock: FloatingDock,
    ship: DockedShip,
    draft_m: float,
    ballast_kg_m: float,
    free_surface_moment_t_m: float,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> DockStage:
    """Hydrostatics of the dock with the ship on the blocks at one dock draft.

    ``ballast_kg_m`` is the height of the ballast's centre of gravity above the
    dock bottom and ``free_surface_moment_t_m`` the sum over slack tanks; both come
    from the caller's tank plan at this stage.
    """
    _finite("draft_m", draft_m, positive=True)
    _finite("ballast_kg_m", ballast_kg_m)
    _finite("free_surface_moment_t_m", free_surface_moment_t_m)
    _finite("rho_t_m3", rho_t_m3, positive=True)
    if draft_m > dock.wall_top_m:
        raise ValueError("draft_m is above the top of the wing walls")
    if ship.breadth_m > dock.breadth_m - 2.0 * dock.wall_width_m:
        raise ValueError("ship breadth exceeds the clear breadth between the walls")

    dp = dock.pontoon_depth_m
    keel = dp + ship.block_height_m
    length, b = dock.length_m, dock.breadth_m

    # Displaced volume and its first moment about the dock bottom, per box.
    t_pontoon = min(draft_m, dp)
    v_pontoon = length * b * t_pontoon
    m_pontoon = v_pontoon * t_pontoon / 2.0
    t_walls = max(0.0, draft_m - dp)
    v_walls = 2.0 * length * dock.wall_width_m * t_walls
    m_walls = v_walls * (dp + t_walls / 2.0)
    t_ship = max(0.0, draft_m - keel)
    v_ship = ship.length_m * ship.breadth_m * t_ship
    m_ship = v_ship * (keel + t_ship / 2.0)

    volume = v_pontoon + v_walls + v_ship
    kb = (m_pontoon + m_walls + m_ship) / volume

    if draft_m == dp:
        raise ValueError("pontoon deck awash: a one-sided waterplane is insufficient")
    if draft_m < dp:
        waterplane = "pontoon"
        inertia = length * b**3 / 12.0
    else:
        inertia = _wall_second_moment(dock)
        if draft_m > keel:
            waterplane = "walls and ship"
            inertia += ship.length_m * ship.breadth_m**3 / 12.0
        else:
            waterplane = "walls only"
    bm = inertia / volume

    displacement = rho_t_m3 * volume
    block_reaction = ship.mass_t - rho_t_m3 * v_ship
    # The whole system floats: dock, ballast and the full ship mass equal the
    # displacement of every submerged box, the ship's own lower body included.
    ballast = displacement - dock.lightship_t - ship.mass_t

    notes = []
    if block_reaction < 0.0:
        notes.append("ship buoyancy exceeds ship mass: the ship floats off the blocks")
    if ballast < 0.0:
        notes.append("negative ballast: the dock cannot rise to this draft with this load")
    feasible = not notes

    kg_ship = keel + ship.kg_above_keel_m
    weight = dock.lightship_t + ship.mass_t + max(ballast, 0.0)
    moment = (dock.lightship_t * dock.lightship_kg_m + ship.mass_t * kg_ship
              + max(ballast, 0.0) * ballast_kg_m)
    kg = moment / weight
    fsc = free_surface_moment_t_m / displacement
    gm = kb + bm - kg - fsc

    return DockStage(
        draft_m=draft_m,
        waterplane=waterplane,
        displacement_t=displacement,
        ballast_t=ballast,
        block_reaction_t=block_reaction,
        kb_m=kb,
        bm_m=bm,
        kg_m=kg,
        free_surface_correction_m=fsc,
        gm_fluid_m=gm,
        feasible=feasible,
        note="; ".join(notes),
    )


def screen_lift(
    dock: FloatingDock,
    ship: DockedShip,
    stages: Sequence[tuple[float, float, float]],
    gm_limit_m: float,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> LiftScreen:
    """Screen a lift given as (draft, ballast KG, free-surface moment) per stage.

    ``gm_limit_m`` is the caller's minimum fluid GM from the governing dock rules
    or manual; the screen states pass or fail against it and nothing else.
    """
    _finite("gm_limit_m", gm_limit_m)
    if not stages:
        raise ValueError("at least one stage is required")
    results = tuple(
        dock_stage(dock, ship, draft, kg_b, fsm, rho_t_m3) for draft, kg_b, fsm in stages
    )
    feasible = [s for s in results if s.feasible]
    governing = min(feasible, key=lambda s: s.gm_fluid_m) if feasible else None
    passes = None if governing is None else governing.gm_fluid_m >= gm_limit_m
    return LiftScreen(stages=results, governing=governing, gm_limit_m=gm_limit_m,
                      passes=passes)
