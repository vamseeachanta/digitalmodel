"""Ballast compensation by stage for a barge loadout, two ballast groups.

Quasi-static hydrostatics; masses in tonnes, positions in metres along the
barge (any fixed datum). During loadout the barge is held at constant
displacement and constant longitudinal centre of gravity, so its draft and
trim stay at the quay level while the cargo comes aboard. At each stage,
with cargo mass ``W`` on the barge at ``x``:

* vertical force: ``B_a + B_f = B_0 - W``
* moment about the datum: ``B_a x_a + B_f x_f = M_0 - W x``

where ``B_0`` and ``M_0`` are the ballast mass and moment before loadout and
``x_a``, ``x_f`` the centres of the aft and fore ballast groups. A stage is
feasible when each group holds between zero and its capacity; a group
exactly empty or exactly full counts as within its range (a value within
floating-point rounding of the wall is set on the wall).

Source status: Archimedes' principle and static moment equilibrium,
textbook statics; no standard clause is claimed. Tide, quay deflection,
free surface, pump rates and the barge hull girder check (#4668) are not
modelled here (issue #6735, later steps). The caller supplies the cargo
mass carried by the barge at each stage, so a cargo still partly on the
quay enters with its barge share only.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative_values

__all__ = ["LOADOUT_ASSUMPTION", "LoadoutBallast", "loadout_ballast"]

LOADOUT_ASSUMPTION = (
    "Barge held at constant displacement and constant longitudinal centre of "
    "gravity (level at the quay); ballast is pumped out or in through the two "
    "groups only; tide, free surface and pump rates are not modelled."
)


@dataclass(frozen=True)
class LoadoutBallast:
    """Ballast in the aft and fore groups by stage (t), shape (n, 2)."""

    ballast_t: np.ndarray
    transfer_t: np.ndarray
    feasible: np.ndarray
    assumption: str = LOADOUT_ASSUMPTION

    @property
    def all_feasible(self) -> bool:
        return bool(self.feasible.all())


def _pair(name: str, values: np.ndarray) -> np.ndarray:
    if values.shape != (2,):
        raise ValueError(f"{name} must hold 2 values (aft, fore), got shape {values.shape}")
    return values


def loadout_ballast(
    cargo_mass_t: object,
    cargo_lcg_m: object,
    tank_lcg_m: object,
    initial_ballast_t: object,
    capacity_t: object,
) -> LoadoutBallast:
    """Ballast needed in each group at each loadout stage to keep the barge level.

    Accepted inputs: ``cargo_mass_t`` a 1-D array of n >= 1 finite values
    >= 0 (cargo mass carried by the barge at each stage); ``cargo_lcg_m`` a
    1-D array of n finite values; ``tank_lcg_m`` two distinct finite values
    (aft, fore group centres); ``initial_ballast_t`` and ``capacity_t`` two
    finite values >= 0 each, with initial contents within capacity.
    """
    mass = non_negative_values("cargo_mass_t", cargo_mass_t)
    lcg = finite_values("cargo_lcg_m", cargo_lcg_m)
    if mass.ndim != 1 or mass.size == 0 or lcg.shape != mass.shape:
        raise ValueError(
            "cargo_mass_t and cargo_lcg_m must be 1-D arrays of the same length >= 1, "
            f"got shapes {mass.shape} and {lcg.shape}"
        )
    tanks = _pair("tank_lcg_m", finite_values("tank_lcg_m", tank_lcg_m))
    if tanks[0] == tanks[1]:
        raise ValueError("tank_lcg_m must hold two distinct positions")
    initial = _pair("initial_ballast_t", non_negative_values("initial_ballast_t", initial_ballast_t))
    capacity = _pair("capacity_t", non_negative_values("capacity_t", capacity_t))
    if (initial > capacity).any():
        raise ValueError("initial_ballast_t must not exceed capacity_t")

    # Incremental form of the two balance equations: the cargo moves ballast
    # out of each group in proportion to its lever arm. Algebraically equal
    # to solving the two equations directly, but it returns the initial
    # contents exactly at W = 0 and avoids cancelling large terms.
    span = tanks[1] - tanks[0]
    share_fore = (lcg - tanks[0]) / span
    share_aft = (tanks[1] - lcg) / span
    share = np.column_stack([share_aft, share_fore])
    with np.errstate(over="ignore", invalid="ignore"):
        ballast = initial - mass[:, None] * share
        # A group exactly empty or exactly full can land a few ulps outside
        # its range. Bound the rounding (inputs and arithmetic, with margin)
        # and accept a value within it, set on the wall itself.
        spread = (np.abs(lcg) + np.abs(tanks).sum()) / abs(span)
        scale = initial + capacity + mass[:, None] * (1.0 + np.abs(share)) * (1.0 + spread[:, None])
        tol = 8.0 * np.finfo(float).eps * scale
        known = np.isfinite(ballast) & np.isfinite(tol)
        within = known & (ballast >= -tol) & (ballast <= capacity + tol)
    ballast = np.where(within, np.clip(ballast, 0.0, capacity), ballast)
    transfer = np.diff(np.vstack([initial, ballast]), axis=0)
    feasible = within.all(axis=1)
    return LoadoutBallast(ballast_t=ballast, transfer_t=transfer, feasible=feasible)
