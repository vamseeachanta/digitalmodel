"""Cargo share on the barge at each skid position of a loadout.

Step 3 of issue #6735. Masses in tonnes, positions in metres along the
barge from its aft end. The cargo, of mass ``W`` and length ``L``, skids
from the quay onto the barge across the quay edge at ``x = edge``; at
each stage its forward end is at ``front``. The cargo bears uniformly on
the skid track (``W / L`` per metre), so the part over the barge,
``[max(front - L, edge), front]`` of length ``l``, carries ``W l / L`` at
the centre of that part, and the rest stays on the quay.

The results feed ``loadout_ballast`` (step 1) and ``loadout_girder``
(step 2, with ``footprint_m`` as the per-stage cargo length).

Source status: textbook statics; no standard clause is claimed. Uniform
bearing is an assumption: the real split between quay and barge depends on
the stiffness of the cargo, quay, linkspan and barge, which are not
modelled here.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative, positive

__all__ = ["STAGES_ASSUMPTION", "LoadoutStages", "loadout_stages"]

STAGES_ASSUMPTION = (
    "Cargo bears uniformly along its length on the skid track; the share over "
    "the barge is in proportion to its length past the quay edge; quay, "
    "linkspan and barge stiffness not modelled."
)


@dataclass(frozen=True)
class LoadoutStages:
    """Cargo on the barge by stage: mass (t), centre and footprint (m)."""

    cargo_mass_t: np.ndarray
    cargo_lcg_m: np.ndarray
    footprint_m: np.ndarray
    quay_mass_t: np.ndarray
    assumption: str = STAGES_ASSUMPTION


def loadout_stages(
    cargo_mass_t: object,
    cargo_length_m: object,
    front_m: object,
    edge_m: object = 0.0,
) -> LoadoutStages:
    """Cargo mass, centre and footprint on the barge at each skid position.

    Accepted inputs: ``cargo_mass_t`` a finite scalar >= 0; ``cargo_length_m``
    a finite scalar > 0; ``front_m`` a 1-D array of n >= 1 finite positions
    of the cargo's forward end, each past the quay edge (> ``edge_m``);
    ``edge_m`` a finite scalar >= 0, the quay edge on the barge.
    """
    mass = non_negative("cargo_mass_t", cargo_mass_t)
    length = positive("cargo_length_m", cargo_length_m)
    edge = non_negative("edge_m", edge_m)
    front = finite_values("front_m", front_m)
    if front.ndim != 1 or front.size == 0:
        raise ValueError(f"front_m must be a 1-D array of length >= 1, got shape {front.shape}")
    if (front <= edge).any():
        raise ValueError(f"each front_m must be past the quay edge at {edge} m")

    # Fully aboard: the footprint is exactly L (front - (front - L) is not,
    # after rounding), so the quay keeps exactly 0 t, never a tiny negative.
    aboard = front - length >= edge
    aft = np.where(aboard, front - length, edge)
    footprint = np.where(aboard, length, front - edge)
    on_barge = mass * (footprint / length)
    return LoadoutStages(
        cargo_mass_t=on_barge,
        cargo_lcg_m=(aft + front) / 2,
        footprint_m=footprint,
        quay_mass_t=mass - on_barge,
    )
