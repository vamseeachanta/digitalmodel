"""Still-water bending of a box barge at each loadout stage.

Step 2 of issue #6735. Masses in tonnes, positions in metres from the aft
end of the hull. The barge is a box barge held level at constant
displacement (step 1, ``loadout_ballast``), so buoyancy is uniform along
the hull. Weights are uniform blocks: lightship over the full hull, each
ballast group over its tank length about its centre, and the cargo over
its footprint about its centre. Shear and bending (hogging positive) come
from ``still_water_from_strips`` (Barrass & Derrett, Ship Stability for
Masters and Mates, 6th ed., ch. 51), and ``conditions`` feeds the barge
hull girder check of #4668 (``check_barge_strength``) without repeating it.

Source status: textbook statics; no standard clause is claimed. Hull
shape, trim, quay reactions and the cargo share still on the quay are not
modelled; the caller passes the cargo mass carried by the barge.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative_values, positive
from digitalmodel.naval_architecture.hull_girder_screening import (
    LoadStrip,
    StillWaterResult,
    still_water_from_strips,
)

__all__ = ["GIRDER_ASSUMPTION", "LoadoutGirder", "loadout_girder"]

TIE_RTOL = 1e-12  # stages within this relative margin of the peak tie

GIRDER_ASSUMPTION = (
    "Box barge level at constant displacement with uniform buoyancy; lightship, "
    "ballast groups and cargo are uniform blocks; quay reactions not modelled."
)


@dataclass(frozen=True)
class LoadoutGirder:
    """Still-water results by stage; moments in t m, hogging positive."""

    strips: tuple[tuple[LoadStrip, ...], ...]
    results: tuple[StillWaterResult, ...]
    assumption: str = GIRDER_ASSUMPTION

    @property
    def max_hogging_t_m(self) -> np.ndarray:
        return np.array([r.max_hogging_t_m for r in self.results])

    @property
    def max_sagging_t_m(self) -> np.ndarray:
        return np.array([r.max_sagging_t_m for r in self.results])

    @property
    def governing_stage(self) -> int:
        """Index of the stage with the largest absolute bending moment.

        Stages tied to within rounding (relative 1e-12) go to the first, so
        an exact tie does not move with the last bits of the arithmetic.
        """
        peaks = np.maximum(self.max_hogging_t_m, -self.max_sagging_t_m)
        return int(np.argmax(peaks >= peaks.max() - TIE_RTOL * abs(peaks.max())))

    @property
    def peak_t_m(self) -> float:
        """Largest absolute bending moment over all stages (t m)."""
        return float(np.maximum(self.max_hogging_t_m, -self.max_sagging_t_m).max())

    @property
    def conditions(self) -> dict[str, tuple[LoadStrip, ...]]:
        """Named stages ('stage 1', ...) for ``check_barge_strength``."""
        return {f"stage {i + 1}": s for i, s in enumerate(self.strips)}


def _blocks_on_hull(name: str, centre: np.ndarray, length: np.ndarray, hull: float):
    # A block flush with a hull end can land a few ulp outside it once
    # centre +/- length/2 is rounded (e.g. a cargo front at the bow of a
    # 120.3 m hull); accept that rounding and clip, refuse a real overhang.
    start, end = centre - length / 2, centre + length / 2
    tol = 8 * np.finfo(float).eps * hull
    if (start < -tol).any() or (end > hull + tol).any():
        raise ValueError(f"{name} must lie on the hull, within [0, {hull}] m")
    return np.clip(start, 0.0, hull), np.clip(end, 0.0, hull)


def loadout_girder(
    hull_length_m: object,
    lightship_t: object,
    tank_lcg_m: object,
    tank_length_m: object,
    ballast_t: object,
    cargo_mass_t: object,
    cargo_lcg_m: object,
    cargo_length_m: object,
) -> LoadoutGirder:
    """Shear and bending of the barge at each loadout stage.

    Accepted inputs: ``hull_length_m`` and ``lightship_t`` finite scalars > 0;
    ``cargo_length_m`` one finite value > 0, or n such values (one per stage,
    e.g. ``footprint_m`` of ``loadout_stages``); ``tank_lcg_m`` and
    ``tank_length_m`` two finite values (lengths > 0) placing each tank on the hull; ``ballast_t`` an
    (n, 2) array of finite values >= 0 (aft, fore; e.g. ``ballast_t`` of a
    feasible ``loadout_ballast`` result); ``cargo_mass_t`` n finite values
    >= 0 and ``cargo_lcg_m`` n finite values, each footprint on the hull.
    The weight centre must be at midship (level box barge).
    """
    hull = positive("hull_length_m", hull_length_m)
    light = positive("lightship_t", lightship_t)
    tank_x = finite_values("tank_lcg_m", tank_lcg_m)
    tank_len = non_negative_values("tank_length_m", tank_length_m)
    if tank_x.shape != (2,) or tank_len.shape != (2,) or (tank_len <= 0).any():
        raise ValueError("tank_lcg_m and tank_length_m must hold 2 values, lengths > 0")
    ballast = non_negative_values("ballast_t", ballast_t)
    mass = non_negative_values("cargo_mass_t", cargo_mass_t)
    lcg = finite_values("cargo_lcg_m", cargo_lcg_m)
    if ballast.ndim != 2 or ballast.shape[1] != 2 or ballast.shape[0] == 0:
        raise ValueError(f"ballast_t must have shape (n, 2), got {ballast.shape}")
    if mass.shape != (ballast.shape[0],) or lcg.shape != mass.shape:
        raise ValueError("cargo_mass_t and cargo_lcg_m need one value per ballast row")
    cargo_len = finite_values("cargo_length_m", cargo_length_m)
    if cargo_len.ndim == 0:
        cargo_len = np.full(mass.shape, cargo_len[()])
    if cargo_len.shape != mass.shape or (cargo_len <= 0).any():
        raise ValueError("cargo_length_m must be one value > 0, or one per stage")
    t_start, t_end = _blocks_on_hull("tank", tank_x, tank_len, hull)
    c_start, c_end = _blocks_on_hull("cargo footprint", lcg, cargo_len, hull)

    strips, results = [], []
    for i in range(mass.size):
        starts = np.concatenate([[0.0], t_start, [c_start[i]]])
        ends = np.concatenate([[hull], t_end, [c_end[i]]])
        loads = np.concatenate([[light], ballast[i], [mass[i]]])
        displacement = loads.sum()
        moment = loads @ ((starts + ends) / 2)
        if abs(moment - displacement * hull / 2) > 1e-9 * displacement * hull:
            raise ValueError(
                f"stage {i + 1}: weight centre {moment / displacement:.6g} m is not at "
                f"midship {hull / 2:.6g} m, so the barge is not level"
            )
        density = loads / (ends - starts)
        cuts = np.unique(np.concatenate([starts, ends]))
        stage = []
        for a, b in zip(cuts[:-1], cuts[1:]):
            mid = (a + b) / 2
            w = density[(starts <= mid) & (mid < ends)].sum()
            stage.append(LoadStrip(float(b), float(w), float(displacement / hull)))
        strips.append(tuple(stage))
        results.append(still_water_from_strips(stage))
    return LoadoutGirder(strips=tuple(strips), results=tuple(results))
