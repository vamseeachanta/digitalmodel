# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Primary cementing volume balances for one uniform hole and casing string.

Diameters are inches, depths and lengths are feet, and volumes are barrels
(42 US gallons of 231 cubic inches each). Depth is measured along the casing
from its entrance at zero. Circular area times length is the only model used.

The caller supplies annular excess as a fractional increase in nominal annular
capacity. That same effective capacity sizes cement and spacer and inverts
slurry volume to top of cement. Excess does not increase casing bore capacity.
Fluids are incompressible; complete displacement and no losses are assumed.
Mixing, bond quality and barrier acceptance are not calculated.

``placement_pressures`` gives the static (no friction) pressures at the end of
displacement for a vertical well, where measured depth equals true vertical
depth: annulus pressure at the shoe against a caller-supplied fracture
gradient, and the static U-tube differential across the top plug when it lands
on the float collar (#3831). The U-tube is balanced at the shoe: the pressure
under the plug is the annulus pressure at the shoe less the slurry head in the
shoe track, which equals the external annulus pressure at collar depth only
when slurry fills the annulus from the collar to the shoe. It is an ideal
static balance, not a prediction of pressure trapped after the float valve
closes. Densities are lb/US gal; one lb/US gal over one foot is
12/231 psi exactly (231 in^3 per US gallon, 12 in per ft; NIST Handbook 44
(2026), Appendix C). Circulating friction, which adds to both, is excluded.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

__all__ = ["CementingVolumes", "PlacementPressures", "PrimaryCementing"]

# pi * diameter^2 / 4 [in^2] * 12 [in/ft] / (42 * 231) [in^3/bbl].
_CAPACITY_FACTOR = 3.0 * math.pi / (42.0 * 231.0)
# psi per (lb/US gal x ft): 1 lb/gal = 1/231 lb/in^3; over 12 in that is 12/231 psi.
PSI_PER_PPG_FT = 12.0 / 231.0


def _nonnegative(name: str, value: float) -> None:
    """Reject nonfinite, negative and Boolean quantities, NumPy Booleans included.

    ``np.True_`` is not a Python ``bool`` and ``math.isfinite`` takes it as
    1.0, so an unguarded flag became a 100 % annular excess (#7856 F8).
    """
    if isinstance(value, (bool, np.bool_)) or not math.isfinite(value) or value < 0.0:
        raise ValueError(f"{name} must be finite and >= 0")


@dataclass(frozen=True)
class CementingVolumes:
    """Volume budget in barrels; displacement starts after the top plug launch.

    Displacement ends at the float collar and excludes surface lines. The
    shoe-track volume remains below the collar. No bump pressure is inferred.
    """

    nominal_annular_slurry_bbl: float
    annular_excess_bbl: float
    shoe_track_bbl: float
    total_slurry_bbl: float
    spacer_bbl: float
    displacement_to_bump_bbl: float


@dataclass(frozen=True)
class PlacementPressures:
    """Static pressures in psi at the end of displacement (plug on the collar).

    ``fracture_margin_psi`` is fracture pressure minus annulus pressure at the
    shoe; a negative margin means the static column alone exceeds the
    supplied fracture gradient. ``annulus_collar_psi`` is the external
    annulus pressure at collar depth, reported on its own.
    ``casing_collar_psi`` is the casing pressure above the plug.
    ``plug_underside_psi`` is the pressure under the plug from the U-tube
    balanced at the shoe: annulus pressure at the shoe less the shoe-track
    slurry head. ``bump_differential_psi`` is ``plug_underside_psi`` minus
    ``casing_collar_psi`` (equivalently annulus minus casing pressure at the
    shoe): the static surface pressure that holds the top plug on the collar.
    A negative value means the casing column is heavier and the plug would be
    pushed down without pump pressure. Any pressure applied above it to
    confirm the bump is a caller choice; no value is assumed.
    """

    annulus_shoe_psi: float
    fracture_shoe_psi: float
    fracture_margin_psi: float
    annulus_collar_psi: float
    casing_collar_psi: float
    bump_differential_psi: float
    plug_underside_psi: float


@dataclass(frozen=True)
class PrimaryCementing:
    """Uniform geometry with caller-selected annular excess and collar depth.

    No standard excess, spacer length, cement length or acceptance threshold
    is assumed. A zero excess fraction uses nominal hole diameter. A collar
    at the shoe gives a zero shoe track. Multi-section annuli, rat holes,
    surface equipment and cement returns require a separate volume model.
    """

    hole_diameter_in: float
    casing_od_in: float
    casing_id_in: float
    shoe_depth_ft: float
    float_collar_depth_ft: float
    annular_excess_fraction: float = 0.0

    def __post_init__(self) -> None:
        """Validate geometry and representable capacities before calculating."""
        for name in (
            "hole_diameter_in", "casing_od_in", "casing_id_in", "shoe_depth_ft",
            "float_collar_depth_ft", "annular_excess_fraction",
        ):
            _nonnegative(name, getattr(self, name))
        for name in (
            "hole_diameter_in", "casing_od_in", "casing_id_in", "shoe_depth_ft",
        ):
            if getattr(self, name) == 0.0:
                raise ValueError(f"{name} must be > 0")
        if self.casing_id_in >= self.casing_od_in:
            raise ValueError("casing_id_in must be < casing_od_in")
        if self.casing_od_in >= self.hole_diameter_in:
            raise ValueError("hole_diameter_in must be > casing_od_in")
        if self.float_collar_depth_ft > self.shoe_depth_ft:
            raise ValueError("float_collar_depth_ft must be <= shoe_depth_ft")
        for capacity in (self._bore_capacity, self._effective_annular_capacity):
            if not math.isfinite(capacity) or capacity <= 0.0:
                raise ValueError("geometry must yield finite, positive capacities")
        maximum_volume = self.shoe_depth_ft * (
            self._bore_capacity + self._effective_annular_capacity
        )
        if not math.isfinite(maximum_volume) or maximum_volume <= 0.0:
            raise ValueError("geometry must yield finite, positive volumes")

    @property
    def _bore_capacity(self) -> float:
        return _CAPACITY_FACTOR * self.casing_id_in * self.casing_id_in

    @property
    def _nominal_annular_capacity(self) -> float:
        return (
            _CAPACITY_FACTOR
            * (self.hole_diameter_in - self.casing_od_in)
            * (self.hole_diameter_in + self.casing_od_in)
        )

    @property
    def _effective_annular_capacity(self) -> float:
        return self._nominal_annular_capacity * (1.0 + self.annular_excess_fraction)

    @property
    def _shoe_track_bbl(self) -> float:
        return self._bore_capacity * (
            self.shoe_depth_ft - self.float_collar_depth_ft
        )

    def plan(
        self, *, target_top_of_cement_ft: float, spacer_length_ft: float,
    ) -> CementingVolumes:
        """Size volumes for a target cement top and an annular spacer length.

        Both lengths lie between zero and shoe depth. Spacer length describes
        the slug in the effective annulus and implies no contact-time or
        cleaning acceptance. Slurry fills the annulus below the target plus
        the casing bore below the float collar. Displacement is the bore
        volume from the casing entrance to that collar.
        """
        for name, value in (
            ("target_top_of_cement_ft", target_top_of_cement_ft),
            ("spacer_length_ft", spacer_length_ft),
        ):
            _nonnegative(name, value)
            if value > self.shoe_depth_ft:
                raise ValueError(f"{name} must be <= shoe_depth_ft")
        nominal = self._nominal_annular_capacity * (
            self.shoe_depth_ft - target_top_of_cement_ft
        )
        excess = nominal * self.annular_excess_fraction
        return CementingVolumes(
            nominal_annular_slurry_bbl=nominal,
            annular_excess_bbl=excess,
            shoe_track_bbl=self._shoe_track_bbl,
            total_slurry_bbl=nominal + excess + self._shoe_track_bbl,
            spacer_bbl=self._effective_annular_capacity * spacer_length_ft,
            displacement_to_bump_bbl=self._bore_capacity * self.float_collar_depth_ft,
        )

    def placement_pressures(
        self, *, target_top_of_cement_ft: float, spacer_length_ft: float,
        mud_ppg: float, spacer_ppg: float, slurry_ppg: float,
        displacement_ppg: float, fracture_gradient_ppg: float,
    ) -> PlacementPressures:
        """Static shoe and collar pressures once the top plug lands (#3831).

        Vertical well only. The annulus holds mud from surface, then the
        spacer directly above the cement top, then slurry to the shoe; the
        casing holds displacement fluid to the float collar and slurry in the
        shoe track. The fracture gradient is an equivalent density at the
        shoe, for example the upper bound of the existing mud-weight window.
        """
        for name, value in (
            ("target_top_of_cement_ft", target_top_of_cement_ft),
            ("spacer_length_ft", spacer_length_ft),
        ):
            _nonnegative(name, value)
            if value > self.shoe_depth_ft:
                raise ValueError(f"{name} must be <= shoe_depth_ft")
        if spacer_length_ft > target_top_of_cement_ft:
            raise ValueError("spacer_length_ft must be <= target_top_of_cement_ft")
        for name, value in (
            ("mud_ppg", mud_ppg), ("spacer_ppg", spacer_ppg),
            ("slurry_ppg", slurry_ppg), ("displacement_ppg", displacement_ppg),
            ("fracture_gradient_ppg", fracture_gradient_ppg),
        ):
            _nonnegative(name, value)
            if value == 0.0:
                raise ValueError(f"{name} must be > 0")
        toc = float(target_top_of_cement_ft)
        mud_ft = toc - float(spacer_length_ft)

        def annulus(depth_ft: float) -> float:
            layers = ((0.0, mud_ft, mud_ppg), (mud_ft, toc, spacer_ppg),
                      (toc, self.shoe_depth_ft, slurry_ppg))
            return PSI_PER_PPG_FT * math.fsum(
                float(ppg) * max(0.0, float(min(depth_ft, bottom)) - top)
                for top, bottom, ppg in layers
            )

        annulus_shoe = annulus(self.shoe_depth_ft)
        fracture = PSI_PER_PPG_FT * fracture_gradient_ppg * self.shoe_depth_ft
        annulus_collar = annulus(self.float_collar_depth_ft)
        casing_collar = PSI_PER_PPG_FT * displacement_ppg * self.float_collar_depth_ft
        # #3831 review: balance the U-tube at the shoe. With the cement top below
        # the collar the annulus there holds lighter fluid than the shoe track,
        # so the annulus pressure at collar depth is not the pressure under the plug.
        shoe_track_head = PSI_PER_PPG_FT * slurry_ppg * (
            self.shoe_depth_ft - self.float_collar_depth_ft)
        plug_underside = annulus_shoe - shoe_track_head
        return PlacementPressures(
            annulus_shoe_psi=annulus_shoe,
            fracture_shoe_psi=fracture,
            fracture_margin_psi=fracture - annulus_shoe,
            annulus_collar_psi=annulus_collar,
            casing_collar_psi=casing_collar,
            bump_differential_psi=plug_underside - casing_collar,
            plug_underside_psi=plug_underside,
        )

    def top_of_cement_ft(self, slurry_volume_bbl: float) -> float:
        """Invert placed slurry volume to cement top using the same excess.

        Slurry must fill the shoe track and fit in the track plus the annulus
        to zero depth. Out-of-range quantities are rejected; returns and
        incomplete track fill are outside this model. Only floating-point
        roundoff at a boundary is clamped (relative volume tolerance 1e-12).
        """
        _nonnegative("slurry_volume_bbl", slurry_volume_bbl)
        minimum = self._shoe_track_bbl
        maximum = minimum + self._effective_annular_capacity * self.shoe_depth_ft
        if slurry_volume_bbl < minimum and not math.isclose(
            slurry_volume_bbl, minimum, rel_tol=1e-12,
        ):
            raise ValueError("slurry_volume_bbl cannot fill the shoe track")
        if slurry_volume_bbl > maximum and not math.isclose(
            slurry_volume_bbl, maximum, rel_tol=1e-12,
        ):
            raise ValueError("slurry_volume_bbl exceeds track plus annular capacity")
        top = self.shoe_depth_ft - (
            slurry_volume_bbl - minimum
        ) / self._effective_annular_capacity
        return max(0.0, min(self.shoe_depth_ft, top))
