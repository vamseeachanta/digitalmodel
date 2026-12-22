"""Riser string weight build-up in oilfield units (in, ft, lb, ppg, psi).

Screening relations for tallying the dry weight, contents and buoyancy of a
riser string the way rig-floor sizing is done in US customary units:

* steel weight per foot ``w = A [in^2] / 144 * rho [lb/ft^3]`` (``rho = 490``
  lb/ft^3 for steel gives the familiar ``w = 3.40 A``);
* weight of a fluid column ``W = V [ft^3] / 5.6146 [ft^3/bbl] * 42 [gal/bbl] * rho [ppg]``;
* net upthrust of buoyancy modules ``U = V_mod (rho_mod - rho_sw)``, negative
  when the module is lighter than seawater;
* top tension as a factor on the wet string weight;
* shut-in surface pressure ``p_s = p_res - G TVD`` for a static gas or oil
  gradient ``G`` [psi/ft], and a hydrostatic head ``p = G_sw h`` with the
  seawater gradient ``0.433`` psi/ft (``8.33`` ppg fresh water) or a chosen one.

Reference: Bourgoyne, Millheim, Chenevert and Young, *Applied Drilling
Engineering*, SPE Textbook Series Vol. 2 (1986), Ch. 4 (hydrostatics, oilfield
units). One barrel is 42 US gal = 9702 in^3 = 5.614583 ft^3.
"""

from __future__ import annotations

import math

__all__ = [
    "FT3_PER_BBL",
    "GAL_PER_BBL",
    "STEEL_DENSITY_LB_FT3",
    "SEAWATER_DENSITY_LB_FT3",
    "annulus_area",
    "steel_weight_per_foot",
    "fluid_column_weight",
    "displaced_seawater_weight",
    "buoyancy_module_net_upthrust",
    "buoyancy_module_weight",
    "top_tension",
    "buoyancy_compensation",
    "shut_in_surface_pressure",
    "hydrostatic_head_pressure",
]

GAL_PER_BBL = 42.0
FT3_PER_BBL = 42.0 * 231.0 / 1728.0  # 5.614583 ft^3
STEEL_DENSITY_LB_FT3 = 490.0
SEAWATER_DENSITY_LB_FT3 = 64.0


def annulus_area(outer_diameter: float, inner_diameter: float = 0.0) -> float:
    """Area between two circles ``pi/4 (D^2 - d^2)`` (same units squared)."""
    if outer_diameter < 0.0 or inner_diameter < 0.0:
        raise ValueError("diameters must be non-negative")
    return math.pi * (outer_diameter**2 - inner_diameter**2) / 4.0


def steel_weight_per_foot(area_in2: float, density_lb_ft3: float = STEEL_DENSITY_LB_FT3) -> float:
    """Weight per foot [lb/ft] of a section of ``area_in2`` [in^2]: ``A * 12 / 1728 * rho``."""
    return area_in2 * 12.0 / 12.0**3 * density_lb_ft3


def fluid_column_weight(outer_diameter_in: float, inner_diameter_in: float, length_ft: float,
                        density_ppg: float, ft3_per_bbl: float = FT3_PER_BBL) -> float:
    """Weight [lb] of fluid of ``density_ppg`` filling an annulus (or bore, ``inner = 0``).

    ``W = pi/4 ((D/12)^2 - (d/12)^2) L / ft3_per_bbl * 42 * rho``.
    """
    volume = annulus_area(outer_diameter_in / 12.0, inner_diameter_in / 12.0) * length_ft
    return volume / ft3_per_bbl * GAL_PER_BBL * density_ppg


def displaced_seawater_weight(outer_diameter_in: float, inner_diameter_in: float, length_ft: float,
                              seawater_ppg: float = 8.55, ft3_per_bbl: float = FT3_PER_BBL) -> float:
    """Buoyancy [lb, returned negative] of a closed-end wall ``D x d`` of length ``L``."""
    return -fluid_column_weight(outer_diameter_in, inner_diameter_in, length_ft, seawater_ppg, ft3_per_bbl)


def buoyancy_module_net_upthrust(module_od_in: float, pipe_od_in: float, length_ft: float,
                                 module_density_lb_ft3: float,
                                 seawater_density_lb_ft3: float = SEAWATER_DENSITY_LB_FT3,
                                 count: float = 1.0) -> float:
    """Net submerged weight [lb] of ``count`` buoyancy modules (negative = uplift).

    ``U = n pi/4 ((D_b/12)^2 - (D/12)^2) L (rho_b - rho_sw)``.
    """
    v = annulus_area(module_od_in / 12.0, pipe_od_in / 12.0) * length_ft
    return v * (module_density_lb_ft3 - seawater_density_lb_ft3) * count


def buoyancy_module_weight(module_od_in: float, pipe_od_in: float, length_ft: float,
                           module_density_lb_ft3: float, count: float = 1.0) -> float:
    """Dry weight [lb] of ``count`` buoyancy modules, ``n pi/4 ((D_b/12)^2 - (D/12)^2) L rho_b``."""
    return annulus_area(module_od_in / 12.0, pipe_od_in / 12.0) * length_ft * module_density_lb_ft3 * count


def top_tension(wet_weight: float, tension_factor: float) -> float:
    """Required top tension as a factor on the wet string weight."""
    return wet_weight * tension_factor


def buoyancy_compensation(uplift: float, gross_weight: float) -> float:
    """Fraction of the gross string weight carried by buoyancy, ``-U / W``."""
    if gross_weight == 0.0:
        raise ValueError("gross weight must be non-zero")
    return -uplift / gross_weight


def shut_in_surface_pressure(reservoir_pressure: float, true_vertical_depth: float,
                             gradient: float) -> float:
    """Shut-in surface pressure ``p_res - G TVD`` [psi with ft and psi/ft]."""
    return reservoir_pressure - true_vertical_depth * gradient


def hydrostatic_head_pressure(depth: float, gradient: float = 0.433, factor: float = 1.0) -> float:
    """Hydrostatic head ``G h`` times an optional design factor."""
    return depth * gradient * factor
