"""Riser string weight build-up in oilfield units (in, ft, lb, ppg, psi).

Screening relations for tallying the dry weight, contents and buoyancy of a
riser string the way rig-floor sizing is done in US customary units:

* steel weight per foot ``w = A [in^2] / 144 * rho [lb/ft^3]`` (``rho = 490``
  lb/ft^3 for steel gives the familiar ``w = 3.40 A``);
* weight of a fluid column ``W = V [ft^3] / 5.614583 [ft^3/bbl] * 42 [gal/bbl] * rho [ppg]``;
* buoyancy of a pipe: a closed-end (sealed) pipe displaces its full outside
  volume ``pi/4 D^2 L``; a flooded pipe displaces only its wall
  ``pi/4 (D^2 - d^2) L`` (see :func:`displaced_seawater_weight`);
* net upthrust of buoyancy modules ``U = V_mod (rho_mod - rho_sw)``, negative
  when the module is lighter than seawater;
* top tension as a factor on the wet string weight;
* shut-in surface pressure ``p_s = p_res - G TVD`` for a static gas or oil
  gradient ``G`` [psi/ft], and a hydrostatic head ``p = G h`` for a gradient
  the caller supplies.

Water basis. One seawater basis is used throughout: ``64.0`` lb/ft^3, which is
``8.556`` ppg and ``0.4444`` psi/ft. Fresh water is ``62.4`` lb/ft^3, which is
``8.342`` ppg and ``0.4333`` psi/ft; the familiar ``0.433`` psi/ft is the
fresh-water gradient, not the seawater one. The conversions are exact:
``ppg = rho [lb/ft^3] * 231 / 1728`` and ``G [psi/ft] = rho [lb/ft^3] / 144``.
Densities: USNA EN400 equations and conversions sheet (fresh water 1.94
slug/ft^3, salt water 1.99 slug/ft^3).

Reference: Bourgoyne, Millheim, Chenevert and Young, *Applied Drilling
Engineering*, SPE Textbook Series Vol. 2 (1986), Ch. 4 (hydrostatics, oilfield
units). One barrel is 42 US gal = 9702 in^3 = 5.614583 ft^3 (NIST Handbook 44,
231 in^3 per US gallon).
"""

from __future__ import annotations

import math

import numpy as np

__all__ = [
    "FT3_PER_BBL",
    "GAL_PER_BBL",
    "STEEL_DENSITY_LB_FT3",
    "SEAWATER_DENSITY_LB_FT3",
    "FRESHWATER_DENSITY_LB_FT3",
    "SEAWATER_PPG",
    "FRESHWATER_PPG",
    "SEAWATER_GRADIENT_PSI_FT",
    "FRESHWATER_GRADIENT_PSI_FT",
    "ppg_from_lb_ft3",
    "gradient_from_lb_ft3",
    "gradient_from_ppg",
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
IN3_PER_GAL = 231.0
FT3_PER_BBL = GAL_PER_BBL * IN3_PER_GAL / 1728.0  # 5.614583 ft^3
STEEL_DENSITY_LB_FT3 = 490.0
SEAWATER_DENSITY_LB_FT3 = 64.0
FRESHWATER_DENSITY_LB_FT3 = 62.4


def _non_negative(name: str, value: float) -> float:
    """Refuse a NaN, infinite or negative length, density, area or count."""
    if isinstance(value, (bool, np.bool_)) or not math.isfinite(value) or value < 0.0:
        raise ValueError(f"{name} must be finite and non-negative, got {value!r}")
    return value


def _finite(name: str, value: float) -> float:
    """Refuse a NaN or infinite input or result (F14)."""
    if isinstance(value, (bool, np.bool_)) or not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return value


def ppg_from_lb_ft3(density_lb_ft3: float) -> float:
    """Density in lb/US gal from lb/ft^3: ``rho * 231 / 1728``."""
    _non_negative("density_lb_ft3", density_lb_ft3)
    return density_lb_ft3 * IN3_PER_GAL / 1728.0


def gradient_from_lb_ft3(density_lb_ft3: float) -> float:
    """Hydrostatic gradient [psi/ft] of a fluid of ``density_lb_ft3``: ``rho / 144``."""
    _non_negative("density_lb_ft3", density_lb_ft3)
    return density_lb_ft3 / 144.0


def gradient_from_ppg(density_ppg: float) -> float:
    """Hydrostatic gradient [psi/ft] of a fluid of ``density_ppg``: ``rho * 1728 / 231 / 144``."""
    _non_negative("density_ppg", density_ppg)
    return density_ppg * 1728.0 / IN3_PER_GAL / 144.0


SEAWATER_PPG = ppg_from_lb_ft3(SEAWATER_DENSITY_LB_FT3)  # 8.5556 ppg
FRESHWATER_PPG = ppg_from_lb_ft3(FRESHWATER_DENSITY_LB_FT3)  # 8.3417 ppg
SEAWATER_GRADIENT_PSI_FT = gradient_from_lb_ft3(SEAWATER_DENSITY_LB_FT3)  # 0.44444 psi/ft
FRESHWATER_GRADIENT_PSI_FT = gradient_from_lb_ft3(FRESHWATER_DENSITY_LB_FT3)  # 0.43333 psi/ft


def annulus_area(outer_diameter: float, inner_diameter: float = 0.0) -> float:
    """Area between two circles ``pi/4 (D^2 - d^2)`` (same units squared).

    Raises ``ValueError`` for a NaN, infinite or negative diameter or an inner
    diameter larger than the outer one.
    """
    if not (math.isfinite(outer_diameter) and math.isfinite(inner_diameter)):
        raise ValueError("diameters must be finite")
    if outer_diameter < 0.0 or inner_diameter < 0.0:
        raise ValueError("diameters must be non-negative")
    if inner_diameter > outer_diameter:
        raise ValueError(
            f"inner diameter {inner_diameter} exceeds outer diameter {outer_diameter}"
        )
    return math.pi * (outer_diameter**2 - inner_diameter**2) / 4.0


def steel_weight_per_foot(area_in2: float, density_lb_ft3: float = STEEL_DENSITY_LB_FT3) -> float:
    """Weight per foot [lb/ft] of a section of ``area_in2`` [in^2]: ``A * 12 / 1728 * rho``."""
    _non_negative("area_in2", area_in2)
    _non_negative("density_lb_ft3", density_lb_ft3)
    return _finite("steel weight per foot", area_in2 * 12.0 / 12.0**3 * density_lb_ft3)


def fluid_column_weight(outer_diameter_in: float, inner_diameter_in: float, length_ft: float,
                        density_ppg: float, ft3_per_bbl: float = FT3_PER_BBL) -> float:
    """Weight [lb] of fluid of ``density_ppg`` filling an annulus (or bore, ``inner = 0``).

    ``W = pi/4 ((D/12)^2 - (d/12)^2) L / ft3_per_bbl * 42 * rho``.
    """
    _non_negative("length_ft", length_ft)
    _non_negative("density_ppg", density_ppg)
    if _finite("ft3_per_bbl", ft3_per_bbl) <= 0:
        raise ValueError("ft3_per_bbl must be positive")
    volume = annulus_area(outer_diameter_in / 12.0, inner_diameter_in / 12.0) * length_ft
    return volume / ft3_per_bbl * GAL_PER_BBL * density_ppg


def displaced_seawater_weight(outer_diameter_in: float, inner_diameter_in: float, length_ft: float,
                              seawater_ppg: float = SEAWATER_PPG, ft3_per_bbl: float = FT3_PER_BBL,
                              *, flooded: bool = False) -> float:
    """Buoyancy [lb, returned negative] of a pipe of outside diameter ``D``, bore ``d``, length ``L``.

    * ``flooded=False`` (default): a closed-end pipe displaces its full outside
      volume, ``-pi/4 (D/12)^2 L * 42 / 5.614583 * rho_sw``, whatever its bore.
      Add the weight of the bore contents (air, mud or seawater) separately
      with :func:`fluid_column_weight` ``(d, 0, L, rho_contents)``.
    * ``flooded=True``: the bore is open to the sea, so only the wall
      ``pi/4 (D^2 - d^2)`` displaces water. The seawater in the bore is then
      neither weight nor buoyancy; do not add it again as contents.

    ``inner_diameter_in`` must not exceed ``outer_diameter_in`` in either case.
    """
    annulus_area(outer_diameter_in, inner_diameter_in)  # rejects d > D for both geometries
    if not isinstance(flooded, (bool, np.bool_)):
        raise ValueError("flooded must be boolean")
    if flooded:
        return -fluid_column_weight(outer_diameter_in, inner_diameter_in, length_ft, seawater_ppg, ft3_per_bbl)
    return -fluid_column_weight(outer_diameter_in, 0.0, length_ft, seawater_ppg, ft3_per_bbl)


def buoyancy_module_net_upthrust(module_od_in: float, pipe_od_in: float, length_ft: float,
                                 module_density_lb_ft3: float,
                                 seawater_density_lb_ft3: float = SEAWATER_DENSITY_LB_FT3,
                                 count: float = 1.0) -> float:
    """Net submerged weight [lb] of ``count`` buoyancy modules (negative = uplift).

    ``U = n pi/4 ((D_b/12)^2 - (D/12)^2) L (rho_b - rho_sw)``.
    """
    for name, value in (("length_ft", length_ft), ("module_density_lb_ft3", module_density_lb_ft3),
                        ("seawater_density_lb_ft3", seawater_density_lb_ft3), ("count", count)):
        _non_negative(name, value)
    v = annulus_area(module_od_in / 12.0, pipe_od_in / 12.0) * length_ft
    return v * (module_density_lb_ft3 - seawater_density_lb_ft3) * count


def buoyancy_module_weight(module_od_in: float, pipe_od_in: float, length_ft: float,
                           module_density_lb_ft3: float, count: float = 1.0) -> float:
    """Dry weight [lb] of ``count`` buoyancy modules, ``n pi/4 ((D_b/12)^2 - (D/12)^2) L rho_b``."""
    for name, value in (("length_ft", length_ft), ("module_density_lb_ft3", module_density_lb_ft3),
                        ("count", count)):
        _non_negative(name, value)
    return annulus_area(module_od_in / 12.0, pipe_od_in / 12.0) * length_ft * module_density_lb_ft3 * count


def top_tension(wet_weight: float, tension_factor: float) -> float:
    """Required top tension as a factor on the wet string weight.

    Refuses a non-finite weight, a non-finite or negative factor and a product
    beyond the float range (F14). A negative wet weight (net uplift) is kept.
    """
    _finite("wet_weight", wet_weight)
    _non_negative("tension_factor", tension_factor)
    return _finite("top tension", wet_weight * tension_factor)


def buoyancy_compensation(uplift: float, gross_weight: float) -> float:
    """Fraction of the gross string weight carried by buoyancy, ``-U / W``."""
    _finite("uplift", uplift)
    _finite("gross_weight", gross_weight)
    if gross_weight == 0.0:
        raise ValueError("gross weight must be non-zero")
    return _finite("buoyancy compensation", -uplift / gross_weight)


def shut_in_surface_pressure(reservoir_pressure: float, true_vertical_depth: float,
                             gradient: float) -> float:
    """Shut-in surface pressure ``p_res - G TVD`` [psi with ft and psi/ft].

    Depth and gradient must be finite and non-negative (F14). A negative
    result (the static column exceeds the reservoir pressure) is returned.
    """
    _finite("reservoir_pressure", reservoir_pressure)
    _non_negative("true_vertical_depth", true_vertical_depth)
    _non_negative("gradient", gradient)
    return _finite("shut-in surface pressure", reservoir_pressure - true_vertical_depth * gradient)


def hydrostatic_head_pressure(depth: float, gradient: float, factor: float = 1.0) -> float:
    """Hydrostatic head ``G h`` [psi with ft and psi/ft] times an optional design factor.

    The gradient has no default: pass :data:`SEAWATER_GRADIENT_PSI_FT`,
    :data:`FRESHWATER_GRADIENT_PSI_FT` or :func:`gradient_from_ppg` of the fluid.
    Depth, gradient and factor must be finite and non-negative (F14).
    """
    for name, value in (("depth", depth), ("gradient", gradient), ("factor", factor)):
        _non_negative(name, value)
    return _finite("hydrostatic head", depth * gradient * factor)
