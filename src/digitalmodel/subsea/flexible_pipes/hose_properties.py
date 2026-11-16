"""Aggregate hose mass, displacement diameter and annular stiffness geometry.

Aggregate hose properties from explicit SI inputs. Units are metres, kilograms
and kg/m^3. Apparent submerged mass is reported in kg-equivalent, meaning weight
divided by gravitational acceleration; negative values indicate upward net
buoyancy. These results are not forces in newtons.

Methods:
* Existing circular areas give contents and displaced-water volumes A*L.
  Existing submerged_weight supplies the balance (dry mass + contents - rho*V).
  Its exported G is divided out, so no new gravity convention is introduced.
* Equivalent buoyancy diameter conserves volume: D_eq^2 = sum(L*D^2)/sum(L).
* Annular stiffness ratio is I(enlarged OD, ID)/I(OD, ID), using existing section
  moments. It scales bending/torsional rigidity only for unchanged moduli.

Standards named in the source: API RP 2A, 2007 (clause not stated in source);
ISO 13628-11 (clause not stated in source); OCIMF, Guide to Manufacturing and
Purchasing Hoses for Offshore Moorings, GMPHOM 2009 (clause not stated in source).
No formula-to-clause attribution or conformity is established by those names.

Inputs accept built-in int or float values, excluding booleans; other numeric
types require explicit conversion. Existing section-moment floating-point limits
are retained.

Limits and Input gaps: densities and aggregate dry mass are required inputs,
without defaults. The displacement envelope is fully immersed and the bore is
filled uniformly. Diameters describe volume, not a layered material law or drag
calibration. Equivalent diameter does not preserve local curvature or stiffness.
Applying the annular ratio to empirical axial rigidity is an unqualified modeling
convention; this module does not establish it. Buoy inertia/added mass, empirical
wind factors, their missing coefficient provenance, mooring equilibrium, hose
strength/collapse, fatigue, and manufacturer property tables remain outside scope.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
from typing import Sequence

from digitalmodel.drilling_riser.global_model.build import hydrodynamic_od_m
from digitalmodel.drilling_riser.section import cross_sectional_area, moment_of_inertia
# Generic buoyancy accepts aggregate mass; FlexiblePipeSection requires layers.
from digitalmodel.subsea.capping_stack.deployment import G, submerged_weight


def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (float, int)):
        raise ValueError(f"{name} must be a finite number")
    try:
        valid = math.isfinite(value)
    except OverflowError as exc:
        raise ValueError(f"{name} is outside the finite numeric range") from exc
    if not valid:
        raise ValueError(f"{name} must be finite")
    return value


def _nonnegative(name: str, value: float) -> None:
    if _finite(name, value) < 0:
        raise ValueError(f"{name} must be nonnegative")


def _positive(name: str, value: float) -> None:
    if _finite(name, value) <= 0:
        raise ValueError(f"{name} must be positive")


@dataclass(frozen=True)
class HoseMassInput:
    """Required SI aggregate inputs; density is never inferred from a material."""

    length_m: float
    dry_mass_kg: float
    bore_diameter_m: float
    buoyancy_diameter_m: float
    contents_density_kg_m3: float
    water_density_kg_m3: float

    def __post_init__(self) -> None:
        _positive("length_m", self.length_m)
        _nonnegative("dry_mass_kg", self.dry_mass_kg)
        _nonnegative("bore_diameter_m", self.bore_diameter_m)
        _positive("buoyancy_diameter_m", self.buoyancy_diameter_m)
        _nonnegative("contents_density_kg_m3", self.contents_density_kg_m3)
        _positive("water_density_kg_m3", self.water_density_kg_m3)
        if self.bore_diameter_m >= self.buoyancy_diameter_m:
            raise ValueError("bore diameter must be smaller than buoyancy diameter")


@dataclass(frozen=True)
class HoseMassProperties:
    """Masses in kg, linear density in kg/m, signed apparent masses in kg-equivalent."""

    dry_mass_per_length_kg_m: float
    contents_mass_kg: float
    displaced_water_mass_kg: float
    empty_submerged_mass_kg_equivalent: float
    filled_submerged_mass_kg_equivalent: float


def hose_mass_properties(data: HoseMassInput) -> HoseMassProperties:
    """Adapt known total dry mass and cylindrical volumes to existing buoyancy.

    A zero dry-mass call to submerged_weight gives -rho*V*G. Dividing by the
    same exported G recovers fluid mass without a parallel buoyancy formula.
    Empty and filled balances use that existing function in the same manner.
    """
    try:
        bore_volume = cross_sectional_area(data.bore_diameter_m, 0.0) * data.length_m
        displaced_volume = cross_sectional_area(data.buoyancy_diameter_m, 0.0) * data.length_m
        contents = -submerged_weight(0.0, bore_volume, data.contents_density_kg_m3) / G + 0.0
        displacement = -submerged_weight(0.0, displaced_volume, data.water_density_kg_m3) / G + 0.0
        empty = submerged_weight(data.dry_mass_kg, displaced_volume, data.water_density_kg_m3) / G
        filled = submerged_weight(data.dry_mass_kg + contents, displaced_volume, data.water_density_kg_m3) / G
        values = (data.dry_mass_kg / data.length_m, contents, displacement, empty, filled)
    except OverflowError as exc:
        raise ValueError("mass properties exceed the finite numeric range") from exc
    for value in values:
        _finite("mass property", value)
    return HoseMassProperties(*values)


@dataclass(frozen=True)
class DiameterSegment:
    """Positive axial length and nonnegative external displacement diameter, in m."""

    length_m: float
    buoyancy_diameter_m: float

    def __post_init__(self) -> None:
        _positive("length_m", self.length_m)
        _nonnegative("buoyancy_diameter_m", self.buoyancy_diameter_m)


def volume_equivalent_diameter(segments: Sequence[DiameterSegment]) -> float:
    """Return volume-conserving diameter in m; zero OD denotes no displacement.

    Scaled lengths and diameters evaluate the weighted root mean square without
    squaring dimensional values or overflowing the total dimensional length.
    hydrodynamic_od_m is the existing per-metre equivalent and returns MIN_OD_M
    for zero volume, while this function returns 0.0.
    """
    items = tuple(segments)
    if not items:
        raise ValueError("at least one diameter segment is required")
    length_scale = max(item.length_m for item in items)
    diameter_scale = max(item.buoyancy_diameter_m for item in items)
    if diameter_scale == 0:
        return 0.0
    # Square-root weights and hypot retain contributions that would underflow
    # if a very small length ratio or scaled diameter were squared first.
    weights = [math.sqrt(item.length_m) / math.sqrt(length_scale) for item in items]
    numerator = math.hypot(*(
        weight * (item.buoyancy_diameter_m / diameter_scale)
        for weight, item in zip(weights, items)
    ))
    # Binary scaling keeps the area representable for the existing conversion.
    # hydrodynamic_od_m(pi/4·m²/S) = m/√S, so the result is Dmax·numerator/√S = √(ΣL·D²/ΣL).
    norm_mantissa, norm_exponent = math.frexp(numerator)
    volume_per_m = cross_sectional_area(norm_mantissa, 0.0) / math.hypot(*weights) ** 2
    result = diameter_scale * math.ldexp(hydrodynamic_od_m(volume_per_m), norm_exponent)
    return _finite("equivalent diameter", result)


@dataclass(frozen=True)
class AnnularStiffnessInput:
    """Concentric diameters in m; enlarged OD cannot be below the base OD."""

    outer_diameter_m: float
    inner_diameter_m: float
    enlarged_outer_diameter_m: float

    def __post_init__(self) -> None:
        _positive("outer_diameter_m", self.outer_diameter_m)
        _nonnegative("inner_diameter_m", self.inner_diameter_m)
        _positive("enlarged_outer_diameter_m", self.enlarged_outer_diameter_m)
        if not self.inner_diameter_m < self.outer_diameter_m <= self.enlarged_outer_diameter_m:
            raise ValueError("diameters must satisfy 0 <= inner < outer <= enlarged")


def annular_stiffness_ratio(data: AnnularStiffnessInput) -> float:
    """Return dimensionless I_enlarged/I_base for unchanged elastic moduli.

    No axial-rigidity relationship, material modulus, pressure correction or
    flange flexibility is inferred from this geometric ratio.
    """
    try:
        base = moment_of_inertia(data.outer_diameter_m, data.inner_diameter_m)
        enlarged = moment_of_inertia(data.enlarged_outer_diameter_m, data.inner_diameter_m)
        _positive("base second moment", base)
        _positive("enlarged second moment", enlarged)
        return _finite("annular stiffness ratio", enlarged / base)
    except OverflowError as exc:
        raise ValueError("second moments exceed the finite numeric range") from exc
