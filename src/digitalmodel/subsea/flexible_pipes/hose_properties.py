"""Hose equivalent diameter, mass balance, property transfer and buoyancy sizing.

Method from a legacy engineering workbook, generalised. All quantities are SI:
lengths m, masses kg, linear masses kg/m, densities kg/m3, axial forces N and
rotational rigidities N*m2. Ratios are dimensionless. Convert at the boundary
with ``digitalmodel.common.units`` or ``digitalmodel.units``.

Formula blocks, one function each:

* ``equivalent_buoyancy_diameter``: D_eq = sqrt(sum(L_i*D_i**2) / sum(L_i)),
  which preserves the displaced volume of a piecewise cylindrical profile.
* ``hose_mass``: contents = rho_c*pi*d**2/4*L, displaced = rho_w*pi*D**2/4*L;
  empty submerged = dry - displaced; filled = dry + contents - displaced.
  Submerged values are signed masses (weight / g); negative means net uplift.
* ``scale_annular_property``: value * A/A_ref (area basis, pi*(D**2-d**2)/4)
  or value * I/I_ref (second-moment basis, pi*(D**4-d**4)/64). The basis is
  a required choice; it is not inferred from the property.
* ``transition_property``: body value * (1 + (ratio - 1)*f), linear over a
  supplied station fraction f in [0, 1] from the hose body to the fitting.
* ``minimum_bend_radius``: diameter * supplied radius-to-diameter ratio.
* ``float_mass``: displaced = rho*V; dry = rho*V - net buoyancy (as a mass).
* ``required_displaced_mass``: displaced mass per length = (1 + reserve)*
  (dry + contents). The diameter that supplies it is left to the caller
  (``drilling_riser.global_model.build.hydrodynamic_od_m`` for a circle).

Areas and second moments reuse ``drilling_riser.section``.

Standards named in the source: ISO 13628-11, Flexible Pipe Systems for Subsea
and Marine Applications; OCIMF, Guide to Manufacturing and Purchasing Hoses for
Offshore Moorings, GMPHOM 2009. For each: clause not stated in source. No
formula is attributed to a clause and no compliance is computed.

Limits: full immersion, uniform contents and water densities, and end hardware
included in the supplied dry mass. The equivalent diameter preserves volume,
not drag or local stiffness. Transferring a reference property by area or
second moment assumes unchanged effective material behaviour; it is not a
constitutive model or a strength check. Every density, reserve, ratio and
reference property is a required input with no default.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import fsum, isfinite, sqrt
from typing import Literal, Sequence

from digitalmodel.drilling_riser.section import cross_sectional_area, moment_of_inertia


def _check(value: float, name: str, *, positive: bool = False, signed: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite number")
    try:
        number = float(value)
    except OverflowError as exc:
        raise ValueError(f"{name} must be a finite number") from exc
    if not isfinite(number):
        raise ValueError(f"{name} must be a finite number")
    if positive and number <= 0:
        raise ValueError(f"{name} must be positive")
    if not signed and number < 0:
        raise ValueError(f"{name} must be nonnegative")
    return number


@dataclass(frozen=True)
class AnnularSection:
    """Concentric circular section; a zero inner diameter is a solid section."""

    outer_diameter_m: float
    inner_diameter_m: float

    def __post_init__(self) -> None:
        outer = _check(self.outer_diameter_m, "outer_diameter_m", positive=True)
        if _check(self.inner_diameter_m, "inner_diameter_m") >= outer:
            raise ValueError("inner_diameter_m must be smaller than outer_diameter_m")


@dataclass(frozen=True)
class DiameterSegment:
    """One constant-diameter length of a hose profile."""

    length_m: float
    outer_diameter_m: float

    def __post_init__(self) -> None:
        _check(self.length_m, "length_m", positive=True)
        _check(self.outer_diameter_m, "outer_diameter_m")


@dataclass(frozen=True)
class EquivalentDiameterResult:
    total_length_m: float
    diameter_m: float


def equivalent_buoyancy_diameter(segments: Sequence[DiameterSegment]) -> EquivalentDiameterResult:
    """Return sum(L) and sqrt(sum(L*D**2)/sum(L)) for a nonempty profile."""
    items = tuple(segments)
    if not items or any(not isinstance(s, DiameterSegment) for s in items):
        raise ValueError("at least one DiameterSegment is required")
    total = _check(fsum(s.length_m for s in items), "total_length_m", positive=True)
    try:
        mean_square = fsum(s.length_m * s.outer_diameter_m**2 for s in items) / total
    except OverflowError as exc:
        raise ValueError("equivalent diameter exceeds the numeric range") from exc
    return EquivalentDiameterResult(total, _check(sqrt(_check(mean_square, "mean_square_m2")), "diameter_m"))


@dataclass(frozen=True)
class HoseMassInput:
    """Total dry mass over the length; bore and buoyancy (outer) diameters."""

    length_m: float
    dry_mass_kg: float
    bore_diameter_m: float
    buoyancy_diameter_m: float
    contents_density_kg_m3: float
    water_density_kg_m3: float


@dataclass(frozen=True)
class HoseMassResult:
    """Masses in kg; submerged values are signed (negative is net uplift)."""

    dry_mass_per_length_kg_m: float
    contents_mass_kg: float
    displaced_mass_kg: float
    empty_submerged_mass_kg: float
    filled_submerged_mass_kg: float


def hose_mass(data: HoseMassInput) -> HoseMassResult:
    """Return contents, displaced and submerged masses of a fully immersed hose."""
    length = _check(data.length_m, "length_m", positive=True)
    dry = _check(data.dry_mass_kg, "dry_mass_kg")
    section = AnnularSection(data.buoyancy_diameter_m, data.bore_diameter_m)
    rho_c = _check(data.contents_density_kg_m3, "contents_density_kg_m3")
    rho_w = _check(data.water_density_kg_m3, "water_density_kg_m3", positive=True)
    try:
        contents = rho_c * cross_sectional_area(section.inner_diameter_m, 0.0) * length
        displaced = rho_w * cross_sectional_area(section.outer_diameter_m, 0.0) * length
    except OverflowError as exc:
        raise ValueError("hose masses exceed the numeric range") from exc
    contents = _check(contents, "contents_mass_kg")
    displaced = _check(displaced, "displaced_mass_kg")
    return HoseMassResult(
        dry / length, contents, displaced,
        dry - displaced, _check(dry + contents - displaced, "filled_submerged_mass_kg", signed=True),
    )


PropertyBasis = Literal["area", "second_moment"]


@dataclass(frozen=True)
class PropertyScaleInput:
    """Reference property (any unit) at a reference section, moved to a target."""

    reference_value: float
    reference: AnnularSection
    target: AnnularSection
    basis: PropertyBasis


@dataclass(frozen=True)
class PropertyScaleResult:
    ratio: float
    value: float


def scale_annular_property(data: PropertyScaleInput) -> PropertyScaleResult:
    """Return the A or I ratio of target to reference and the scaled property."""
    value = _check(data.reference_value, "reference_value")
    if not isinstance(data.reference, AnnularSection) or not isinstance(data.target, AnnularSection):
        raise ValueError("reference and target must be AnnularSection")
    if data.basis not in ("area", "second_moment"):
        raise ValueError("basis must be 'area' or 'second_moment'")
    kernel = cross_sectional_area if data.basis == "area" else moment_of_inertia
    try:
        ratio = (kernel(data.target.outer_diameter_m, data.target.inner_diameter_m)
                 / kernel(data.reference.outer_diameter_m, data.reference.inner_diameter_m))
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("section ratio is outside the numeric range") from exc
    ratio = _check(ratio, "ratio", positive=True)
    return PropertyScaleResult(ratio, _check(value * ratio, "value"))


@dataclass(frozen=True)
class TransitionInput:
    """Body property, fitting/body ratio and station fraction (0 body, 1 fitting)."""

    body_value: float
    fitting_ratio: float
    station_fraction: float


def transition_property(data: TransitionInput) -> float:
    """Return body * (1 + (ratio - 1) * fraction), linear between body and fitting."""
    body = _check(data.body_value, "body_value")
    ratio = _check(data.fitting_ratio, "fitting_ratio", positive=True)
    fraction = _check(data.station_fraction, "station_fraction")
    if fraction > 1:
        raise ValueError("station_fraction must be in [0, 1]")
    return _check(body + fraction * (body * ratio - body), "transition_value")


@dataclass(frozen=True)
class BendRadiusInput:
    diameter_m: float
    radius_to_diameter_ratio: float


def minimum_bend_radius(data: BendRadiusInput) -> float:
    """Return diameter * supplied radius-to-diameter ratio, in m."""
    diameter = _check(data.diameter_m, "diameter_m", positive=True)
    ratio = _check(data.radius_to_diameter_ratio, "radius_to_diameter_ratio", positive=True)
    return _check(diameter * ratio, "minimum_bend_radius_m")


@dataclass(frozen=True)
class FloatMassInput:
    """Float displaced volume, signed net buoyancy as a mass, water density."""

    volume_m3: float
    net_buoyancy_mass_kg: float
    water_density_kg_m3: float


@dataclass(frozen=True)
class FloatMassResult:
    displaced_mass_kg: float
    dry_mass_kg: float


def float_mass(data: FloatMassInput) -> FloatMassResult:
    """Return rho*V and the dry mass rho*V - net buoyancy, both in kg."""
    volume = _check(data.volume_m3, "volume_m3", positive=True)
    net = _check(data.net_buoyancy_mass_kg, "net_buoyancy_mass_kg", signed=True)
    rho = _check(data.water_density_kg_m3, "water_density_kg_m3", positive=True)
    displaced = _check(rho * volume, "displaced_mass_kg")
    dry = displaced - net
    if dry < 0:
        raise ValueError("net buoyancy exceeds displacement: negative dry mass")
    return FloatMassResult(displaced, _check(dry, "dry_mass_kg"))


@dataclass(frozen=True)
class BuoyancyRequirementInput:
    """Linear masses and the reserve as a fraction of the loaded mass."""

    dry_mass_per_length_kg_m: float
    contents_mass_per_length_kg_m: float
    reserve_ratio: float


def required_displaced_mass(data: BuoyancyRequirementInput) -> float:
    """Return (1 + reserve)*(dry + contents), the displaced mass per length in kg/m."""
    loaded = (_check(data.dry_mass_per_length_kg_m, "dry_mass_per_length_kg_m")
              + _check(data.contents_mass_per_length_kg_m, "contents_mass_per_length_kg_m"))
    reserve = _check(data.reserve_ratio, "reserve_ratio")
    return _check((1 + reserve) * loaded, "displaced_mass_per_length_kg_m", positive=True)
