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

Additional adapters cover reference hose properties, float masses, explicit
rotational scaling, annular bore inference and fitting stiffness transitions.
The transition scales EA and GJ by the bending-inertia ratio as an unqualified
source assumption. Rotational property transfer requires an explicit area or
second-moment basis. A flooded annulus, uniform densities and full immersion
are assumed by the inverse buoyancy calculation. These methods do not establish
strength acceptance or manufacturer equivalence.

Zero displacement diameters and solid bores are retained where supported by
existing APIs. The equivalent diameter uses the reviewed scaled kernel rather
than rejecting representable answers whose unscaled intermediate overflows.
Conflicting positive-only and overflow-rejection assertions remain strict
expected failures in the regression tests.
"""

from __future__ import annotations

from dataclasses import dataclass, fields
from math import fsum, isfinite, sqrt
from typing import Iterable, Literal, Sequence
from numbers import Real
import math
import numpy as np
from digitalmodel.cad.units import METRES_PER_UNIT
from digitalmodel.installation.pipelay.integrity import displaced_weight_per_length
from digitalmodel.subsea.capping_stack.deployment import G, submerged_weight
from digitalmodel.drilling_riser.global_model.build import hydrodynamic_od_m
from digitalmodel.subsea.connectors.section_properties import PipeSection

from digitalmodel.drilling_riser.section import cross_sectional_area, moment_of_inertia


def _check(
    value: float, name: str, *, positive: bool = False, signed: bool = False
) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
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
        """Validate supplied geometry and numeric bounds."""
        outer = _check(self.outer_diameter_m, "outer_diameter_m", positive=True)
        if _check(self.inner_diameter_m, "inner_diameter_m") >= outer:
            raise ValueError("inner_diameter_m must be smaller than outer_diameter_m")
        try:
            _check(
                cross_sectional_area(self.outer_diameter_m, self.inner_diameter_m),
                "area",
                positive=True,
            )
            _check(
                moment_of_inertia(self.outer_diameter_m, self.inner_diameter_m),
                "moment_of_inertia",
                positive=True,
            )
        except OverflowError as exc:
            raise ValueError("section properties exceed representable range") from exc

    @property
    def pipe_section(self) -> PipeSection:
        """Return the shared annular geometry kernel, in metres."""
        return PipeSection(
            self.outer_diameter_m, (self.outer_diameter_m - self.inner_diameter_m) / 2
        )


@dataclass(frozen=True, init=False)
class DiameterSegment:
    """One constant-diameter length of a hose profile."""

    length_m: float
    outer_diameter_m: float

    def __init__(
        self,
        length_m: float,
        outer_diameter_m: float | None = None,
        *,
        buoyancy_diameter_m: float | None = None,
    ) -> None:
        """Accept either public diameter name, in metres."""
        if outer_diameter_m is not None and buoyancy_diameter_m is not None:
            raise ValueError("supply only one diameter name")
        diameter = (
            outer_diameter_m if outer_diameter_m is not None else buoyancy_diameter_m
        )
        _check(length_m, "length_m", positive=True)
        if diameter is None:
            raise ValueError("a diameter is required")
        _check(diameter, "outer_diameter_m")
        object.__setattr__(self, "length_m", length_m)
        object.__setattr__(self, "outer_diameter_m", diameter)

    @property
    def buoyancy_diameter_m(self) -> float:
        """Return the displacement diameter under its alternate SI name."""
        return self.outer_diameter_m


@dataclass(frozen=True)
class EquivalentDiameterResult:
    """Total profile length and equivalent diameter in metres."""
    total_length_m: float
    diameter_m: float


def equivalent_buoyancy_diameter(
    segments: Sequence[DiameterSegment],
) -> EquivalentDiameterResult:
    """Return sum(L) and sqrt(sum(L*D**2)/sum(L)) for a nonempty profile."""
    items = tuple(segments)
    if not items or any(not isinstance(s, DiameterSegment) for s in items):
        raise ValueError("at least one DiameterSegment is required")
    total = total_hose_length_m(items)
    return EquivalentDiameterResult(total, volume_equivalent_diameter(items))


@dataclass(frozen=True)
class HoseMassInput:
    """Total dry mass over the length; bore and buoyancy (outer) diameters."""

    length_m: float
    dry_mass_kg: float
    bore_diameter_m: float
    buoyancy_diameter_m: float
    contents_density_kg_m3: float
    water_density_kg_m3: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        _check(self.length_m, "length_m", positive=True)
        for name in ("dry_mass_kg", "bore_diameter_m", "contents_density_kg_m3"):
            _check(getattr(self, name), name)
        _check(self.buoyancy_diameter_m, "buoyancy_diameter_m", positive=True)
        _check(self.water_density_kg_m3, "water_density_kg_m3", positive=True)
        if self.bore_diameter_m >= self.buoyancy_diameter_m:
            raise ValueError("bore diameter must be smaller than buoyancy diameter")


@dataclass(frozen=True)
class HoseMassResult:
    """Masses in kg; submerged values are signed (negative is net uplift)."""

    dry_mass_per_length_kg_m: float
    contents_mass_kg: float
    displaced_mass_kg: float
    empty_submerged_mass_kg: float
    filled_submerged_mass_kg: float

    @property
    def submerged_mass_kg(self) -> float:
        """Return the signed filled submerged mass in kilograms."""
        return self.filled_submerged_mass_kg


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
        dry / length,
        contents,
        displaced,
        dry - displaced,
        _check(dry + contents - displaced, "filled_submerged_mass_kg", signed=True),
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
    """Dimensionless geometric ratio and transferred property."""
    ratio: float
    value: float


def scale_annular_property(data: PropertyScaleInput) -> PropertyScaleResult:
    """Return the A or I ratio of target to reference and the scaled property."""
    value = _check(data.reference_value, "reference_value")
    if not isinstance(data.reference, AnnularSection) or not isinstance(
        data.target, AnnularSection
    ):
        raise ValueError("reference and target must be AnnularSection")
    if data.basis not in ("area", "second_moment"):
        raise ValueError("basis must be 'area' or 'second_moment'")
    kernel = cross_sectional_area if data.basis == "area" else moment_of_inertia
    try:
        ratio = kernel(
            data.target.outer_diameter_m, data.target.inner_diameter_m
        ) / kernel(data.reference.outer_diameter_m, data.reference.inner_diameter_m)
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


@dataclass(frozen=True, init=False)
class BendRadiusInput:
    """Selected diameter in metres and dimensionless bend ratio."""
    diameter_m: float
    radius_to_diameter_ratio: float

    def __init__(self, diameter_m: float, radius_to_diameter_ratio: float | None = None,
                 *, radius_to_diameter_dimensionless: float | None = None) -> None:
        """Accept either reviewed name for the required dimensionless ratio."""
        if radius_to_diameter_ratio is not None and radius_to_diameter_dimensionless is not None:
            raise ValueError("supply only one bend ratio name")
        ratio = (radius_to_diameter_ratio if radius_to_diameter_ratio is not None
                 else radius_to_diameter_dimensionless)
        if ratio is None:
            raise TypeError("a bend radius ratio is required")
        _check(diameter_m, "diameter_m", positive=True)
        _check(ratio, "radius_to_diameter_ratio", positive=True)
        object.__setattr__(self, "diameter_m", diameter_m)
        object.__setattr__(self, "radius_to_diameter_ratio", ratio)

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        _check(self.diameter_m, "diameter_m", positive=True)
        _check(self.radius_to_diameter_ratio, "radius_to_diameter_ratio", positive=True)

    @property
    def radius_to_diameter_dimensionless(self) -> float:
        """Return the supplied dimensionless bend radius ratio."""
        return self.radius_to_diameter_ratio


def minimum_bend_radius(data: BendRadiusInput) -> float:
    """Return diameter * supplied radius-to-diameter ratio, in m."""
    diameter = _check(data.diameter_m, "diameter_m", positive=True)
    ratio = _check(
        data.radius_to_diameter_ratio, "radius_to_diameter_ratio", positive=True
    )
    return _check(diameter * ratio, "minimum_bend_radius_m")


@dataclass(frozen=True)
class FloatMassInput:
    """Float displaced volume, signed net buoyancy as a mass, water density."""

    volume_m3: float
    net_buoyancy_mass_kg: float
    water_density_kg_m3: float


@dataclass(frozen=True)
class FloatMassResult:
    """Displaced fluid mass and inferred dry mass, in kilograms."""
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
    loaded = _check(data.dry_mass_per_length_kg_m, "dry_mass_per_length_kg_m") + _check(
        data.contents_mass_per_length_kg_m, "contents_mass_per_length_kg_m"
    )
    reserve = _check(data.reserve_ratio, "reserve_ratio")
    return _check(
        (1 + reserve) * loaded, "displaced_mass_per_length_kg_m", positive=True
    )


@dataclass(frozen=True)
class AnnularGeometry:
    """Circular outer and bore diameters in m; a zero bore is permitted."""

    outer_diameter_m: float
    inner_diameter_m: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        _check(self.outer_diameter_m, "outer_diameter_m", positive=True)
        _check(self.inner_diameter_m, "inner_diameter_m")
        if self.inner_diameter_m >= self.outer_diameter_m:
            raise ValueError("inner_diameter_m must be smaller than outer_diameter_m")


@dataclass(frozen=True)
class HoseReferenceProperties:
    """Effective properties for a specified geometry and supplied pressure states."""

    geometry: AnnularGeometry
    bending_empty_n_m2: float
    bending_pressurized_n_m2: float
    torsional_n_m2: float
    axial_empty_n: float
    axial_pressurized_n: float
    breaking_strength_n: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        if not isinstance(self.geometry, AnnularGeometry):
            raise ValueError("geometry must be AnnularGeometry")
        for field in fields(self):
            if field.name != "geometry":
                _check(getattr(self, field.name), field.name, positive=True)


@dataclass(frozen=True)
class SubmergedHoseInput:
    """Dry assembly mass, full length, effective geometry and two fluid densities."""

    length_m: float
    dry_mass_kg: float
    geometry: AnnularGeometry
    internal_density_kg_m3: float
    external_density_kg_m3: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        _check(self.length_m, "length_m", positive=True)
        _check(self.dry_mass_kg, "dry_mass_kg")
        if not isinstance(self.geometry, AnnularGeometry):
            raise ValueError("geometry must be AnnularGeometry")
        _check(self.internal_density_kg_m3, "internal_density_kg_m3")
        _check(self.external_density_kg_m3, "external_density_kg_m3")


@dataclass(frozen=True)
class SubmergedHoseMass:
    """Mass quantities in kg, except dry mass per unit length in kg/m."""

    dry_mass_per_length_kg_m: float
    internal_fluid_mass_kg: float
    displaced_fluid_mass_kg: float
    submerged_mass_kg: float


@dataclass(frozen=True)
class FloatBuoyancyInput:
    """Displaced volume, signed net buoyancy mass-equivalent and water density."""

    volume_m3: float
    net_buoyancy_mass_kg: float
    water_density_kg_m3: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        _check(self.volume_m3, "volume_m3", positive=True)
        _check(self.net_buoyancy_mass_kg, "net_buoyancy_mass_kg", signed=True)
        _check(self.water_density_kg_m3, "water_density_kg_m3", positive=True)
        displaced = self.volume_m3 * self.water_density_kg_m3
        _check(displaced, "displaced_fluid_mass_kg", signed=True)
        if self.net_buoyancy_mass_kg > displaced:
            raise ValueError("net buoyancy would imply a negative dry mass")


@dataclass(frozen=True)
class FloatMass:
    """Displaced-fluid and inferred dry masses in kg."""

    displaced_fluid_mass_kg: float
    dry_mass_kg: float


def feet_to_metres(length_ft: float) -> float:
    """Convert a nonnegative length using exactly 0.3048 m per foot."""
    _check(length_ft, "length_ft")
    return length_ft * METRES_PER_UNIT["ft"]


def millimetres_to_metres(diameter_mm: float) -> float:
    """Convert a nonnegative diameter using exactly 1000 mm per metre."""
    _check(diameter_mm, "diameter_mm")
    return diameter_mm * METRES_PER_UNIT["mm"]


def total_hose_length_m(segments: Sequence[DiameterSegment]) -> float:
    """Return sum(L_i) in m for a nonempty piecewise profile."""
    if not segments:
        raise ValueError("at least one diameter segment is required")
    if any((not isinstance(segment, DiameterSegment) for segment in segments)):
        raise ValueError("segments must contain DiameterSegment records")
    total = fsum((segment.length_m for segment in segments))
    _check(total, "total_hose_length_m", positive=True)
    return total


def _annular_power(geometry: AnnularGeometry, power: int) -> float:
    if power not in (2, 4):
        raise ValueError("power must be 2 or 4")
    outer, inner = (geometry.outer_diameter_m, geometry.inner_diameter_m)
    area_term = (outer - inner) * (outer + inner)
    return area_term if power == 2 else area_term * (outer**2 + inner**2)


def scale_hose_properties(
    reference: HoseReferenceProperties, geometry: AnnularGeometry
) -> HoseReferenceProperties:
    """Scale bending/torsion by annular fourth powers; axial/strength by squares.

    The common pi/64, pi/32 and pi/4 factors cancel in the respective
    section-property ratios. This is a reference scaling assumption, not
    a new material model or a standard acceptance check.
    """
    if not isinstance(geometry, AnnularGeometry):
        raise ValueError("geometry must be AnnularGeometry")
    area_ratio = _annular_power(geometry, 2) / _annular_power(reference.geometry, 2)
    inertia_ratio = _annular_power(geometry, 4) / _annular_power(reference.geometry, 4)
    return HoseReferenceProperties(
        geometry=geometry,
        bending_empty_n_m2=reference.bending_empty_n_m2 * inertia_ratio,
        bending_pressurized_n_m2=reference.bending_pressurized_n_m2 * inertia_ratio,
        torsional_n_m2=reference.torsional_n_m2 * inertia_ratio,
        axial_empty_n=reference.axial_empty_n * area_ratio,
        axial_pressurized_n=reference.axial_pressurized_n * area_ratio,
        breaking_strength_n=reference.breaking_strength_n * area_ratio,
    )


def minimum_bend_radius_m(inputs: BendRadiusInput) -> float:
    """Return selected diameter times the supplied radius/diameter ratio, in m."""
    radius = inputs.diameter_m * inputs.radius_to_diameter_dimensionless
    _check(radius, "minimum_bend_radius_m", positive=True)
    return radius


def compute_submerged_hose_mass(inputs: SubmergedHoseInput) -> SubmergedHoseMass:
    """Adapt circular displacement to contents/external masses and their balance."""
    geometry = inputs.geometry
    fluid = (
        displaced_weight_per_length(
            geometry.inner_diameter_m, inputs.internal_density_kg_m3, gravity=1.0
        )
        * inputs.length_m
    )
    displaced = (
        displaced_weight_per_length(
            geometry.outer_diameter_m, inputs.external_density_kg_m3, gravity=1.0
        )
        * inputs.length_m
    )
    result = SubmergedHoseMass(
        dry_mass_per_length_kg_m=inputs.dry_mass_kg / inputs.length_m,
        internal_fluid_mass_kg=fluid,
        displaced_fluid_mass_kg=displaced,
        submerged_mass_kg=inputs.dry_mass_kg + fluid - displaced,
    )
    for field in fields(result):
        _check(getattr(result, field.name), field.name, signed=True)
    return result


def compute_float_mass(inputs: FloatBuoyancyInput) -> FloatMass:
    """Return rho*V and rho*V - net buoyancy mass-equivalent, both in kg."""
    displaced = inputs.water_density_kg_m3 * inputs.volume_m3
    dry = displaced - inputs.net_buoyancy_mass_kg
    _check(dry, "dry_mass_kg", signed=True)
    return FloatMass(displaced, dry)


@dataclass(frozen=True)
class HoseMassProperties:
    """Masses in kg, linear density in kg/m, signed apparent masses in kg-equivalent."""

    dry_mass_per_length_kg_m: float
    contents_mass_kg: float
    displaced_water_mass_kg: float
    empty_submerged_mass_kg_equivalent: float
    filled_submerged_mass_kg_equivalent: float

    @property
    def displaced_mass_kg(self) -> float:
        """Return displaced water mass under the alternate output name."""
        return self.displaced_water_mass_kg

    @property
    def submerged_mass_kg(self) -> float:
        """Return signed filled submerged mass in kilograms."""
        return self.filled_submerged_mass_kg_equivalent

    @property
    def empty_submerged_mass_kg(self) -> float:
        """Return signed empty submerged mass in kilograms."""
        return self.empty_submerged_mass_kg_equivalent


def hose_mass_properties(data: HoseMassInput) -> HoseMassProperties:
    """Adapt known total dry mass and cylindrical volumes to existing buoyancy.

    A zero dry-mass call to submerged_weight gives -rho*V*G. Dividing by the
    same exported G recovers fluid mass without a parallel buoyancy formula.
    Empty and filled balances use that existing function in the same manner.
    """
    try:
        bore_volume = cross_sectional_area(data.bore_diameter_m, 0.0) * data.length_m
        displaced_volume = (
            cross_sectional_area(data.buoyancy_diameter_m, 0.0) * data.length_m
        )
        contents = (
            -submerged_weight(0.0, bore_volume, data.contents_density_kg_m3) / G + 0.0
        )
        displacement = (
            -submerged_weight(0.0, displaced_volume, data.water_density_kg_m3) / G + 0.0
        )
        empty = (
            submerged_weight(
                data.dry_mass_kg, displaced_volume, data.water_density_kg_m3
            )
            / G
        )
        filled = (
            submerged_weight(
                data.dry_mass_kg + contents, displaced_volume, data.water_density_kg_m3
            )
            / G
        )
        values = (
            data.dry_mass_kg / data.length_m,
            contents,
            displacement,
            empty,
            filled,
        )
    except OverflowError as exc:
        raise ValueError("mass properties exceed the finite numeric range") from exc
    for value in values:
        _check(value, "mass property", signed=True)
    return HoseMassProperties(*values)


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
    length_scale = max((item.length_m for item in items))
    diameter_scale = max((item.buoyancy_diameter_m for item in items))
    if diameter_scale == 0:
        return 0.0
    weights = [math.sqrt(item.length_m) / math.sqrt(length_scale) for item in items]
    numerator = math.hypot(
        *(
            weight * (item.buoyancy_diameter_m / diameter_scale)
            for weight, item in zip(weights, items)
        )
    )
    norm_mantissa, norm_exponent = math.frexp(numerator)
    volume_per_m = cross_sectional_area(norm_mantissa, 0.0) / math.hypot(*weights) ** 2
    result = diameter_scale * math.ldexp(hydrodynamic_od_m(volume_per_m), norm_exponent)
    return _check(result, "equivalent diameter", signed=True)


@dataclass(frozen=True)
class AnnularStiffnessInput:
    """Concentric diameters in m; enlarged OD cannot be below the base OD."""

    outer_diameter_m: float
    inner_diameter_m: float
    enlarged_outer_diameter_m: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        _check(self.outer_diameter_m, "outer_diameter_m", positive=True)
        _check(self.inner_diameter_m, "inner_diameter_m")
        _check(
            self.enlarged_outer_diameter_m, "enlarged_outer_diameter_m", positive=True
        )
        if (
            not self.inner_diameter_m
            < self.outer_diameter_m
            <= self.enlarged_outer_diameter_m
        ):
            raise ValueError("diameters must satisfy 0 <= inner < outer <= enlarged")


def annular_stiffness_ratio(data: AnnularStiffnessInput) -> float:
    """Return dimensionless I_enlarged/I_base for unchanged elastic moduli.

    No axial-rigidity relationship, material modulus, pressure correction or
    flange flexibility is inferred from this geometric ratio.
    """
    try:
        base = moment_of_inertia(data.outer_diameter_m, data.inner_diameter_m)
        enlarged = moment_of_inertia(
            data.enlarged_outer_diameter_m, data.inner_diameter_m
        )
        _check(base, "base second moment", positive=True)
        _check(enlarged, "enlarged second moment", positive=True)
        return _check(enlarged / base, "annular stiffness ratio", signed=True)
    except OverflowError as exc:
        raise ValueError("second moments exceed the finite numeric range") from exc


@dataclass(frozen=True)
class HoseStiffness:
    """Supplied nonnegative EI, EA and GJ; pressure state is caller-selected."""

    bending_stiffness_n_m2: float
    axial_stiffness_n: float
    torsional_stiffness_n_m2: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        for field in fields(self):
            _check(getattr(self, field.name), field.name)


def flange_stiffness_ratio(
    flange_diameter_m: float, body_diameter_m: float, bore_diameter_m: float
) -> float:
    """Return (D_flange**4 - d**4)/(D_body**4 - d**4) via existing annular I.

    A common bore and unchanged effective modulus are assumed. This factor
    determines bending scaling only; extending it to EA/GJ requires the source
    modelling assumption described in the module Input gaps.
    """
    for name, value in (
        ("flange_diameter_m", flange_diameter_m),
        ("body_diameter_m", body_diameter_m),
        ("bore_diameter_m", bore_diameter_m),
    ):
        _check(value, name, positive=True)
    if min(flange_diameter_m, body_diameter_m) <= bore_diameter_m:
        raise ValueError("body and flange diameters must exceed bore_diameter_m")
    return moment_of_inertia(flange_diameter_m, bore_diameter_m) / moment_of_inertia(
        body_diameter_m, bore_diameter_m
    )


def flange_transition_stiffness(
    base: HoseStiffness,
    ratio_dimensionless: float,
    station_fraction_dimensionless: float,
) -> HoseStiffness:
    """Interpolate each stiffness from base to base*ratio without extrapolation.

    fraction=0 returns the body; fraction=1 returns the fitting. The caller
    supplies each transition station. Uniform EA/GJ scaling is an unqualified
    source assumption, as documented under Input gaps; it is not a strength check.
    """
    _check(ratio_dimensionless, "ratio_dimensionless", positive=True)
    _check(station_fraction_dimensionless, "station_fraction_dimensionless")
    if station_fraction_dimensionless > 1:
        raise ValueError("station_fraction_dimensionless must be in [0, 1]")
    return HoseStiffness(
        *(
            float(
                np.interp(
                    station_fraction_dimensionless,
                    (0.0, 1.0),
                    (
                        getattr(base, field.name),
                        getattr(base, field.name) * ratio_dimensionless,
                    ),
                )
            )
            for field in fields(base)
        )
    )


def _positive_result(value: float) -> float:
    _check(value, "calculated result", positive=True, signed=True)
    return value


@dataclass(frozen=True)
class HoseSegment:
    """Uniform cylindrical envelope; positive length and diameter in metres."""

    length_m: float
    outer_diameter_m: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        _check(self.length_m, "length_m", positive=True, signed=True)
        _check(self.outer_diameter_m, "outer_diameter_m", positive=True, signed=True)


@dataclass(frozen=True)
class ForceReference:
    """Measured axial rigidity or breaking force in N at a reference section."""

    value_n: float
    section: AnnularSection

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        _check(self.value_n, "value_n", positive=True, signed=True)
        if not isinstance(self.section, AnnularSection):
            raise ValueError("section must be an AnnularSection")


@dataclass(frozen=True)
class RigidityReference:
    """Measured bending or torsional rigidity in N·m² at a reference section."""

    value_n_m2: float
    section: AnnularSection

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        _check(self.value_n_m2, "value_n_m2", positive=True, signed=True)
        if not isinstance(self.section, AnnularSection):
            raise ValueError("section must be an AnnularSection")


def scale_force_property_n(reference: ForceReference, target: AnnularSection) -> float:
    """Return reference force * A_target/A_reference, using existing annular areas.

    This transfers either EA or a breaking-force reference; it does not compute
    a strength allowable or establish equivalent construction behavior.
    """
    if not isinstance(reference, ForceReference) or not isinstance(
        target, AnnularSection
    ):
        raise ValueError(
            "reference and target must be ForceReference and AnnularSection"
        )
    ratio = target.pipe_section.area / reference.section.pipe_section.area
    return _positive_result(reference.value_n * ratio)


def scale_rotational_rigidity_n_m2(
    reference: RigidityReference,
    target: AnnularSection,
    *,
    basis: Literal["area", "second_moment"],
) -> float:
    """Scale a reference EI or GJ by A/A_ref or I/I_ref, as explicitly requested.

    The second-moment ratio is (OD⁴-ID⁴)/(OD_ref⁴-ID_ref⁴); the polar-moment
    multiplier cancels for circular torsional sections. Area scales with the
    squared diameters instead. No basis is inferred from the property name.
    """
    if not isinstance(reference, RigidityReference) or not isinstance(
        target, AnnularSection
    ):
        raise ValueError(
            "reference and target must be RigidityReference and AnnularSection"
        )
    if basis not in ("area", "second_moment"):
        raise ValueError("basis must be 'area' or 'second_moment'")
    attribute = "area" if basis == "area" else "moment_of_inertia"
    ratio = getattr(target.pipe_section, attribute) / getattr(
        reference.section.pipe_section, attribute
    )
    return _positive_result(reference.value_n_m2 * ratio)


@dataclass(frozen=True)
class BuoyancyRequirement:
    """Linear loaded masses, external fluid density and reserve/loaded-mass ratio."""

    dry_mass_per_length_kg_m: float
    content_mass_per_length_kg_m: float
    fluid_density_kg_m3: float
    reserve_ratio_1: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        for name in (
            "dry_mass_per_length_kg_m",
            "content_mass_per_length_kg_m",
            "reserve_ratio_1",
        ):
            value = getattr(self, name)
            _check(value, name, signed=True)
            if value < 0:
                raise ValueError(f"{name} must be nonnegative")
        _check(
            self.fluid_density_kg_m3, "fluid_density_kg_m3", positive=True, signed=True
        )
        if self.dry_mass_per_length_kg_m == self.content_mass_per_length_kg_m == 0:
            raise ValueError("loaded mass must be positive")


def required_displaced_mass_kg_m(inputs: BuoyancyRequirement) -> float:
    """Return (1+reserve_ratio)*(dry mass + content mass) in kg/m."""
    loaded = inputs.dry_mass_per_length_kg_m + inputs.content_mass_per_length_kg_m
    return _positive_result((1 + inputs.reserve_ratio_1) * loaded)


def required_buoyancy_diameter_m(inputs: BuoyancyRequirement) -> float:
    """Solve rho*pi*D²/4 = required displaced mass per length for circular D.

    Delegate to hydrodynamic_od_m after validating positive finite volume;
    its nonpositive-volume clamp is excluded by this adapter.
    """
    from digitalmodel.drilling_riser.global_model.build import hydrodynamic_od_m

    mass = required_displaced_mass_kg_m(inputs)
    volume = _positive_result(mass / inputs.fluid_density_kg_m3)
    return _positive_result(hydrodynamic_od_m(volume))


@dataclass(frozen=True)
class ImmersedComponent:
    """Uniform flooded annulus: total masses and external fluid density, in SI.

    Apparent mass is signed submerged force divided by gravity. The annulus
    assumption excludes closed voids, attached floats and varying cross-sections.
    """

    outer_diameter_m: float
    length_m: float
    mass_in_air_kg: float
    apparent_mass_in_fluid_kg: float
    fluid_density_kg_m3: float

    def __post_init__(self) -> None:
        """Validate supplied geometry and numeric bounds."""
        for name in (
            "outer_diameter_m",
            "length_m",
            "mass_in_air_kg",
            "fluid_density_kg_m3",
        ):
            _check(getattr(self, name), name, positive=True, signed=True)
        _check(self.apparent_mass_in_fluid_kg, "apparent_mass_in_fluid_kg", signed=True)
        if self.apparent_mass_in_fluid_kg >= self.mass_in_air_kg:
            raise ValueError("displaced mass must be positive")


def equivalent_annular_bore_m(inputs: ImmersedComponent) -> float:
    """Solve ID² = OD² - 4*(mass_air-mass_submerged)/(rho*pi*L).

    Length is required because the masses are totals. A solved bore outside
    (0, OD) is incompatible with the assumed flooded annular geometry.
    """
    try:
        displaced_mass = inputs.mass_in_air_kg - inputs.apparent_mass_in_fluid_kg
        _positive_result(displaced_mass)
        outer_squared = _positive_result(inputs.outer_diameter_m**2)
        denominator = _positive_result(
            inputs.fluid_density_kg_m3 * math.pi * inputs.length_m
        )
        bore_squared = outer_squared - 4 * displaced_mass / denominator
        _positive_result(bore_squared)
        if bore_squared >= outer_squared:
            raise ValueError("displacement cannot be resolved within outer diameter")
        bore = _positive_result(math.sqrt(bore_squared))
        if bore >= inputs.outer_diameter_m:
            raise ValueError("bore cannot be resolved below outer diameter")
        return bore
    except OverflowError as exc:
        raise ValueError("equivalent bore exceeds representable range") from exc


def equivalent_buoyancy_diameter_m(
    segments: Iterable[DiameterSegment | HoseSegment],
) -> float:
    """Return the volume-equivalent diameter in metres using one shared kernel."""
    items = tuple(segments)
    if not items or any(
        not isinstance(s, (DiameterSegment, HoseSegment)) for s in items
    ):
        raise ValueError("at least one diameter segment is required")
    return volume_equivalent_diameter(
        tuple(DiameterSegment(s.length_m, s.outer_diameter_m) for s in items)
    )
