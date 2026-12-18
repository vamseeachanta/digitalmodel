# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Anode catalogue schema, loader and exhaustive catalogue selection.

The packaged catalogue combines commercial block dimensions with illustrative
prices. Supply a project YAML file for design-specific sizes and costs.
"""

from __future__ import annotations

import math
from enum import Enum
from pathlib import Path
from typing import Annotated, Any, Literal

from pydantic import (
    BaseModel,
    ConfigDict,
    Field,
    TypeAdapter,
    field_validator,
    model_validator,
)

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection._edition import Edition
from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeType,
    depleted_equivalent_radius,
)
from digitalmodel.cathodic_protection.b401_anode_families import (
    AnodeFamily,
    FamilyDemand,
    design_anode_family,
)
from digitalmodel.cathodic_protection.b401_tables import (
    AnodeEnvironment,
    AnodeMaterial,
)
from digitalmodel.cathodic_protection.design_spec import _UniqueKeySafeLoader

_FROZEN = ConfigDict(extra="forbid", frozen=True)
Positive = Annotated[float, Field(strict=True, gt=0, allow_inf_nan=False)]
Price = Annotated[float, Field(strict=True, ge=0, allow_inf_nan=False)]
Objective = Literal["cost", "mass", "weight"]


class CostBasis(str, Enum):
    """Origin of the unit costs in a catalogue."""

    USER_SUPPLIED = "user_supplied"
    ILLUSTRATIVE = "illustrative"


class CatalogEntry(BaseModel):
    """One anode size. Only stand-off anodes are supported."""

    model_config = _FROZEN

    id: str = Field(..., min_length=1)
    material: AnodeMaterial | Literal["Mg-based"]
    anode_type: AnodeType = AnodeType.STAND_OFF
    net_mass_kg: Positive
    gross_mass_kg: Positive | None = None
    length_m: Positive
    width_m: Positive | None = None
    height_m: Positive | None = None
    density_kg_m3: Positive
    resistance_ohm: Positive | None = None
    unit_cost: Price

    @model_validator(mode="before")
    @classmethod
    def _price_by_mass(cls, data: Any) -> Any:
        if isinstance(data, dict) and "cost_per_kg" in data:
            if "unit_cost" in data:
                raise ValueError("Supply only one of unit_cost and cost_per_kg")
            data = data.copy()
            price = TypeAdapter(Price).validate_python(data.pop("cost_per_kg"))
            mass = TypeAdapter(Positive).validate_python(data.get("net_mass_kg"))
            data["unit_cost"] = price * mass
        return data

    @property
    def cost_per_kg(self) -> float:
        return self.unit_cost / self.net_mass_kg

    @model_validator(mode="after")
    def _check_size(self) -> CatalogEntry:
        if self.gross_mass_kg is not None and self.gross_mass_kg < self.net_mass_kg:
            raise ValueError("Gross mass must include the net alloy mass")
        if self.resistance_ohm is not None:
            radius = kernel.equivalent_radius_from_mass(
                self.net_mass_kg, self.length_m, self.density_kg_m3
            )
            reference = kernel.slender_standoff(1.0, self.length_m, radius)
            if not math.isclose(self.resistance_ohm, reference, rel_tol=1e-6):
                raise ValueError("Expected fresh stand-off resistance at 1 ohm.m")
        return self

    @field_validator("anode_type")
    @classmethod
    def _stand_off_only(cls, value: AnodeType) -> AnodeType:
        if value is not AnodeType.STAND_OFF:
            raise ValueError("only stand_off catalogue entries are supported")
        return value


class AnodeCatalog(BaseModel):
    """A set of anode sizes with one currency, a cost basis and provenance."""

    model_config = _FROZEN

    currency: str = Field(..., min_length=1)
    cost_basis: CostBasis
    provenance: str = Field(..., min_length=1)
    entries: tuple[CatalogEntry, ...] = Field(..., min_length=1)

    @model_validator(mode="after")
    def _unique_ids(self) -> "AnodeCatalog":
        ids = [entry.id for entry in self.entries]
        duplicates = sorted({i for i in ids if ids.count(i) > 1})
        if duplicates:
            raise ValueError(f"duplicate catalogue ids: {duplicates}")
        return self


def load_catalog(path: str | Path | None = None) -> AnodeCatalog:
    """Load a UTF-8 YAML catalogue or the packaged illustrative catalogue.

    Raises:
        yaml.YAMLError: YAML is malformed, uses unsafe tags or repeats keys.
        pydantic.ValidationError: The catalogue does not match the schema.
    """
    if path is None:
        path = Path(__file__).with_name("data") / "anode_catalog.yml"
    with open(path, encoding="utf-8") as stream:
        loader = _UniqueKeySafeLoader(stream)
        try:
            data = loader.get_single_data()
        finally:
            loader.dispose()
    return AnodeCatalog.model_validate(data)


class _DesignDemand(FamilyDemand):
    model_config = ConfigDict(
        extra="forbid", frozen=True, allow_inf_nan=False, str_strip_whitespace=True
    )

    initial: float = Field(strict=True, ge=0)
    mean: Positive
    final: float = Field(strict=True, ge=0)
    design_life_years: Positive
    electrolyte_resistivity_ohm_m: Positive


class SelectionDemand(_DesignDemand):
    """Three current demands [A] and their B401 design basis."""

    environment: AnodeEnvironment
    edition: Edition


class FreshwaterMagnesiumDemand(_DesignDemand):
    """Freshwater screening with project properties outside the B401 tables."""

    capacity_Ah_kg: Positive
    driving_voltage_V: Positive
    utilization_factor: float = Field(strict=True, gt=0, lt=1)
    provenance: str = Field(min_length=1)


class SelectionConstraints(BaseModel):
    """Objective and optional limits for the selection."""

    model_config = _FROZEN

    objective: Objective = "cost"
    max_weight_per_anode_kg: Positive | None = None
    max_individual_mass_kg: Positive | None = None
    max_count: int | None = Field(default=None, ge=1)
    max_total_mass_kg: Positive | None = None
    min_spacing_m: Positive | None = None
    available_span_m: Positive | None = None
    max_current_density_A_m2: Positive | None = None

    @model_validator(mode="after")
    def _spacing_basis(self) -> SelectionConstraints:
        if (self.min_spacing_m is None) != (self.available_span_m is None):
            raise ValueError("Supply min_spacing_m and available_span_m together")
        return self


class CandidateResult(BaseModel):
    """Sizing result and feasibility of one catalogue entry."""

    model_config = _FROZEN

    id: str
    material: str
    anode_count: int
    individual_mass_kg: float
    total_mass_kg: Positive
    gross_total_mass_kg: Positive | None
    resistance_ohm: Positive
    total_cost: Price
    governing_case: str
    governing_ratio: float
    current_density_A_m2: Positive
    feasible: bool
    exclusion_reasons: tuple[str, ...] = ()
    citations: tuple[str, ...] = ()


class OptimalDesign(BaseModel):
    """Ranked candidates, the selection and its labels."""

    model_config = _FROZEN

    status: Literal["OK", "NO_FEASIBLE_CANDIDATE"]
    objective: Objective
    selected_id: str | None
    currency: str
    cost_basis: CostBasis
    provenance: str
    candidates: tuple[CandidateResult, ...]
    incompatible_ids: tuple[str, ...]
    citations: tuple[str, ...]

    @property
    def selected(self) -> CandidateResult | None:
        """Best feasible candidate, if any."""
        return self.candidates[0] if self.selected_id is not None else None


SelectionResult = OptimalDesign  # Original public name.


def _exclusions(
    entry: CatalogEntry, count: int, total_mass: float, limits: SelectionConstraints
) -> tuple[str, ...]:
    reasons = []
    if limits.objective == "weight" or limits.max_weight_per_anode_kg is not None:
        if entry.gross_mass_kg is None:
            reasons.append("missing_gross_mass_kg")
        elif (
            limits.max_weight_per_anode_kg is not None
            and entry.gross_mass_kg > limits.max_weight_per_anode_kg
        ):
            reasons.append("max_weight_per_anode_kg")
    if (
        limits.max_individual_mass_kg is not None
        and entry.net_mass_kg > limits.max_individual_mass_kg
    ):
        reasons.append("max_individual_mass_kg")
    if limits.max_count is not None and count > limits.max_count:
        reasons.append("max_count")
    if limits.max_total_mass_kg is not None and total_mass > limits.max_total_mass_kg:
        reasons.append("max_total_mass_kg")
    if limits.min_spacing_m is not None and limits.available_span_m is not None:
        # Allow one rounding step for exact decimal fits such as 3 * 0.1 m.
        span = math.nextafter(limits.available_span_m, math.inf)
        if (count - 1) * limits.min_spacing_m > span:
            reasons.append("min_spacing_m")
    return tuple(reasons)


def _size_magnesium(
    entry: CatalogEntry, demand: FreshwaterMagnesiumDemand
) -> dict[str, Any]:
    """Use the same stand-off geometry with explicit magnesium properties."""
    fresh = kernel.equivalent_radius_from_mass(
        entry.net_mass_kg, entry.length_m, entry.density_kg_m3
    )
    final = depleted_equivalent_radius(
        entry.net_mass_kg,
        entry.length_m,
        demand.utilization_factor,
        entry.density_kg_m3,
    )
    rho = demand.electrolyte_resistivity_ohm_m
    initial_r = kernel.slender_standoff(rho, entry.length_m, fresh)
    final_r = kernel.slender_standoff(rho, entry.length_m, final)
    mass = kernel.anode_mass(
        demand.mean,
        demand.design_life_years,
        demand.capacity_Ah_kg,
        demand.utilization_factor,
    )
    requirements = {
        "mass": mass / entry.net_mass_kg,
        "initial": demand.initial
        / kernel.anode_current_output(demand.driving_voltage_V, initial_r),
        "final": demand.final
        / kernel.anode_current_output(demand.driving_voltage_V, final_r),
    }
    case = max(requirements, key=requirements.__getitem__)
    count = max(1, math.ceil(requirements[case]))
    return {
        "recommended_anode_count": count,
        "governing_case": case,
        "governing_ratio": requirements[case] / count,
        "equivalent_radius_final_m": final,
        "resistance_initial_ohm": initial_r,
        "citations": [demand.provenance],
    }


def _candidate(
    entry: CatalogEntry,
    demand: SelectionDemand | FreshwaterMagnesiumDemand,
    limits: SelectionConstraints,
) -> CandidateResult | None:
    """Size a compatible entry, then check the limits on its final count."""
    if isinstance(demand, FreshwaterMagnesiumDemand):
        if entry.material != "Mg-based":
            return None
        sized = _size_magnesium(entry, demand)
    else:
        if entry.material == "Mg-based":
            return None
        family = AnodeFamily(
            name=entry.id,
            material=entry.material,
            environment=demand.environment,
            anode_type=entry.anode_type,
            individual_mass_kg=entry.net_mass_kg,
            length_m=entry.length_m,
            electrolyte_resistivity_ohm_m=demand.electrolyte_resistivity_ohm_m,
            density_kg_m3=entry.density_kg_m3,
        )
        sized = design_anode_family(
            family, demand, demand.design_life_years, demand.edition
        )
    count = int(sized["recommended_anode_count"])
    case, ratio = sized["governing_case"], sized["governing_ratio"]
    # Conservative uniform sharing on the depleted lateral area, no ends.
    area = 2 * math.pi * sized["equivalent_radius_final_m"] * entry.length_m
    density = max(demand.initial, demand.mean, demand.final) / area
    if limits.max_current_density_A_m2 is not None:
        required = density / limits.max_current_density_A_m2
        if required > ratio * count:
            count = max(count, math.ceil(required))
            case, ratio = "current_density", required / count
    total_mass = count * entry.net_mass_kg
    reasons = _exclusions(entry, count, total_mass, limits)
    return CandidateResult(
        id=entry.id,
        material=entry.material,
        anode_count=count,
        individual_mass_kg=entry.net_mass_kg,
        total_mass_kg=total_mass,
        gross_total_mass_kg=count * entry.gross_mass_kg
        if entry.gross_mass_kg
        else None,
        resistance_ohm=sized["resistance_initial_ohm"],
        total_cost=count * entry.unit_cost,
        governing_case=case,
        governing_ratio=ratio,
        current_density_A_m2=density / count,
        feasible=not reasons,
        exclusion_reasons=reasons,
        citations=tuple(sized["citations"]),
    )


def optimize_anode_selection(
    demand: FamilyDemand,
    catalog: AnodeCatalog,
    constraints: SelectionConstraints | None = None,
    *,
    design_life_years: float | None = None,
    electrolyte_resistivity_ohm_m: float | None = None,
    environment: AnodeEnvironment | None = None,
    edition: Edition | None = None,
) -> OptimalDesign:
    """Rank compatible stand-off sizes by cost, net mass or gross weight.

    Pass a SelectionDemand for B401 aluminium and zinc, or a
    FreshwaterMagnesiumDemand with explicit electrochemical properties.
    A plain FamilyDemand still takes the four original design keywords.
    The best feasible candidate is available as result.selected. If no
    size fits, status is NO_FEASIBLE_CANDIDATE and selected is None.
    """
    limits = constraints or SelectionConstraints()
    basis = {
        "design_life_years": design_life_years,
        "electrolyte_resistivity_ohm_m": electrolyte_resistivity_ohm_m,
        "environment": environment,
        "edition": edition,
    }
    if isinstance(demand, (SelectionDemand, FreshwaterMagnesiumDemand)):
        if any(value is not None for value in basis.values()):
            raise ValueError("Supply the design basis only once")
    else:
        demand = SelectionDemand.model_validate({**demand.model_dump(), **basis})

    rows: list[CandidateResult] = []
    incompatible = []
    for entry in catalog.entries:
        row = _candidate(entry, demand, limits)
        if row is None:
            incompatible.append(entry.id)
        else:
            rows.append(row)

    def key(row: CandidateResult) -> tuple[float, float, str]:
        if limits.objective == "weight":
            return (row.gross_total_mass_kg or math.inf, row.total_cost, row.id)
        if limits.objective == "mass":
            return (row.total_mass_kg, row.total_cost, row.id)
        return (row.total_cost, row.total_mass_kg, row.id)

    ranked = sorted(rows, key=lambda r: (not r.feasible, *key(r)))
    best = ranked[0] if ranked and ranked[0].feasible else None
    return OptimalDesign(
        status="OK" if best else "NO_FEASIBLE_CANDIDATE",
        objective=limits.objective,
        selected_id=best.id if best else None,
        currency=catalog.currency,
        cost_basis=catalog.cost_basis,
        provenance=catalog.provenance,
        candidates=tuple(ranked),
        incompatible_ids=tuple(incompatible),
        citations=tuple(sorted({c for row in rows for c in row.citations})),
    )


__all__ = [
    "AnodeCatalog",
    "CandidateResult",
    "CatalogEntry",
    "CostBasis",
    "FreshwaterMagnesiumDemand",
    "OptimalDesign",
    "SelectionDemand",
    "SelectionConstraints",
    "SelectionResult",
    "load_catalog",
    "optimize_anode_selection",
]
