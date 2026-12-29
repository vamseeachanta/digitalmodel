# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Anode catalogue schema, loader and exhaustive catalogue selection.

The catalogue is a user-supplied YAML file of stand-off anode sizes. Each
entry carries an explicit net mass, length, density and unit cost. No price,
density or sizing default is built in. Every candidate is sized with
:func:`design_anode_family`, so capacities, driving voltages and utilisation
factors come from the in-repo B401 tables with their citations.
"""

from __future__ import annotations

import math
from enum import Enum
from pathlib import Path
from typing import Any, Literal

import yaml
from pydantic import BaseModel, ConfigDict, Field, field_validator, model_validator

from digitalmodel.cathodic_protection._physical_input import PhysicalInput

from digitalmodel.cathodic_protection._edition import Edition
from digitalmodel.cathodic_protection.anode_sizing import AnodeType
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
from digitalmodel.common.limits import within_limit

_FROZEN = ConfigDict(extra="forbid", frozen=True)


class CostBasis(str, Enum):
    """Origin of the unit costs in a catalogue."""

    USER_SUPPLIED = "user_supplied"
    ILLUSTRATIVE = "illustrative"


class CatalogEntry(PhysicalInput):
    """One anode size. Only stand-off anodes are supported."""

    model_config = _FROZEN

    id: str = Field(..., min_length=1)
    material: AnodeMaterial
    anode_type: AnodeType = AnodeType.STAND_OFF
    net_mass_kg: float = Field(..., gt=0, allow_inf_nan=False)
    length_m: float = Field(..., gt=0, allow_inf_nan=False)
    density_kg_m3: float = Field(..., gt=0, allow_inf_nan=False)
    unit_cost: float = Field(..., ge=0, allow_inf_nan=False)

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


def load_catalog(path: str | Path) -> AnodeCatalog:
    """Load and validate a UTF-8 YAML catalogue.

    Raises:
        yaml.YAMLError: YAML is malformed, uses unsafe tags or repeats keys.
        pydantic.ValidationError: The catalogue does not match the schema.
    """
    with open(path, encoding="utf-8") as stream:
        loader = _UniqueKeySafeLoader(stream)
        try:
            data = loader.get_single_data()
        finally:
            loader.dispose()
    return AnodeCatalog.model_validate(data)


class SelectionConstraints(PhysicalInput):
    """Objective and optional limits for the selection."""

    model_config = _FROZEN

    objective: Literal["cost", "mass"] = "cost"
    max_individual_mass_kg: float | None = Field(default=None, gt=0, allow_inf_nan=False)
    max_count: int | None = Field(default=None, ge=1)
    max_total_mass_kg: float | None = Field(default=None, gt=0, allow_inf_nan=False)


class CandidateResult(BaseModel):
    """Sizing result and feasibility of one catalogue entry."""

    model_config = _FROZEN

    id: str
    material: str
    anode_count: int
    individual_mass_kg: float
    total_mass_kg: float
    total_cost: float
    governing_case: str
    governing_ratio: float
    feasible: bool
    exclusion_reasons: tuple[str, ...] = ()
    citations: tuple[str, ...] = ()


class SelectionResult(BaseModel):
    """Ranked candidates, the selection and its labels."""

    model_config = _FROZEN

    status: Literal["OK", "NO_FEASIBLE_CANDIDATE"]
    objective: Literal["cost", "mass"]
    selected_id: str | None
    currency: str
    cost_basis: CostBasis
    provenance: str
    candidates: tuple[CandidateResult, ...]
    citations: tuple[str, ...]


def _require_positive(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be positive and finite")
    return float(value)


def _exclusions(
    individual_mass: float, count: int, total_mass: float, limits: SelectionConstraints
) -> tuple[str, ...]:
    reasons = []
    if limits.max_individual_mass_kg is not None and not within_limit(
        individual_mass, limits.max_individual_mass_kg
    ):
        reasons.append("max_individual_mass_kg")
    if limits.max_count is not None and count > limits.max_count:
        reasons.append("max_count")
    if limits.max_total_mass_kg is not None and not within_limit(
        total_mass, limits.max_total_mass_kg
    ):
        reasons.append("max_total_mass_kg")
    return tuple(reasons)


def optimize_anode_selection(
    demand: FamilyDemand,
    catalog: AnodeCatalog,
    *,
    design_life_years: float,
    electrolyte_resistivity_ohm_m: float,
    environment: AnodeEnvironment,
    edition: Edition,
    constraints: SelectionConstraints | None = None,
) -> SelectionResult:
    """Pick the best catalogue size by exhaustive search.

    Each entry is sized with ``design_anode_family`` (mass, initial-current and
    final-current cases). Feasible candidates are ranked by total cost or total
    net mass; the other metric, then the id, breaks ties. The result echoes the
    catalogue cost basis so an illustrative ranking is not read as a priced
    design.

    Args:
        demand: Initial, mean and final current demand [A].
        catalog: Validated anode catalogue.
        design_life_years: Design life [years].
        electrolyte_resistivity_ohm_m: Electrolyte resistivity [ohm.m].
        environment: Anode environment (seawater or sediments).
        edition: DNV-RP-B401 edition token.
        constraints: Objective and optional limits; default is lowest cost.

    Returns:
        ``SelectionResult``; status ``NO_FEASIBLE_CANDIDATE`` and no selection
        when every entry is excluded.
    """
    limits = constraints or SelectionConstraints()
    life = _require_positive("design_life_years", design_life_years)
    resistivity = _require_positive(
        "electrolyte_resistivity_ohm_m", electrolyte_resistivity_ohm_m
    )
    rows: list[CandidateResult] = []
    for entry in catalog.entries:
        family = AnodeFamily(
            name=entry.id,
            material=entry.material,
            environment=environment,
            anode_type=entry.anode_type,
            individual_mass_kg=entry.net_mass_kg,
            length_m=entry.length_m,
            electrolyte_resistivity_ohm_m=resistivity,
            density_kg_m3=entry.density_kg_m3,
        )
        sized = design_anode_family(family, demand, life, edition)
        count = int(sized["recommended_anode_count"])
        total_mass = count * entry.net_mass_kg
        reasons = _exclusions(entry.net_mass_kg, count, total_mass, limits)
        rows.append(
            CandidateResult(
                id=entry.id,
                material=entry.material.value,
                anode_count=count,
                individual_mass_kg=entry.net_mass_kg,
                total_mass_kg=total_mass,
                total_cost=count * entry.unit_cost,
                governing_case=sized["governing_case"],
                governing_ratio=sized["governing_ratio"],
                feasible=not reasons,
                exclusion_reasons=reasons,
                citations=tuple(sized["citations"]),
            )
        )

    def key(row: CandidateResult) -> tuple[float, float, str]:
        pair = (
            (row.total_cost, row.total_mass_kg)
            if limits.objective == "cost"
            else (row.total_mass_kg, row.total_cost)
        )
        return (*pair, row.id)

    ranked = sorted(rows, key=lambda r: (not r.feasible, *key(r)))
    best = ranked[0] if ranked and ranked[0].feasible else None
    return SelectionResult(
        status="OK" if best else "NO_FEASIBLE_CANDIDATE",
        objective=limits.objective,
        selected_id=best.id if best else None,
        currency=catalog.currency,
        cost_basis=catalog.cost_basis,
        provenance=catalog.provenance,
        candidates=tuple(ranked),
        citations=tuple(sorted({c for row in rows for c in row.citations})),
    )


__all__ = [
    "AnodeCatalog",
    "CandidateResult",
    "CatalogEntry",
    "CostBasis",
    "SelectionConstraints",
    "SelectionResult",
    "load_catalog",
    "optimize_anode_selection",
]
