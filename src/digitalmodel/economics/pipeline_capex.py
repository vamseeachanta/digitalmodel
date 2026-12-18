# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Installed pipeline cost by category, from a rate file the caller supplies (#1740).

``estimate_capex`` adds concrete coating, installation, survey, shore approach and
tie-in costs to the steel, anti-corrosion coating and weld cost that
``pipeline_cost_model.estimate_pipeline_cost`` already calculates.
``compare_candidates`` ranks pipe sizes and ``sensitivity`` varies one input.

No price is built in. ``PipelineRates`` needs every rate, a currency, and a
``basis`` that says whether the rates are ``sourced`` or ``illustrative``, with the
source in words. Results repeat this, so an illustrative total cannot pass as an
estimate. Rates must already share one currency and one price date.

Not included: engineering, project management, tax, escalation, contingency,
insurance, seabed intervention and crossings. Costs are undiscounted.

Formulas, with L the length:
    weld       = welds * (fixed rate + size rate * pi OD * wall)
    concrete   = pi t (D + t) L * rate, t thick on the coated diameter D
    lay days   = L / lay rate / (1 - weather downtime)
    installation = (lay days + mobilisation days) * vessel day rate + mobilisation
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from pathlib import Path
from typing import Annotated, Literal

import yaml
from pydantic import BaseModel, ConfigDict, Field, StringConstraints, model_validator

from digitalmodel.economics.pipeline_cost_model import estimate_pipeline_cost

Positive = Annotated[float, Field(gt=0, allow_inf_nan=False)]
NonNegative = Annotated[float, Field(ge=0, allow_inf_nan=False)]
Text = Annotated[str, StringConstraints(strip_whitespace=True, min_length=1)]
_STRICT = ConfigDict(extra="forbid", frozen=True, strict=True)

CATEGORIES = (
    "linepipe", "corrosion_coating", "concrete_coating", "weld_ndt",
    "installation", "survey", "shore_approach", "tie_in",
)


class VesselRates(BaseModel):
    """One lay vessel and its spread."""

    model_config = _STRICT

    day_rate: NonNegative = Field(description="Vessel and spread [currency/day].")
    mobilisation_days: NonNegative = Field(description="Paid days outside pipelay [day].")
    mobilisation_cost: NonNegative = Field(description="Lump sum besides day rate [currency].")


class PipelineRates(BaseModel):
    """Unit rates in one currency, with their basis in words."""

    model_config = _STRICT

    currency: Text
    basis: Literal["sourced", "illustrative"]
    provenance: Text
    steel_per_te: dict[Text, NonNegative] = Field(
        min_length=1, description="Linepipe by grade name [currency/te].")
    corrosion_coating_per_m2: NonNegative
    concrete_per_m3: NonNegative = Field(description="Concrete coating, applied [currency/m3].")
    weld_ndt_fixed: NonNegative = Field(description="Each weld, any size [currency/weld].")
    weld_ndt_per_m_mm: NonNegative = Field(
        description="Extra per metre of circumference and mm of wall [currency/(m mm)].")
    vessels: dict[Text, VesselRates] = Field(min_length=1)
    survey_fixed: NonNegative
    survey_per_km: NonNegative
    shore_approach: dict[Text, NonNegative] = Field(
        default_factory=dict, description="Lump sum by method [currency/landfall].")
    tie_in_per_end: NonNegative = Field(description="Tie-in and commissioning [currency/end].")

    @classmethod
    def from_yaml(cls, path: str | Path) -> PipelineRates:
        """Read a UTF-8 YAML rate file; ValidationError names each missing rate."""
        with open(path, encoding="utf-8") as stream:
            return cls.model_validate(yaml.safe_load(stream))


class PipelineRoute(BaseModel):
    """Length and end conditions shared by all candidates."""

    model_config = _STRICT

    length_m: Positive
    joint_length_m: Positive
    weather_downtime: Annotated[float, Field(ge=0, lt=1, allow_inf_nan=False)] = Field(
        description="Fraction of vessel time lost to weather during pipelay.")
    shore_approaches: tuple[Text, ...] = Field(
        default=(), description="Method name for each landfall, at most one per end.")
    tie_in_ends: Annotated[int, Field(ge=0, le=2)] = 2

    @model_validator(mode="after")
    def _two_ends(self) -> PipelineRoute:
        if len(self.shore_approaches) > 2:
            raise ValueError("a pipeline has at most two landfalls")
        return self


class PipeCandidate(BaseModel):
    """One pipe size and the vessel that lays it."""

    model_config = _STRICT

    name: Text
    grade: Text
    outer_diameter_m: Positive
    wall_thickness_m: Positive
    steel_density_kg_m3: Positive
    corrosion_coating_thickness_m: NonNegative = 0.0
    concrete_thickness_m: NonNegative = 0.0
    vessel: Text
    lay_rate_m_per_day: Positive


class CapexEstimate(BaseModel):
    """Cost by category for one candidate; every amount is in ``currency``."""

    model_config = ConfigDict(frozen=True)

    name: str
    currency: str
    basis: str
    provenance: str
    costs: dict[str, float]
    total: float
    cost_per_km: float
    steel_mass_te: float
    weld_count: int
    vessel_days: float
    not_included: tuple[str, ...] = (
        "engineering and project management", "tax and escalation", "contingency",
        "seabed intervention and crossings",
    )


def _rate(table: dict, key: str, kind: str):
    if key not in table:
        raise ValueError(f"no {kind} rate for '{key}'; the file has {', '.join(sorted(table)) or 'none'}")
    return table[key]


def estimate_capex(
    candidate: PipeCandidate, route: PipelineRoute, rates: PipelineRates
) -> CapexEstimate:
    """Return the cost breakdown of one candidate.

    Raises:
        ValueError: A grade, vessel or landfall method has no rate, the pipe has no
            bore, or the arithmetic leaves the floating-point range.
    """
    vessel = _rate(rates.vessels, candidate.vessel, "vessel")
    circumference = math.pi * candidate.outer_diameter_m
    weld_rate = (rates.weld_ndt_fixed
                 + rates.weld_ndt_per_m_mm * circumference * candidate.wall_thickness_m * 1000)
    base = estimate_pipeline_cost(
        length_m=route.length_m, outer_diameter_m=candidate.outer_diameter_m,
        wall_thickness_m=candidate.wall_thickness_m,
        steel_density_kg_m3=candidate.steel_density_kg_m3,
        steel_rate_per_kg=_rate(rates.steel_per_te, candidate.grade, "steel") / 1000,
        coating_rate_per_m2=rates.corrosion_coating_per_m2,
        joint_length_m=route.joint_length_m, weld_ndt_rate_per_weld=weld_rate,
        currency=rates.currency, input_provenance=rates.provenance,
    )
    coated = candidate.outer_diameter_m + 2 * candidate.corrosion_coating_thickness_m
    concrete_m3 = (math.pi * candidate.concrete_thickness_m
                   * (coated + candidate.concrete_thickness_m) * route.length_m)
    lay_days = route.length_m / candidate.lay_rate_m_per_day / (1 - route.weather_downtime)
    days = lay_days + vessel.mobilisation_days
    length_km = route.length_m / 1000
    costs = {
        "linepipe": base.steel_cost,
        "corrosion_coating": base.coating_cost,
        "concrete_coating": concrete_m3 * rates.concrete_per_m3,
        "weld_ndt": base.weld_ndt_cost,
        "installation": days * vessel.day_rate + vessel.mobilisation_cost,
        "survey": rates.survey_fixed + rates.survey_per_km * length_km,
        "shore_approach": math.fsum(
            _rate(rates.shore_approach, method, "shore approach")
            for method in route.shore_approaches),
        "tie_in": route.tie_in_ends * rates.tie_in_per_end,
    }
    total = sum(costs.values())
    if not math.isfinite(total) or not math.isfinite(total / length_km):
        raise ValueError("the cost exceeds the floating-point range")
    return CapexEstimate(
        name=candidate.name, currency=rates.currency, basis=rates.basis,
        provenance=rates.provenance, costs=costs, total=total, cost_per_km=total / length_km,
        steel_mass_te=base.steel_mass_kg / 1000, weld_count=base.weld_count, vessel_days=days,
    )


def compare_candidates(
    candidates: Sequence[PipeCandidate], route: PipelineRoute, rates: PipelineRates
) -> list[CapexEstimate]:
    """Estimate every candidate and return them cheapest first; equal totals by name."""
    names = [candidate.name for candidate in candidates]
    if not names or len(set(names)) != len(names):
        raise ValueError("candidates must be nonempty with unique names")
    estimates = [estimate_capex(candidate, route, rates) for candidate in candidates]
    return sorted(estimates, key=lambda estimate: (estimate.total, estimate.name))


def sensitivity(
    candidate: PipeCandidate, route: PipelineRoute, rates: PipelineRates,
    field: str, values: Sequence,
) -> list[tuple[object, CapexEstimate]]:
    """Re-estimate with one candidate or route field set to each value in turn.

    ``field`` is any ``PipeCandidate`` field except ``name`` (for example
    ``wall_thickness_m`` or ``vessel``) or any ``PipelineRoute`` field. Everything
    else stays the same: a thicker wall does not change the lay rate by itself.
    """
    in_candidate = field in PipeCandidate.model_fields and field != "name"
    if not in_candidate and field not in PipelineRoute.model_fields:
        raise ValueError(f"'{field}' is not a candidate or route field")
    if not len(values):
        raise ValueError("values must not be empty")
    results = []
    for value in values:
        model = candidate if in_candidate else route
        changed = type(model).model_validate({**model.model_dump(), field: value})
        estimate = (estimate_capex(changed, route, rates) if in_candidate
                    else estimate_capex(candidate, changed, rates))
        results.append((value, estimate))
    return results
