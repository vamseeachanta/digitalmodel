# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Lifecycle cost and installed mass of two already-sized CP alternatives.

Calculation basis: a cost C at the end of year t has present value
C / (1 + r)**t for the caller's annual effective discount rate r.
Initial capital is paid at time zero and is undiscounted. Zero and one
in this module are mathematical identities or year-index boundaries,
not empirical constants. Positive difference means ICCP has higher NPV cost.

Supply complete annual schedules or constant monitoring and energy costs
with dated replacement events. Values must share a monetary basis consistent with the
discount rate; escalation, taxes, salvage and currency conversion are not
inferred. Currency is a caller-supplied uppercase three-letter code, not a
validated currency registry entry. Provenance records the supplied sizing,
cost and financial assumptions; it does not qualify either design.
"""

from __future__ import annotations

from math import exp, fsum, log, log1p
from typing import Annotated, Literal

from pydantic import (
    BaseModel,
    ConfigDict,
    Field,
    StringConstraints,
    TypeAdapter,
    model_validator,
)

Cost = Annotated[float, Field(strict=True, ge=0, allow_inf_nan=False)]
Mass = Annotated[float, Field(strict=True, ge=0, allow_inf_nan=False)]
Year = Annotated[int, Field(strict=True, gt=0)]
BasisText = Annotated[
    str, StringConstraints(strict=True, strip_whitespace=True, min_length=1)
]
Currency = Annotated[
    str,
    StringConstraints(strict=True, min_length=3, max_length=3, pattern=r"^[A-Z]{3}$"),
]


class _ComparisonModel(BaseModel):
    model_config = ConfigDict(
        extra="forbid", frozen=True, revalidate_instances="always"
    )


class AnnualCost(_ComparisonModel):
    """Explicit costs paid at the end of one design-life year."""

    year: Year
    operating_cost: Cost
    replacement_cost: Cost


class AlternativeInput(_ComparisonModel):
    """Already-sized alternative with capital and complete annual costs.

    Provenance must identify the sizing basis and the source or assumptions
    of the capital, operating and replacement costs. A synthetic basis is
    permitted when labelled as such. No price or sizing default is supplied.
    """

    currency: Currency
    initial_cost: Cost
    annual_costs: tuple[AnnualCost, ...]
    provenance: BasisText
    installed_mass_kg: Mass | None = None


class ComparisonInput(_ComparisonModel):
    """Common financial basis and separate ICCP and SACP cost schedules.

    The discount rate is an annual effective fraction, nonnegative with no
    upper cap. The shared life and rate apply to both alternatives. Financial
    provenance must state the monetary basis and the treatment of escalation
    and terminal costs. Rows may arrive in any order; each design-life year
    must appear exactly once in each alternative.
    """

    design_life_years: Year
    discount_rate: Cost
    provenance: BasisText
    iccp: AlternativeInput
    sacp: AlternativeInput

    @model_validator(mode="after")
    def check_common_basis(self) -> ComparisonInput:
        """Reject different currencies and incomplete or duplicate years."""
        if self.iccp.currency != self.sacp.currency:
            raise ValueError("ICCP and SACP currencies must match")
        if (self.iccp.installed_mass_kg is None) != (
            self.sacp.installed_mass_kg is None
        ):
            raise ValueError("Supply installed mass for both alternatives or neither")
        for label, alternative in (("ICCP", self.iccp), ("SACP", self.sacp)):
            years = sorted(row.year for row in alternative.annual_costs)
            if len(years) != self.design_life_years or any(
                year != expected for expected, year in enumerate(years, start=1)
            ):
                raise ValueError(
                    f"{label} schedule must contain each design-life year exactly once"
                )
        return self


class Replacement(_ComparisonModel):
    """One payment at the end of a design year."""

    year: Year
    cost: Cost


class _SystemInput(_ComparisonModel):
    annual_monitoring_cost: Cost
    installed_mass_kg: Mass
    replacements: tuple[Replacement, ...]
    provenance: BasisText


class ICCPInput(_SystemInput):
    """Installed equipment costs and annual metered energy, including losses."""

    rectifier_cost: Cost
    ground_bed_cost: Cost
    annual_energy_kwh: Annotated[float, Field(strict=True, ge=0, allow_inf_nan=False)]
    cost_per_kwh: Cost


class SACPInput(_SystemInput):
    """Installed cost of the complete sacrificial anode bank."""

    anode_cost: Cost


class StructureInput(_ComparisonModel):
    """Component costs for one structure on a common financial basis."""

    currency: Currency
    discount_rate: Cost
    provenance: BasisText
    iccp: ICCPInput
    sacp: SACPInput

    def schedules(self, design_life: int) -> ComparisonInput:
        """Convert component costs into explicit end-of-year payments."""
        life = TypeAdapter(Year).validate_python(design_life)

        def schedule(
            system: _SystemInput, capital: float, power: float
        ) -> AlternativeInput:
            replacements: dict[int, float] = {}
            for event in system.replacements:
                if event.year > life:
                    raise ValueError("Replacement year exceeds design life")
                replacements[event.year] = replacements.get(event.year, 0) + event.cost
            return AlternativeInput(
                currency=self.currency,
                provenance=system.provenance,
                installed_mass_kg=system.installed_mass_kg,
                initial_cost=capital,
                annual_costs=tuple(
                    AnnualCost(
                        year=year,
                        operating_cost=system.annual_monitoring_cost + power,
                        replacement_cost=replacements.get(year, 0),
                    )
                    for year in range(1, life + 1)
                ),
            )

        return ComparisonInput(
            design_life_years=life,
            discount_rate=self.discount_rate,
            provenance=self.provenance,
            iccp=schedule(
                self.iccp,
                self.iccp.rectifier_cost + self.iccp.ground_bed_cost,
                self.iccp.annual_energy_kwh * self.iccp.cost_per_kwh,
            ),
            sacp=schedule(self.sacp, self.sacp.anode_cost, 0),
        )


class CategoryTotals(_ComparisonModel):
    """Initial, operating, replacement and combined costs in one currency."""

    initial_cost: Cost
    operating_cost: Cost
    replacement_cost: Cost
    total_cost: Cost


class AlternativeResult(_ComparisonModel):
    """Undiscounted totals and present-value totals for one alternative."""

    undiscounted: CategoryTotals
    npv: CategoryTotals
    installed_mass_kg: Mass | None = None


class ComparisonResult(_ComparisonModel):
    """Lifecycle cost and optional installed mass on the supplied basis."""

    currency: Currency
    discount_timing: Literal["end_of_year"] = "end_of_year"
    iccp: AlternativeResult
    sacp: AlternativeResult
    npv_difference_iccp_minus_sacp: Annotated[
        float, Field(strict=True, allow_inf_nan=False)
    ]
    input_basis: ComparisonInput
    structure_input: StructureInput | None = None
    mass_difference_iccp_minus_sacp_kg: float | None = None


def _totals(initial: float, operating: float, replacement: float) -> CategoryTotals:
    return CategoryTotals(
        initial_cost=initial,
        operating_cost=operating,
        replacement_cost=replacement,
        total_cost=fsum((initial, operating, replacement)),
    )


def _present_value(cost: float, rate: float, year: int) -> float:
    if cost == 0:
        return cost
    try:
        return cost / (1 + rate) ** year
    except OverflowError:
        # Same equation in log space when the denominator exceeds float range.
        # This avoids underflowing a reciprocal before scaling by a large cost.
        return exp(log(cost) - year * log1p(rate))


def _evaluate(alternative: AlternativeInput, discount_rate: float) -> AlternativeResult:
    return AlternativeResult(
        installed_mass_kg=alternative.installed_mass_kg,
        undiscounted=_totals(
            alternative.initial_cost,
            fsum(row.operating_cost for row in alternative.annual_costs),
            fsum(row.replacement_cost for row in alternative.annual_costs),
        ),
        npv=_totals(
            alternative.initial_cost,
            fsum(
                _present_value(row.operating_cost, discount_rate, row.year)
                for row in alternative.annual_costs
            ),
            fsum(
                _present_value(row.replacement_cost, discount_rate, row.year)
                for row in alternative.annual_costs
            ),
        ),
    )


def compare_systems(
    structure_input: StructureInput | ComparisonInput | None = None,
    design_life: int | None = None,
    *,
    inputs: ComparisonInput | None = None,
) -> ComparisonResult:
    """Compare component costs over a life in years or use complete schedules.

    The original single ComparisonInput argument (including inputs=) already
    specifies the life. Both signed differences are ICCP minus SACP.
    """
    if inputs is not None:
        if structure_input is not None or design_life is not None:
            raise ValueError("Supply either inputs or structure_input with design_life")
        structure_input = inputs
    components = None
    if design_life is None:
        basis = ComparisonInput.model_validate(structure_input)
    else:
        components = StructureInput.model_validate(structure_input)
        basis = components.schedules(design_life)
    try:
        iccp = _evaluate(basis.iccp, basis.discount_rate)
        sacp = _evaluate(basis.sacp, basis.discount_rate)
    except OverflowError as exc:
        raise ValueError("Cost totals exceed finite float range") from exc
    return ComparisonResult(
        structure_input=components,
        currency=basis.iccp.currency,
        iccp=iccp,
        sacp=sacp,
        npv_difference_iccp_minus_sacp=iccp.npv.total_cost - sacp.npv.total_cost,
        mass_difference_iccp_minus_sacp_kg=(
            iccp.installed_mass_kg - sacp.installed_mass_kg
            if iccp.installed_mass_kg is not None and sacp.installed_mass_kg is not None
            else None
        ),
        input_basis=basis,
    )
