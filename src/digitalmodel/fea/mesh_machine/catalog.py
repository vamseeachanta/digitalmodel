"""Nozzle neck collection targets and separate remaining-wall assumptions."""

from typing import Literal, Self

from pydantic import Field, model_validator

from .schema import EvidenceText, _Record


class NominalSection(_Record):
    od_mm: float = Field(gt=0)
    nominal_wall_mm: float = Field(gt=0)

    @property
    def nominal_id_mm(self) -> float:
        return self.od_mm - 2 * self.nominal_wall_mm

    @model_validator(mode="after")
    def check_bore(self) -> Self:
        if self.nominal_id_mm <= 0:
            raise ValueError("nominal bore must be positive")
        return self


class ReviewedDimensions(NominalSection):
    """A dimension row needs both source identification and independent review."""

    standard_number: EvidenceText
    edition: EvidenceText
    clause_title: EvidenceText
    provenance: EvidenceText
    independent_review: EvidenceText


class CatalogEntry(_Record):
    nps: Literal[2, 4, 6]
    schedule: Literal[40, 80]
    material_family: Literal["carbon steel"] = "carbon steel"
    dimensions: ReviewedDimensions | None = None

    @property
    def dimension_status(self) -> str:
        return "reviewed" if self.dimensions else "not established"


# Collection scope from PR #5585. No edition or dimension row has been approved.
COLLECTION_MANIFEST = tuple(
    CatalogEntry(nps=nps, schedule=schedule)
    for nps in (2, 4, 6)
    for schedule in (40, 80)
)


class DesignSection(_Record):
    """Both deductions are absolute wall losses. Corrosion side is unspecified."""

    nominal: NominalSection
    mill_deduction_mm: float = Field(ge=0)
    corrosion_allowance_mm: float = Field(ge=0)

    @property
    def design_wall_mm(self) -> float:
        return (
            self.nominal.nominal_wall_mm
            - self.mill_deduction_mm
            - self.corrosion_allowance_mm
        )

    @model_validator(mode="after")
    def check_remaining_wall(self) -> Self:
        if self.design_wall_mm <= 0:
            raise ValueError("design wall must be positive")
        return self
