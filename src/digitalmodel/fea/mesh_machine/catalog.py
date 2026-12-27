"""Nozzle neck collection targets and separate remaining-wall assumptions."""

from math import isclose, ulp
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
        if self.design_wall_mm <= ulp(self.nominal.nominal_wall_mm):
            raise ValueError("design wall must be positive")
        return self


MM_PER_INCH = 25.4  # exact by definition

# Public table used for the six manifest rows. The page states its tables are
# based on ASME B36.10M and B36.19M. Those standards are licensed and were not
# consulted; no edition of them is claimed and no clause is cited.
PUBLIC_SOURCE = (
    "Wikipedia, 'Nominal Pipe Size', revision 1392330111 (19 December 2026), "
    "tables 'NPS 1/8 to NPS 3+1/2' and 'NPS 4 to NPS 9', Sch. 40 and Sch. 80 "
    "columns, inch values as printed"
)


class PublicDimensions(NominalSection):
    """A nominal row read from a public page. Independent review is separate."""

    nps: Literal[2, 4, 6]
    schedule: Literal[40, 80]
    od_in: float = Field(gt=0)
    wall_in: float = Field(gt=0)
    source: EvidenceText
    independent_review: Literal["not established"] = "not established"

    @model_validator(mode="after")
    def check_units(self) -> Self:
        if not (isclose(self.od_mm, self.od_in * MM_PER_INCH)
                and isclose(self.nominal_wall_mm, self.wall_in * MM_PER_INCH)):
            raise ValueError("inch and metric dimensions disagree")
        return self


def public_row(
    nps: int, schedule: int, od_in: float, wall_in: float, *, source: str
) -> PublicDimensions:
    return PublicDimensions(
        nps=nps,
        schedule=schedule,
        od_in=od_in,
        wall_in=wall_in,
        od_mm=od_in * MM_PER_INCH,
        nominal_wall_mm=wall_in * MM_PER_INCH,
        source=source,
    )


PUBLIC_DIMENSIONS = {
    (nps, schedule): public_row(nps, schedule, od, wall, source=PUBLIC_SOURCE)
    for nps, schedule, od, wall in (
        (2, 40, 2.375, 0.154),
        (2, 80, 2.375, 0.218),
        (4, 40, 4.500, 0.237),
        (4, 80, 4.500, 0.337),
        (6, 40, 6.625, 0.280),
        (6, 80, 6.625, 0.432),
    )
}
