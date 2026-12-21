"""Versioned inputs for one rectangular plate under uniform normal pressure.

The case describes a mechanical load. No solver result, stress category or
code acceptance follows from a valid input record.
"""

import hashlib
import json
from enum import StrEnum
from math import isfinite
from typing import Annotated, Literal, Self

from pydantic import AfterValidator, BaseModel, ConfigDict, Field, model_validator

from digitalmodel.cad.models import LengthUnit
from digitalmodel.cad.units import METRES_PER_UNIT, resolve_units
from digitalmodel.units import Q_


class EvidenceStatus(StrEnum):
    NUMERICALLY_CONVERGED = "NUMERICALLY_CONVERGED"
    REFERENCE_MATCH = "REFERENCE_MATCH"
    CLASSIFICATION_REVIEW_REQUIRED = "CLASSIFICATION_REVIEW_REQUIRED"
    CLASSIFICATION_REVIEWED = "CLASSIFICATION_REVIEWED"
    NOT_ESTABLISHED = "NOT_ESTABLISHED"


class _Record(BaseModel):
    model_config = ConfigDict(
        frozen=True,
        extra="forbid",
        strict=True,
        allow_inf_nan=False,
        str_strip_whitespace=True,
    )


class Length(_Record):
    value: float = Field(gt=0)
    unit: LengthUnit

    @property
    def mm(self) -> float:
        scale = resolve_units(None, self.unit).metres_per_unit
        return self.value * (scale / METRES_PER_UNIT["mm"])

    @model_validator(mode="after")
    def check_conversion(self) -> Self:
        if not isfinite(self.mm):
            raise ValueError("length exceeds the finite range in mm")
        return self


class Pressure(_Record):
    """Positive pressure acts along the positive plate normal."""

    value: float
    unit: Literal["Pa", "kPa", "MPa", "GPa"]

    @property
    def mpa(self) -> float:
        return Q_(self.value, self.unit).to("MPa").magnitude

    @model_validator(mode="after")
    def check_conversion(self) -> Self:
        if not isfinite(self.mpa) or (self.value and not self.mpa):
            raise ValueError("pressure outside the representable range in MPa")
        return self


def _require_evidence(text: str) -> str:
    if not text or text.casefold() in {"not established", "to verify"}:
        raise ValueError("supply the missing evidence or omit the record")
    return text


EvidenceText = Annotated[str, AfterValidator(_require_evidence)]


class Basis(_Record):
    standard_number: EvidenceText
    edition: EvidenceText
    clause_title: EvidenceText
    verification: Literal["to verify"] = "to verify"


class Allowable(Pressure):
    """Supplied evidence only. No default limit or utilization check."""

    value: float = Field(gt=0)
    provenance: EvidenceText


class Classification(_Record):
    """Reviewed stress category for the stated load origin."""

    category: Literal["Pm", "PL", "Pb", "Q", "F"]
    load_origin: EvidenceText
    rationale: EvidenceText
    review_reference: EvidenceText


class PlateCase(_Record):
    """Single full-face load on an isotropic plate at its design thickness."""

    schema_version: Literal["1"] = "1"
    length: Length
    width: Length
    design_thickness: Length
    youngs_modulus: Pressure
    poissons_ratio: float = Field(gt=-1, lt=0.5)
    support: Literal["simply_supported", "clamped"]
    pressure: Pressure
    basis: Basis | None = None
    allowable: Allowable | None = None
    classification: Classification | None = None

    @property
    def resultant_n(self) -> float:
        """Signed normal force through the centroid, since 1 MPa = 1 N/mm²."""
        return self.pressure.mpa * self.length.mm * self.width.mm

    @model_validator(mode="after")
    def check_plate(self) -> Self:
        if self.youngs_modulus.mpa <= 0:
            raise ValueError("youngs_modulus must be positive")
        if not isfinite(self.resultant_n) or (
            self.pressure.value and not self.resultant_n
        ):
            raise ValueError("pressure resultant outside the representable range in N")
        return self

    @property
    def classification_status(self) -> EvidenceStatus:
        if self.classification is None:
            return EvidenceStatus.CLASSIFICATION_REVIEW_REQUIRED
        return EvidenceStatus.CLASSIFICATION_REVIEWED

    @property
    def code_status(self) -> EvidenceStatus:
        """Code acceptance is not established. Failure modes are unassessed."""
        return EvidenceStatus.NOT_ESTABLISHED

    def fingerprint(self) -> str:
        """Identify the declared inputs, including source units and review evidence."""
        payload = json.dumps(self.model_dump(), sort_keys=True, allow_nan=False)
        return hashlib.sha256(payload.encode()).hexdigest()
