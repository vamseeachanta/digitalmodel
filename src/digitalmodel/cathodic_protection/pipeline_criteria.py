"""Load one cited equal-drain screening case from a caller-owned JSON file.

Use a common electrode and voltage basis throughout. Supply signed natural
potential and positive cathodic shift magnitudes in volts. Each source should
identify the survey or document, revision and location. No standard limits
are supplied. Validation checks structure and consistency only.
"""

import json
from dataclasses import dataclass
from pathlib import Path

from pydantic import BaseModel, ConfigDict, Field, model_validator

from .pipeline_attenuation import LineParameters, SpacingResult, drain_point_spacing


class _Record(BaseModel):
    model_config = ConfigDict(
        extra="forbid", strict=True, allow_inf_nan=False, frozen=True,
        str_strip_whitespace=True,
    )


class CitedVoltage(_Record):
    value: float
    source: str = Field(min_length=1)


class PipelineCriteria(_Record):
    reference_electrode: str = Field(min_length=1)
    natural_potential_V: CitedVoltage
    drain_shift_limit_V: CitedVoltage
    minimum_protective_shift_V: CitedVoltage

    @model_validator(mode="after")
    def check_shifts(self) -> "PipelineCriteria":
        if not 0 < self.minimum_protective_shift_V.value <= self.drain_shift_limit_V.value:
            raise ValueError("Require 0 < minimum protective shift <= drain shift limit")
        return self

    def screen(self, line: LineParameters) -> "CitedSpacing":
        """Evaluate the limiting spacing with the minimum shift at midspan."""
        drain = self.drain_shift_limit_V.value
        minimum = self.minimum_protective_shift_V.value
        natural = self.natural_potential_V.value
        return CitedSpacing(
            criteria=self,
            spacing=drain_point_spacing(line, drain, minimum),
            drain_potential_V=natural - drain,
            midpoint_potential_V=natural - minimum,
        )


@dataclass(frozen=True)
class CitedSpacing:
    """Retain sources and the underlying screening assumptions together."""

    criteria: PipelineCriteria
    spacing: SpacingResult
    drain_potential_V: float
    midpoint_potential_V: float


def _unique_fields(pairs: list[tuple[str, object]]) -> dict[str, object]:
    record = {}
    for key, value in pairs:
        if key in record:
            raise ValueError(f"duplicate criteria field: {key}")
        record[key] = value
    return record


def load_criteria(path: Path) -> PipelineCriteria:
    """Read a single case. Duplicate keys, missing citations and extras fail."""
    data = json.loads(path.read_text(encoding="utf-8"), object_pairs_hook=_unique_fields)
    return PipelineCriteria.model_validate(data)
