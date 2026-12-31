"""Operating limits for a nominally horizontal, motion-compensated gangway."""

import numpy as np
from pydantic import BaseModel, ConfigDict, Field, field_validator, model_validator

from digitalmodel.citations import Citation

DNV_ST_0358 = Citation(
    code_id="dnv-st-0358",
    publisher="DNV",
    revision="2017-09 amended 2022-07",
    section="§5.12.1, §6.3.2 and §7.2.9",
    wiki_path="wikis/engineering-standards/wiki/standards/dnv-st-0358.md",
    note="Ordinary ramp inclination and operating envelope. Equipment limits are inputs.",
    source_sibling="generic",
)


def _is_boolean(value):
    if isinstance(value, np.ndarray) and value.ndim == 0:
        value = value.item()
    return isinstance(value, (bool, np.bool_))


def _refuse_booleans(value):
    """Refuse True and False, which pydantic would take as 1 and 0."""
    if isinstance(value, np.ndarray):
        items = value.flat
    else:
        items = value if isinstance(value, (tuple, list)) else (value,)
    if any(_is_boolean(item) for item in items):
        raise ValueError("boolean given where a number is required")
    return value


class LandingPoint(BaseModel):
    """Lever arms from each RAO origin to the same nominal landing, in metres.

    Use common right-handed axes with x along the deployed gangway and z up.
    The SOV arm includes the reach from the pedestal to the uncompensated tip.
    """

    model_config = ConfigDict(frozen=True, extra="forbid", allow_inf_nan=False)

    sov_xyz_m: tuple[float, float, float]
    floater_xyz_m: tuple[float, float, float]

    _no_booleans = field_validator("*", mode="before")(_refuse_booleans)


class GangwayEnvelope(BaseModel):
    """Available operating travel after reserves, and resultant tracking limits.

    Slew and heave are one-sided allowances about neutral. Use the smaller
    allowance for asymmetric travel. Every limit is an input, including the
    ramp inclination: take it from the applicable edition of DNV-ST-0358 and
    the approved operating envelope.
    """

    model_config = ConfigDict(frozen=True, extra="forbid", allow_inf_nan=False)

    telescope_min_m: float = Field(gt=0)
    nominal_length_m: float = Field(gt=0)
    telescope_max_m: float = Field(gt=0)
    slew_deg: float = Field(gt=0, le=90)
    heave_comp_m: float = Field(gt=0)
    max_velocity_mps: float = Field(gt=0)
    max_acceleration_mps2: float = Field(gt=0)
    inclination_deg: float = Field(gt=0, lt=90)

    _no_booleans = field_validator("*", mode="before")(_refuse_booleans)

    @model_validator(mode="after")
    def _check_reach(self) -> "GangwayEnvelope":
        if not self.telescope_min_m < self.nominal_length_m < self.telescope_max_m:
            raise ValueError(
                "nominal length must lie inside operational telescope limits"
            )
        return self
