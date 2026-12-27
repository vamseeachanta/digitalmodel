"""Simulation control models."""

from __future__ import annotations

from pydantic import BaseModel, Field, StrictInt, field_validator, model_validator

from ._numbers import Measurement


class Simulation(BaseModel):
    """
    Simulation control parameters.

    Attributes:
        time_step: Outer time step for dynamics (s).
        stages: Stage durations [build-up, main] (s).
        north_direction: Direction of model North in degrees. When given,
            zero included, wave, current and wind directions are bearings
            clockwise from North and are written as global azimuths
            ``(north - bearing) % 360``. When omitted, they are global
            azimuths and are written unchanged.
        inner_time_step: Refused when given (#4954). The generator writes the
            implicit solver with a constant time step equal to ``time_step``;
            an inner time step belongs to the explicit solver.
        implicit_constant: Refused when given (#4954); no OrcaFlex data item
            is written for it.
    """

    time_step: Measurement = Field(
        default=0.1, gt=0, le=1, description="Outer time step (s)"
    )
    stages: list[StrictInt | Measurement] = Field(
        default_factory=lambda: [8, 16],
        min_length=1,
        description="Stage durations (s)",
    )
    north_direction: Measurement = Field(
        default=0, ge=0, lt=360, description="North direction (deg)"
    )
    inner_time_step: float | None = Field(
        default=None, gt=0, le=0.1, description="Inner time step (s)"
    )
    implicit_constant: float | None = Field(
        default=None, ge=0, le=1, description="Implicit integration constant"
    )

    @model_validator(mode="after")
    def _refuse_unwritten_solver_controls(self) -> "Simulation":
        """Refuse solver controls that the general builder never writes (#4954)."""
        given = [name for name in ("inner_time_step", "implicit_constant")
                 if getattr(self, name) is not None]
        if given:
            raise ValueError(
                f"simulation {', '.join(given)} would be ignored: the generator writes "
                "DynamicsSolutionMethod 'Implicit time domain' with "
                "ImplicitConstantTimeStep = time_step and no other solver control. "
                "Remove the field, or set time_step"
            )
        return self

    @field_validator("time_step")
    @classmethod
    def validate_time_step(cls, v: float) -> float:
        """Validate time step is reasonable for offshore analysis."""
        if v < 0.001:
            raise ValueError(
                f"Time step {v}s is too small. Minimum recommended is 0.001s"
            )
        return v

    @field_validator("stages")
    @classmethod
    def validate_stages(cls, v: list[int | float]) -> list[int | float]:
        """Validate stage durations are positive."""
        for i, stage in enumerate(v):
            if stage <= 0:
                raise ValueError(f"Stage {i} duration must be positive, got {stage}")
        return v
