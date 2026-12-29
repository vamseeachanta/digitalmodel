"""Reject Boolean quantities before Pydantic can turn them into 0 or 1."""

from pydantic import BaseModel, ValidationInfo, field_validator


class PhysicalInput(BaseModel):
    @field_validator("*", mode="before")
    @classmethod
    def _reject_boolean_quantity(cls, value, info: ValidationInfo):
        if isinstance(value, bool) and cls.model_fields[info.field_name].annotation is not bool:
            raise ValueError(f"{info.field_name} cannot be boolean")
        return value
