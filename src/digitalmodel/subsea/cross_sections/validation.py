"""Validation helpers for subsea cross-section definitions."""

from __future__ import annotations

from collections.abc import Iterable, Mapping
from typing import Any

from pydantic import BaseModel, ValidationError

from digitalmodel.subsea.cross_sections.schema import (
    CrossSectionDefinition,
    ValidationIssue,
    ValidationReport,
)


def _error_to_issue(error: dict[str, Any]) -> ValidationIssue:
    loc = error.get("loc") or ("definition",)
    path = ".".join(str(part) for part in loc) if loc else "definition"
    code = str(error.get("type", "validation_error"))
    message = str(error.get("msg", "validation error"))
    return ValidationIssue(code=code, path=path, message=message, severity="error")


def _materialize(value: Any) -> Any:
    """Copy nested models, mappings and other iterables into plain Python data.

    Text and bytes stay scalars; every other iterable becomes a list.
    """

    if isinstance(value, BaseModel):
        return value.model_dump()
    if isinstance(value, Mapping):
        return {key: _materialize(item) for key, item in value.items()}
    if isinstance(value, Iterable) and not isinstance(value, (str, bytes, bytearray)):
        # Pydantic also accepts deques, sets, dict views and iterators as lists.
        return [_materialize(item) for item in value]
    return value


def revalidated_definition(
    definition: CrossSectionDefinition | Mapping[str, Any],
) -> CrossSectionDefinition:
    """Validate a fully materialized snapshot of a model or mapping.

    Pydantic does not revalidate model instances nested in a mapping, so an
    edited nested model would otherwise bypass every field check.
    """

    if not isinstance(definition, (CrossSectionDefinition, Mapping)):
        raise TypeError(
            f"definition must be a CrossSectionDefinition or mapping, got {type(definition).__name__}"
        )
    return CrossSectionDefinition.model_validate(_materialize(definition))


def validate_cross_section(definition: CrossSectionDefinition | dict[str, Any]) -> ValidationReport:
    """Validate a cross-section object or mapping and return a stable report."""

    try:
        parsed = revalidated_definition(definition)
    except ValidationError as exc:
        errors = [_error_to_issue(error) for error in exc.errors()]
        return ValidationReport(
            is_valid=False,
            errors=errors,
            warnings=[],
            summary=f"{len(errors)} validation error(s)",
        )
    except (TypeError, ValueError) as exc:
        issue = ValidationIssue(
            code="value_error", path="definition", message=str(exc), severity="error"
        )
        return ValidationReport(
            is_valid=False, errors=[issue], warnings=[], summary="1 validation error(s)"
        )
    return ValidationReport(
        is_valid=True,
        errors=[],
        warnings=[],
        summary=f"Cross-section {parsed.id} is valid",
    )
