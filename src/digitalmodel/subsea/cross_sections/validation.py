"""Validation helpers for subsea cross-section definitions."""

from __future__ import annotations

from collections.abc import Mapping
from typing import Any

from pydantic import ValidationError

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


def revalidated_definition(
    definition: CrossSectionDefinition | Mapping[str, Any],
) -> CrossSectionDefinition:
    """Validate a CrossSectionDefinition or a mapping against the fixture schema.

    Each input model revalidates its fields, including instances in list
    inputs such as deques and dict views. One-shot iterators are refused
    before consumption so validation and saving see the same components.
    """

    if not isinstance(definition, (CrossSectionDefinition, Mapping)):
        raise TypeError(
            f"definition must be a CrossSectionDefinition or mapping, got {type(definition).__name__}"
        )
    return CrossSectionDefinition.model_validate(definition)


def validate_cross_section(definition: CrossSectionDefinition | Mapping[str, Any]) -> ValidationReport:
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
