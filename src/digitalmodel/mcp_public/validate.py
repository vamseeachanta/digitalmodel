"""JSON Schema subset checker with the Node server's refusal wording.

Mirrors aceengineer-website mcp-server/validate.js so refusal text is identical:
messages name the field and the rule, never the value supplied.
"""

from __future__ import annotations

import json
import math
import re
from typing import Any

MAX_REPORTED_ERRORS = 10


def _num(value: float) -> str:
    """Format a schema bound the way JavaScript template literals do."""
    if isinstance(value, float) and value.is_integer() and abs(value) < 1e21:
        return str(int(value))
    return str(value)


def _type_name(value: Any) -> str:
    if value is None:
        return "null"
    if isinstance(value, bool):
        return "boolean"
    if isinstance(value, (int, float)):
        return "number"
    if isinstance(value, str):
        return "string"
    if isinstance(value, list):
        return "array"
    if isinstance(value, dict):
        return "object"
    return "unknown"


def _check_number(schema: dict, value: float, where: str, errors: list[str]) -> None:
    if not math.isfinite(value):
        errors.append(f"{where}: must be a finite number")
        return
    if "minimum" in schema and value < schema["minimum"]:
        errors.append(f"{where}: must be at least {_num(schema['minimum'])}")
    if "maximum" in schema and value > schema["maximum"]:
        errors.append(f"{where}: must be at most {_num(schema['maximum'])}")
    if "exclusiveMinimum" in schema and value <= schema["exclusiveMinimum"]:
        errors.append(
            f"{where}: must be greater than {_num(schema['exclusiveMinimum'])}"
        )
    if "exclusiveMaximum" in schema and value >= schema["exclusiveMaximum"]:
        errors.append(f"{where}: must be less than {_num(schema['exclusiveMaximum'])}")
    if "multipleOf" in schema:
        ratio = value / schema["multipleOf"]
        if abs(ratio - round(ratio)) > 1e-9:
            errors.append(
                f"{where}: must be a multiple of {_num(schema['multipleOf'])}"
            )


def _check(schema: dict, value: Any, where: str, errors: list[str]) -> None:
    if "enum" in schema:
        # Same type and value, as JavaScript Array.includes (True is not 1).
        if not any(
            _type_name(value) == _type_name(e) and value == e for e in schema["enum"]
        ):
            errors.append(
                f"{where}: must be one of {', '.join(json.dumps(v) for v in schema['enum'])}"
            )
        return
    types = (
        schema["type"] if isinstance(schema.get("type"), list) else [schema.get("type")]
    )
    actual = _type_name(value)
    if actual == "null":
        if "null" not in types:
            errors.append(f"{where}: must not be null")
        return
    if actual == "number":
        if (
            "integer" in types
            and "number" not in types
            and not float(value).is_integer()
        ):
            errors.append(f"{where}: must be a whole number")
            return
        if "number" not in types and "integer" not in types:
            errors.append(
                f"{where}: must be {' or '.join(t for t in types if t != 'null')}"
            )
            return
        _check_number(schema, value, where, errors)
        return
    if actual not in types:
        wanted = [
            "a whole number" if t == "integer" else f"a {t}"
            for t in types
            if t != "null"
        ]
        errors.append(f"{where}: must be {' or '.join(wanted)}")
        return
    if actual == "string":
        if "maxLength" in schema and len(value) > schema["maxLength"]:
            errors.append(
                f"{where}: must have at most {schema['maxLength']} characters"
            )
            return
        if "pattern" in schema and not re.search(schema["pattern"], value):
            errors.append(f"{where}: must match the pattern {schema['pattern']}")
        return
    if actual == "array":
        if "minItems" in schema and len(value) < schema["minItems"]:
            errors.append(f"{where}: must have at least {schema['minItems']} items")
        if "maxItems" in schema and len(value) > schema["maxItems"]:
            errors.append(f"{where}: must have at most {schema['maxItems']} items")
            return
        if "items" in schema:
            for i, item in enumerate(value):
                _check(schema["items"], item, f"{where}.{i}", errors)
        return
    if actual == "object":
        props = schema.get("properties", {})
        for key in value:
            if key not in props and schema.get("additionalProperties") is False:
                errors.append("unknown field: use only the fields in the tool's schema")
        for key in schema.get("required", []):
            if key not in value:
                errors.append(f"{where + '.' if where else ''}{key}: field required")
        for key, sub in props.items():
            if key in value:
                _check(sub, value[key], f"{where}.{key}" if where else key, errors)


def validate(schema: dict, value: Any) -> str | None:
    """Return None when valid, else the refusal message."""
    errors: list[str] = []
    if _type_name(value) != "object":
        errors.append("arguments must be a JSON object")
    else:
        _check(schema, value, "", errors)
    if not errors:
        return None
    unique = list(dict.fromkeys(errors))
    shown = unique[:MAX_REPORTED_ERRORS]
    if len(unique) > MAX_REPORTED_ERRORS:
        shown.append(f"and {len(unique) - MAX_REPORTED_ERRORS} more")
    return f"Input refused. {'; '.join(shown)}"
