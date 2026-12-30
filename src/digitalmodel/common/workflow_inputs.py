"""Workflow inputs: refuse unknown keys and name inputs a result does not use (#5415).

A registry workflow that ignores a misspelled key or an engineering input gives
a result that looks as if the input was applied. Each workflow router declares
the keys it reads, refuses any other key with a message that names it, and
lists beside its result the supplied inputs that its method does not read.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping
from typing import Any


def refuse_unknown_keys(where: str, block: Any, allowed: Iterable[str]) -> None:
    """Raise ``ValueError`` naming each key of ``block`` that is not in ``allowed``.

    ``block`` that is not a mapping is left to the workflow's own checks.
    """
    if not isinstance(block, Mapping):
        return
    allowed = set(allowed)
    unknown = sorted(str(key) for key in block if key not in allowed)
    if unknown:
        raise ValueError(
            f"{where}: unknown key(s) {unknown}; allowed: {sorted(allowed)}"
        )


def inputs_not_used(where: str, block: Any, reasons: Mapping[str, str]) -> list[dict[str, str]]:
    """Entries ``{"input", "reason"}`` for each key of ``reasons`` present in ``block``."""
    if not isinstance(block, Mapping):
        return []
    return [
        {"input": f"{where}.{key}", "reason": reason}
        for key, reason in reasons.items()
        if key in block
    ]


def numeric_sequence(name: str, values: object) -> list[float]:
    """Validate a nonempty, one-dimensional numeric workflow field."""
    from digitalmodel.common.validate import finite_values

    numbers = finite_values(name, values)
    if numbers.ndim != 1 or not numbers.size:
        raise ValueError(f"{name} must be a nonempty numeric sequence")
    return numbers.tolist()
