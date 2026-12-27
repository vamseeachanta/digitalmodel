# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Shared validation for explicitly supplied SI inputs."""

from digitalmodel.subsea._validation import non_negative, positive as require_positive


def finite_value(name: str, value: float, *, positive: bool = False) -> float:
    """Reject nonfinite, negative and optionally zero values."""
    return require_positive(name, value) if positive else non_negative(name, value)


def element_count(value: int) -> None:
    """Element counts are positive integers, excluding booleans."""
    if isinstance(value, bool) or not isinstance(value, int) or value <= 0:
        raise ValueError("element count must be a positive integer")
