"""Scalar domains for subsea screens whose public input errors are ValueError."""

from digitalmodel.common import validate


def finite(name: str, value: object) -> float:
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def non_negative(name: str, value: object) -> float:
    number = finite(name, value)
    if number < 0:
        raise ValueError(f"{name} must be nonnegative")
    return number


def positive(name: str, value: object) -> float:
    number = finite(name, value)
    if number <= 0:
        raise ValueError(f"{name} must be positive")
    return number
