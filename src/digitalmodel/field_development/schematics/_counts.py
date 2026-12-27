"""Validate equipment counts before rendering or combining them."""

from digitalmodel.common.validate import finite


def count(name: str, value: int, minimum: int = 1, maximum: int | None = None) -> int:
    number = finite(name, value)
    if not number.is_integer() or number < minimum:
        raise ValueError(f"{name} must be an integer >= {minimum}")
    if maximum is not None and number > maximum:
        raise ValueError(f"{name} exceeds the drawing limit of {maximum}")
    return int(number)
