"""Per-state occurrence weights for spectral and scatter fatigue calculations."""

from decimal import Decimal
from numbers import Real

import numpy as np


def occurrence_weight(value: object, label: str) -> float:
    """Check the dimensionless weight in its original precision."""
    error = f"{label} must be a finite number in [0, 1]"
    # NumPy durations are registered as real integers and carry units.
    if (
        isinstance(value, (bool, np.timedelta64))
        or not isinstance(value, (Real, Decimal))
        or (isinstance(value, Decimal) and not value.is_finite())
        or not 0 <= value <= 1
    ):
        raise ValueError(error)
    try:
        return float(value)
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(error) from exc
