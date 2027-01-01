# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Sampled peak timing for an isolated acoustic receiver pulse."""

from collections.abc import Mapping, Sequence
from math import isfinite
from numbers import Real

import numpy as np


def _finite_floats(values: Sequence[float]) -> list[float]:
    """Return the samples as floats; refuse booleans, non-real and overflow."""
    out = []
    for value in values:
        # Booleans and NumPy duration ticks can both pass as integers.
        if isinstance(value, (bool, np.timedelta64)) or not isinstance(value, Real):
            raise TypeError(
                f"timestamps and pressure must be real numbers, got {value!r}"
            )
        try:
            number = float(value)
        except OverflowError:
            raise ValueError("timestamps and pressure must be finite") from None
        if not isfinite(number):
            raise ValueError("timestamps and pressure must be finite")
        out.append(number)
    return out


def pulse_peak_time(time_s: Sequence[float], pressure: Sequence[float]) -> float:
    """Return the timestamp of the unique largest absolute pressure sample.

    This is a sampled peak convention, not a first-arrival detector. The caller
    supplies a window containing one isolated, baseline-corrected pulse and
    timestamps in seconds relative to a known emission reference. No material
    speed, distance, detection threshold or acceptance limit is assumed.

    For a nondispersive pulse with its peak emitted at time zero, the expected
    peak time is distance / speed (OpenStax, College Physics 2e, 2022, section
    2.3, equation 2.5):
    https://openstax.org/books/college-physics-2e/pages/2-3-time-velocity-and-speed
    With another emission reference, subtract it from the returned timestamp.
    The result has sample resolution only; there is no interpolation, noise
    rejection, echo discrimination or validation of The Well's frame schema.

    Args:
        time_s: Finite, strictly increasing receiver timestamps in seconds.
        pressure: Finite, signed, baseline-corrected samples in consistent units.

    Returns:
        Timestamp in seconds of the unique absolute peak.

    Raises:
        TypeError: If a sample is a boolean, NumPy duration or non-real value.
        ValueError: If arrays are empty, mismatched, nonfinite (an integer
            beyond the float range included), unordered after conversion to
            float, identically zero, or have tied absolute maxima.
    """
    if isinstance(time_s, Mapping) or isinstance(pressure, Mapping):
        raise TypeError("time_s and pressure must be sample sequences")
    if len(time_s) != len(pressure):
        raise ValueError("time_s and pressure must have the same length")
    if not len(time_s):
        raise ValueError("time_s and pressure must be nonempty")
    time_s = _finite_floats(time_s)
    pressure = _finite_floats(pressure)
    if any(later <= earlier for earlier, later in zip(time_s, time_s[1:])):
        raise ValueError("timestamps must be strictly increasing")
    magnitudes = [abs(value) for value in pressure]
    peak = max(magnitudes)
    # Zero denotes absence of signal algebraically, not an acceptance threshold.
    if peak == 0:
        raise ValueError("pressure must contain a nonzero pulse")
    if magnitudes.count(peak) != 1:
        raise ValueError("absolute pressure peak must be unique")
    return time_s[magnitudes.index(peak)]
