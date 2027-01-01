# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Value checks for isolated synthetic pulses; no measured material data.

Travel-time basis: OpenStax, College Physics 2e (2022), section 2.3,
equation 2.5 (constant speed gives elapsed time = distance / speed):
https://openstax.org/books/college-physics-2e/pages/2-3-time-velocity-and-speed
All numbers below are chosen synthetic fixture inputs, not material constants
or engineering acceptance limits. Approximate comparisons use pytest's default
floating-point tolerance, not an inspection acceptance criterion.
"""

import math
from unittest.mock import patch

import numpy as np
import pytest

from digitalmodel.nde.pulse_timing import pulse_peak_time


def test_nanosecond_durations_are_not_seconds():
    times = np.array([0, 50, 100], dtype="timedelta64[ns]")
    with pytest.raises(TypeError):
        pulse_peak_time(times, [0, -1, 0])
    assert pulse_peak_time(times / np.timedelta64(1, "s"), [0, -1, 0]) == pytest.approx(50e-9)


@pytest.mark.parametrize("polarity", [1.0, -1.0])
def test_synthetic_pulse_travel_time(polarity):
    """Hand calculation: 6 m / (2 m/s) = 3 s after emission.

    A synthetic Gaussian is centered at x = 6 m: p(t) = exp(-(6 - 2t)^2).
    Its unique absolute maximum occurs at t = 3 s; polarity cannot change it.
    The unit amplitude and width are fixture choices, not fitted coefficients.
    """
    times = [0.0, 1.0, 2.0, 3.0, 4.0, 5.0]
    pressures = [polarity * math.exp(-((6.0 - 2.0 * t) ** 2)) for t in times]
    assert pulse_peak_time(times, pressures) == pytest.approx(3.0)


def test_streamed_synthetic_pulse_travel_time():
    """Hand calculation: emission at 1 s + 6 m / (2 m/s) = 4 s.

    The mock supplies a synthetic receiver trace, not actual Well output.
    Irregular timestamps deliberately prevent index-as-time from passing.
    The loader must preserve each pressure sample's timestamp and ordering.
    """
    from digitalmodel.nde.well_acoustic import acoustic_scattering_loader as mod

    times = [1.0, 1.5, 3.0, 4.0, 5.5]
    frames = [
        {"time_s": t, "pressure": math.exp(-((6.0 - 2.0 * (t - 1.0)) ** 2))}
        for t in times
    ]
    with (
        patch.object(mod, "WELL_AVAILABLE", True),
        patch.object(mod, "WellDataset", return_value=iter(frames)),
    ):
        sample = mod.AcousticScatteringLoader().stream_sample(n_steps=len(frames))
    received = sample["frames"]
    assert pulse_peak_time(
        [frame["time_s"] for frame in received],
        [frame["pressure"] for frame in received],
    ) == pytest.approx(4.0)


@pytest.mark.parametrize(
    "times, pressures, message",
    [
        ([], [], "nonempty"),
        ([0.0], [1.0, 2.0], "same length"),
        ([0.0, 0.0], [0.0, 1.0], "strictly increasing"),
        ([1.0, 0.0], [0.0, 1.0], "strictly increasing"),
        ([0.0, math.nan], [0.0, 1.0], "finite"),
        ([0.0, math.inf], [0.0, 1.0], "finite"),
        ([0.0, 1.0], [0.0, math.nan], "finite"),
        ([0.0, 1.0], [0.0, math.inf], "finite"),
        ([0.0, 1.0], [0.0, 0.0], "nonzero"),
        ([0.0, 1.0], [1.0, -1.0], "unique"),
    ],
)
def test_invalid_or_ambiguous_trace_rejected(times, pressures, message):
    """Invalid synthetic traces cannot establish a unique peak time."""
    with pytest.raises(ValueError, match=message):
        pulse_peak_time(times, pressures)


def test_single_sample_and_negative_time_origin():
    """A caller-defined time origin is retained, without an implicit offset."""
    assert pulse_peak_time([-1.0], [-2.0]) == -1.0


@pytest.mark.parametrize(
    "times, pressures",
    [
        ([0.0, 10**400], [0.0, 1.0]),
        ([0.0, 1.0], [0.0, 10**400]),
        ([0.0, 1.0], [0.0, -(10**400)]),
    ],
)
def test_integer_overflow_rejected_as_nonfinite(times, pressures):
    """An integer beyond the float range is not a finite sample (finding F1).

    Before the fix, math.isfinite raised OverflowError, outside the documented
    ValueError contract.
    """
    with pytest.raises(ValueError, match="finite"):
        pulse_peak_time(times, pressures)


@pytest.mark.parametrize(
    "times, pressures",
    [
        ([0.0, 1.0], [False, True]),
        ([False, True], [0.0, 1.0]),
        ([0.0, 1.0], ["0", "1"]),
        ([0.0, 1.0], [0.0, 1j]),
    ],
)
def test_non_real_samples_rejected(times, pressures):
    """Booleans and non-real values are not timestamps or pressures (finding F2).

    Before the fix, [False, True] returned 1.0 as a peak time.
    """
    with pytest.raises(TypeError, match="real numbers"):
        pulse_peak_time(times, pressures)


def test_numpy_real_samples_accepted():
    """numpy scalars and arrays of real numbers keep working."""
    np = pytest.importorskip("numpy")
    times = np.array([0.0, 1.0, 2.0])
    pressures = np.array([0.1, -0.5, 0.2], dtype=np.float32)
    assert pulse_peak_time(times, pressures) == 1.0
    assert pulse_peak_time(np.arange(3), [np.int64(1), np.int64(4), np.int64(2)]) == 1.0


@pytest.mark.parametrize("index", [0, 1])
@pytest.mark.parametrize("kind", ["duration", "mapping"])
def test_samples_cannot_be_duration_ticks_or_mapping_keys(index, kind):
    import numpy as np

    args = [[0, 1, 2], [0, -4, 1]]
    args[index] = (np.array([0, 1000, 2000], dtype="timedelta64[ns]")
                   if kind == "duration" else dict(enumerate(args[index])))
    with pytest.raises(TypeError):
        pulse_peak_time(*args)
