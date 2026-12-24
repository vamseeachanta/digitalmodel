"""Natural period from a free-decay record and comparison with reference periods (#5780).

Step 3 of #5780: the period of an OpenFAST free-decay run (a ``PtfmSurge``,
``PtfmHeave``, ``PtfmPitch`` or ``PtfmYaw`` channel read by
``openfast_runner.read_openfast_out``) is compared with RAFT
(``RaftSummary.periods_s``) or recorded values such as the OC4 table in
``docs/domains/orcaflex/examples/fowt/oc4-deepcwind/README.md``.

Method. The record is shifted by its equilibrium and the up-crossings of zero
are located by linear interpolation between samples. Each interval between
successive up-crossings is one cycle; the period is the mean cycle length.
For linear damping the intervals equal the damped period
2 pi / (wn sqrt(1 - zeta**2)), not the undamped one.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from typing import Optional, Tuple

import numpy as np

from digitalmodel.common.validate import finite, finite_values, non_negative, positive


@dataclass(frozen=True)
class DecayPeriod:
    """Mean period (s), each cycle's period (s) and the equilibrium used."""

    period_s: float
    cycle_periods_s: Tuple[float, ...]
    n_cycles: int
    equilibrium: float


@dataclass(frozen=True)
class PeriodComparison:
    """One motion; ``measured_s`` and ``difference_pct`` are None when not established."""

    dof: str
    measured_s: Optional[float]
    reference_s: float
    difference_pct: Optional[float]


def _numeric_array(name: str, values: object) -> np.ndarray:
    # finite_values refuses booleans, text dtypes and masked entries, but it
    # accepts object arrays (text cells included) and masked arrays with no
    # masked entry. This pre-filter is stricter, and raises TypeError for
    # None, any masked array and any dtype other than integer or float.
    if values is None or isinstance(values, np.ma.MaskedArray):
        raise TypeError(f"{name} must be a plain numeric array, got {type(values).__name__}")
    array = np.asarray(values)
    if array.dtype.kind not in "iuf":
        raise TypeError(f"{name} must hold real numbers, got dtype {array.dtype}")
    numbers = finite_values(name, array)
    if numbers.ndim != 1:
        raise ValueError(f"{name} must be one-dimensional, got shape {numbers.shape}")
    return numbers


def decay_period(
    time: object,
    signal: object,
    *,
    equilibrium: object = None,
    skip_s: object = 0.0,
) -> DecayPeriod:
    """Return the mean up-crossing period of a free-decay record.

    Domain: ``time`` and ``signal`` are equal-length 1-D arrays of finite real
    numbers (NumPy integer and float types included), ``time`` strictly
    increasing; ``equilibrium`` is finite or None (None uses the mean of the
    kept samples); ``skip_s`` is finite and non-negative, and drops samples
    with ``time < time[0] + skip_s``. Booleans, masked arrays, None entries
    and text are refused. At least two up-crossings must remain.
    """
    t = _numeric_array("time", time)
    x = _numeric_array("signal", signal)
    if t.shape != x.shape:
        raise ValueError(f"time has {t.size} samples, signal has {x.size}")
    if t.size < 2 or np.any(np.diff(t) <= 0.0):
        raise ValueError("time must hold at least two strictly increasing samples")
    skip = non_negative("skip_s", skip_s)
    keep = t >= t[0] + skip
    t, x = t[keep], x[keep]
    if t.size == 0:
        raise ValueError(f"skip_s={skip} leaves no samples, so no up-crossings")
    level = float(np.mean(x)) if equilibrium is None else finite("equilibrium", equilibrium)
    y = x - level
    k = np.flatnonzero((y[:-1] < 0.0) & (y[1:] >= 0.0))
    crossings = t[k] + (t[k + 1] - t[k]) * (-y[k]) / (y[k + 1] - y[k])
    if crossings.size < 2:
        raise ValueError(
            f"{crossings.size} up-crossings of {level:g}; a period needs at least two")
    cycles = np.diff(crossings)
    return DecayPeriod(
        period_s=float((crossings[-1] - crossings[0]) / cycles.size),
        cycle_periods_s=tuple(float(c) for c in cycles),
        n_cycles=int(cycles.size),
        equilibrium=level,
    )


def compare_periods(
    measured: Mapping[str, object], reference: Mapping[str, object]
) -> list[PeriodComparison]:
    """Compare periods by motion, in the order of ``reference``.

    Domain: both are mappings from a motion name to a finite positive period
    in seconds; ``reference`` is not empty. A motion in ``reference`` but not
    in ``measured`` gives a row with None, not established; motions only in
    ``measured`` are ignored. ``difference_pct`` = 100 (measured - reference)
    / reference.
    """
    if not isinstance(measured, Mapping) or not isinstance(reference, Mapping):
        raise TypeError("measured and reference must be mappings of motion to period")
    if not reference:
        raise ValueError("reference holds no periods")
    rows = []
    for dof, ref_value in reference.items():
        ref = positive(f"reference period {dof}", ref_value)
        if dof not in measured:
            rows.append(PeriodComparison(dof, None, ref, None))
            continue
        value = positive(f"measured period {dof}", measured[dof])
        rows.append(PeriodComparison(dof, value, ref, 100.0 * (value - ref) / ref))
    return rows
