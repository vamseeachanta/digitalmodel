"""Natural period from a free-decay record and comparison with reference periods (#5780).

Step 3 of #5780: the period of an OpenFAST free-decay run (a ``PtfmSurge``,
``PtfmHeave``, ``PtfmPitch`` or ``PtfmYaw`` channel read by
``openfast_runner.read_openfast_out``) is compared with RAFT
(``RaftSummary.periods_s``) or recorded values such as the OC4 table in
``docs/domains/orcaflex/examples/fowt/oc4-deepcwind/README.md``.

Method. The record is shifted by its equilibrium and the up-crossings of zero
are located by linear interpolation between samples. Each interval between
successive up-crossings is one cycle; the period is the mean cycle length.
For linear damping, and the exact equilibrium, the intervals equal the damped
period 2 pi / (wn sqrt(1 - zeta**2)), not the undamped one.

Default equilibrium. The record mean is pulled toward the release
displacement, and a level off the true one moves the late, small cycles'
crossings and so biases the period (2 % at zeta = 0.1 over 10 cycles). The
default level is instead fitted to the record's extremes. The extremes of a
linear decay about x0 form a geometric series, e_k - x0 = c (-r)**k, so each
three successive extremes satisfy (e1 - x0)**2 = (e0 - x0)(e2 - x0), which is
linear in x0: x0 (e0 + e2 - 2 e1) = e0 e2 - e1**2. x0 is the least-squares
solution over all triples; it weights each triple by its swing, so the small
tail cycles, where output rounding is largest, count least. Crossings after
the last extreme taken (swing under 1 % of the range) are not used, since a
level error of that size would move them.

``run_decay`` chains the steps for one DOF: ``write_decay_case`` writes the
free-decay case beside an r-test ``.fst``, ``run_openfast`` runs it and
``decay_period`` reads the period from the DOF's ``Ptfm*`` channel.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from pathlib import Path
from typing import Optional, Tuple, Union

import numpy as np

from digitalmodel.common.validate import finite, finite_values, non_negative, positive
from digitalmodel.floating_wind.openfast_decay_deck import DECAY_DOFS, write_decay_case
from digitalmodel.floating_wind.openfast_runner import DEFAULT_TIMEOUT_S, run_openfast

# An extreme is accepted once the record has moved this fraction of its range
# back from it, so output rounding and noise do not make extra extremes.
_EXTREME_HYSTERESIS = 0.01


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
    numbers = finite_values(name, values)
    if numbers.ndim != 1:
        raise ValueError(f"{name} must be one-dimensional, got shape {numbers.shape}")
    return numbers


def _power_of_two_scale(*arrays: np.ndarray) -> int:
    """Exponent e with max |value| / 2**e <= 1; dividing by 2**e is exact."""
    peak = max(float(np.max(np.abs(a))) if a.size else 0.0 for a in arrays)
    return int(np.frexp(peak)[1]) if peak > 0.0 else 0


def _extremes(y: np.ndarray) -> Tuple[np.ndarray, int]:
    """Alternating interior extremes of ``y``, each refined by a parabola,
    and the sample index of the last one (-1 when there is none).

    An extreme is taken once ``y`` has moved back from it by a hysteresis of
    ``_EXTREME_HYSTERESIS`` times the range. A first or last sample is never
    an extreme: the record may start or end mid-swing.
    """
    values = y.tolist()
    band = _EXTREME_HYSTERESIS * (max(values) - min(values))
    found = []
    mode = 0  # +1 looking for a maximum, -1 for a minimum, 0 not yet known
    hi = lo = 0
    for i in range(1, len(values)):
        v = values[i]
        if mode >= 0 and v > values[hi]:
            hi = i
        if mode <= 0 and v < values[lo]:
            lo = i
        if mode >= 0 and v <= values[hi] - band:
            found.append(hi)
            mode, lo = -1, i
        elif mode <= 0 and v >= values[lo] + band:
            found.append(lo)
            mode, hi = 1, i
    peaks = []
    for i in found:
        if i == 0:
            continue
        a, b, c = values[i - 1], values[i], values[i + 1]
        curve = a - 2.0 * b + c
        peaks.append(b - (a - c) ** 2 / (8.0 * curve) if curve != 0.0 else b)
    return np.asarray(peaks), (found[-1] if found else -1)


def _level_from_extremes(xs: np.ndarray) -> Tuple[float, int]:
    """Least-squares level of a linear decay from its extremes (see module doc),
    and the sample index of the last extreme."""
    e, last = _extremes(xs)
    if e.size < 3:
        raise ValueError(
            f"{e.size} extremes found; the default equilibrium needs three, "
            "so pass equilibrium")
    centre = float(np.mean(e))
    e = e - centre
    swing = e[:-2] + e[2:] - 2.0 * e[1:-1]
    product = e[:-2] * e[2:] - e[1:-1] ** 2
    return centre + float(np.dot(swing, product) / np.dot(swing, swing)), last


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
    increasing; ``equilibrium`` is finite or None (None fits the level to the
    extremes of the kept samples, exact for linear damping; it needs three
    extremes, and then uses only the crossings before the last extreme, where
    the swing is still over 1 % of the range); ``skip_s`` is finite and non-negative, and drops samples with
    ``time < time[0] + skip_s``. Booleans, masked arrays, None entries and
    text are refused. At least two up-crossings must remain.

    An up-crossing is a sample below the level followed by one at or above
    it whose next sample off the level is above it; a touch from below is
    not counted, and a record that ends on the level does not count its end.
    Values and times are scaled by powers of two, so results near the float
    limit do not overflow; a period beyond the float range is refused.
    """
    t = _numeric_array("time", time)
    x = _numeric_array("signal", signal)
    if t.shape != x.shape:
        raise ValueError(f"time has {t.size} samples, signal has {x.size}")
    if t.size < 2 or np.any(t[1:] <= t[:-1]):
        raise ValueError("time must hold at least two strictly increasing samples")
    skip = non_negative("skip_s", skip_s)
    keep = t >= t[0] + skip
    t, x = t[keep], x[keep]
    if t.size == 0:
        raise ValueError(f"skip_s={skip} leaves no samples, so no up-crossings")
    end = t.size  # crossings must start before this sample
    if equilibrium is None:
        ex = _power_of_two_scale(x)
        fitted, end = _level_from_extremes(np.ldexp(x, -ex))
        level = float(np.ldexp(fitted, ex))
    else:
        level = finite("equilibrium", equilibrium)
    ex = _power_of_two_scale(x, np.asarray([level]))
    y = np.ldexp(x, -ex) - np.ldexp(level, -ex)
    # The sign of the next sample off the level decides whether a sample on
    # it is part of a crossing (above) or a touch (below).
    sign = np.sign(y)
    index = np.where(sign != 0.0, np.arange(y.size), y.size)
    nxt = np.minimum.accumulate(index[::-1])[::-1]
    following = np.where(nxt < y.size, sign[np.minimum(nxt, y.size - 1)], 0.0)
    k = np.flatnonzero((y[:-1] < 0.0) & (y[1:] >= 0.0) & (following[1:] > 0.0))
    k = k[k < end]
    et = _power_of_two_scale(t)
    ts = np.ldexp(t, -et)
    crossings = ts[k] + (ts[k + 1] - ts[k]) * (-y[k]) / (y[k + 1] - y[k])
    if crossings.size < 2:
        raise ValueError(
            f"{crossings.size} up-crossings of {level:g}; a period needs at least two")
    with np.errstate(over="ignore"):  # checked just below
        cycles = np.ldexp(np.diff(crossings), et)
        period = float(np.ldexp((crossings[-1] - crossings[0]) / cycles.size, et))
    if not (np.isfinite(period) and np.all(np.isfinite(cycles))):
        raise ValueError("the period does not fit in a float")
    return DecayPeriod(
        period_s=period,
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
    / reference, with the division first so large periods do not overflow.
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
        rows.append(PeriodComparison(dof, value, ref, 100.0 * ((value - ref) / ref)))
    return rows


def run_decay(
    fst_path: Union[str, Path],
    dof: str,
    offset: object,
    *,
    tmax_s: object,
    skip_s: object = 0.0,
    executable: Optional[Union[str, Path]] = None,
    timeout_s: object = DEFAULT_TIMEOUT_S,
) -> DecayPeriod:
    """Write, run and measure one OpenFAST free decay; return its period.

    Domain: ``dof`` one of ``DECAY_DOFS``; ``offset`` finite and non-zero (m
    or deg); ``tmax_s`` finite and positive; ``skip_s`` finite, non-negative
    and less than ``tmax_s``. Booleans, None, NaN, complex and text are
    refused before OpenFAST starts. ``executable`` and ``timeout_s`` go to
    ``run_openfast``. The case files are written beside ``fst_path``.

    Raises:
        TypeError, ValueError: an input outside the domain above.
        OpenFastNotFoundError, OpenFastError: see ``run_openfast``.
        KeyError: the output has no ``Ptfm*`` channel for ``dof``.
    """
    tmax = positive("tmax_s", tmax_s)
    skip = non_negative("skip_s", skip_s)
    if skip >= tmax:
        raise ValueError(f"skip_s={skip:g} must be less than tmax_s={tmax:g}")
    case = write_decay_case(fst_path, dof, offset, tmax_s=tmax)
    output = run_openfast(case, executable=executable, timeout_s=timeout_s).output()
    return decay_period(output["Time"], output[DECAY_DOFS[dof]], skip_s=skip)
