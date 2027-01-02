"""Still-water preload clearances. Hours share one caller-defined epoch."""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass
from itertools import pairwise

from digitalmodel.common import validate
from digitalmodel.common.limits import LIMIT_REL_TOL


@dataclass(frozen=True)
class HarmonicTide:
    """One cosine constituent, with a high water at high_water_h."""

    mean_cd_m: float
    amplitude_m: float
    period_h: float
    high_water_h: float
    start_h: float
    end_h: float

    def turning_points(self) -> list[tuple[float, float]]:
        """Include exact extrema so equal endpoints cannot hide a tide cycle.

        Accepted inputs: a finite nonnegative amplitude, a finite positive
        period, finite real mean, high-water, start and end values, and an end
        after the start. Python and NumPy real scalars are converted to float;
        booleans, None, NaN, infinity, complex, time and text values are refused.
        """
        amplitude = validate.non_negative("amplitude", self.amplitude_m)
        period = validate.positive("period", self.period_h)
        mean = validate.finite("tide mean", self.mean_cd_m)
        high_water = validate.finite("high water hour", self.high_water_h)
        start = validate.finite("start hour", self.start_h)
        end = validate.finite("end hour", self.end_h)
        if end <= start:
            raise ValueError(f"end hour must follow the start hour, got {end} <= {start}")
        half = period / 2
        # Bound allocation before expanding caller-supplied cycles.
        if half == 0 or (end - start) / half > 100_000:
            raise ValueError("too many tide extrema for one sheet")
        first = math.floor((start - high_water) / half) + 1
        stop = math.ceil((end - high_water) / half)

        def endpoint(t):
            phase = ((t - high_water) % period) / half
            # Preserve exact mean crossings when a record starts at quadrature.
            cosine = 0.0 if phase in (0.5, 1.5) else math.cos(math.pi * phase)
            return t, mean + amplitude * cosine

        points = [endpoint(start)]
        for i in range(first, stop):
            t = high_water + i * half
            if start < t < end:
                level = mean + (-amplitude if i % 2 else amplitude)
                points.append((t, level))
        points.append(endpoint(end))
        return points


Tide = Sequence[tuple[float, float]] | HarmonicTide


@dataclass(frozen=True)
class JackMove:
    """Follow a gap boundary over this interval, positive travel upward."""

    start_h: float
    end_h: float
    travel_m: float
    end_hull_cd_m: float


@dataclass(frozen=True)
class TideWindow:
    """Closed intervals at fixed hull elevation and a separate tracking option."""

    fixed_windows_h: tuple[tuple[float, float], ...]
    moves: tuple[JackMove, ...]
    min_gap_m: float
    max_gap_m: float
    start_tide_cd_m: float


def preload_window(tide: Tide, hull_cd_m: float, min_gap_m: float, max_gap_m: float) -> TideWindow:
    """Intersect each monotone span with the permitted tide band.

    For tracking, hold the last elevation until a limit binds, then move with
    the tide. A zero-duration initial correction is displacement required
    before the record starts. No speed, load or permission to jack is inferred.

    The band is closed: a gap equal to a limit up to floating-point rounding
    (1e-9 relative to the hull elevation, gap limit and tide level) is inside it.

    Accepted inputs: a finite real hull elevation, a finite nonnegative minimum
    gap, a finite maximum gap not below the minimum, and either a HarmonicTide
    or at least two (hour, level) rows of finite reals with strictly increasing
    hours. Python and NumPy real scalars are converted to float; booleans,
    None, NaN, infinity, complex, time and text values are refused.
    """
    hull_cd_m = validate.finite("hull elevation", hull_cd_m)
    min_gap_m = validate.non_negative("minimum gap", min_gap_m)
    max_gap_m = validate.finite("maximum gap", max_gap_m)
    if max_gap_m < min_gap_m:
        raise ValueError(f"maximum gap must not be below the minimum gap, got {max_gap_m}")
    rows = tide.turning_points() if isinstance(tide, HarmonicTide) else tide
    if len(rows) < 2:
        raise ValueError("at least two tide observations required")
    points: list[tuple[float, float]] = []
    previous = -math.inf
    for row in rows:
        if len(row) != 2:
            raise ValueError("each tide row must be (hour, level)")
        t = validate.finite("tide time", row[0])
        if t <= previous:
            raise ValueError("tide times must be strictly increasing")
        points.append((t, validate.finite("tide level", row[1])))
        previous = t

    low, high = hull_cd_m - max_gap_m, hull_cd_m - min_gap_m

    # Rounding allowance of a comparison, 1e-9 relative to the largest operand.
    tol = LIMIT_REL_TOL * max(abs(hull_cd_m), max_gap_m, *(abs(z) for _, z in points))
    # A level whose gap equals a limit up to rounding sits on that limit.
    band = [
        (t, high if abs(z - high) <= tol else low if abs(z - low) <= tol else z)
        for t, z in points
    ]
    windows: list[tuple[float, float]] = []
    moves = []
    start, initial = band[0]
    held = min(max(hull_cd_m, initial + min_gap_m), initial + max_gap_m)
    # A limit that binds only by rounding moves nothing.
    held = hull_cd_m if abs(held - hull_cd_m) <= tol else held
    if held != hull_cd_m:
        moves.append(JackMove(start, start, held - hull_cd_m, held))

    for (t0, a), (t1, b) in pairwise(band):

        def crossing(level):
            if level == a:
                return t0
            if level == b:
                return t1
            if isinstance(tide, HarmonicTide):

                def phase(z):
                    cosine = (z - float(tide.mean_cd_m)) / float(tide.amplitude_m)
                    return math.acos(max(-1.0, min(1.0, cosine)))

                return t0 + abs(phase(level) - phase(a)) * float(tide.period_h) / math.tau
            return t0 + (t1 - t0) * (level - a) / (b - a)

        lower, upper = max(low, min(a, b)), min(high, max(a, b))
        if lower <= upper:
            left, right = (t0, t1) if a == b else sorted((crossing(lower), crossing(upper)))
            if windows and windows[-1][1] == left:
                left = windows.pop()[0]
            windows.append((left, right))

        target = min(max(held, b + min_gap_m), b + max_gap_m)
        if abs(target - held) > tol:
            boundary = min_gap_m if target > held else max_gap_m
            onset = min(max(held - boundary, min(a, b)), max(a, b))
            moves.append(JackMove(crossing(onset), t1, target - held, target))
            held = target

    levels = [level for _, level in points]
    return TideWindow(
        tuple(windows), tuple(moves), hull_cd_m - max(levels), hull_cd_m - min(levels), points[0][1]
    )
