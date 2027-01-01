"""Still-water preload clearances. Hours share one caller-defined epoch."""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass
from itertools import pairwise

from digitalmodel.geotechnical.spudcan import finite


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
        """Include exact extrema so equal endpoints cannot hide a tide cycle."""
        finite("amplitude", self.amplitude_m)
        finite("period", self.period_h, strict=True)
        for value in (self.mean_cd_m, self.high_water_h, self.start_h, self.end_h):
            finite("tide input", value, minimum=-math.inf)
        finite("end hour", self.end_h, minimum=self.start_h, strict=True)
        half = self.period_h / 2
        # Bound allocation before expanding caller-supplied cycles.
        if half == 0 or (self.end_h - self.start_h) / half > 100_000:
            raise ValueError("too many tide extrema for one sheet")
        first = math.floor((self.start_h - self.high_water_h) / half) + 1
        stop = math.ceil((self.end_h - self.high_water_h) / half)

        def endpoint(t):
            phase = ((t - self.high_water_h) % self.period_h) / half
            # Preserve exact mean crossings when a record starts at quadrature.
            cosine = 0.0 if phase in (0.5, 1.5) else math.cos(math.pi * phase)
            return t, self.mean_cd_m + self.amplitude_m * cosine

        points = [endpoint(self.start_h)]
        for i in range(first, stop):
            t = self.high_water_h + i * half
            if self.start_h < t < self.end_h:
                level = self.mean_cd_m + (-self.amplitude_m if i % 2 else self.amplitude_m)
                points.append((t, level))
        points.append(endpoint(self.end_h))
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
    """
    finite("hull elevation", hull_cd_m, minimum=-math.inf)
    finite("minimum gap", min_gap_m)
    finite("maximum gap", max_gap_m, minimum=min_gap_m)
    points = tide.turning_points() if isinstance(tide, HarmonicTide) else tide
    if len(points) < 2:
        raise ValueError("at least two tide observations required")
    previous = -math.inf
    for t, level in points:
        finite("increasing tide time", t, minimum=previous, strict=True)
        finite("tide level", level, minimum=-math.inf)
        previous = t

    low, high = hull_cd_m - max_gap_m, hull_cd_m - min_gap_m
    windows: list[tuple[float, float]] = []
    moves = []
    start, initial = points[0]
    held = min(max(hull_cd_m, initial + min_gap_m), initial + max_gap_m)
    if held != hull_cd_m:
        moves.append(JackMove(start, start, held - hull_cd_m, held))

    for (t0, a), (t1, b) in pairwise(points):

        def crossing(level):
            if level == a:
                return t0
            if level == b:
                return t1
            if isinstance(tide, HarmonicTide):

                def phase(z):
                    cosine = (z - tide.mean_cd_m) / tide.amplitude_m
                    return math.acos(max(-1.0, min(1.0, cosine)))

                return t0 + abs(phase(level) - phase(a)) * tide.period_h / math.tau
            return t0 + (t1 - t0) * (level - a) / (b - a)

        lower, upper = max(low, min(a, b)), min(high, max(a, b))
        if lower <= upper:
            left, right = (t0, t1) if a == b else sorted((crossing(lower), crossing(upper)))
            if windows and windows[-1][1] == left:
                left = windows.pop()[0]
            windows.append((left, right))

        target = min(max(held, b + min_gap_m), b + max_gap_m)
        if target != held:
            boundary = min_gap_m if target > held else max_gap_m
            onset = min(max(held - boundary, min(a, b)), max(a, b))
            moves.append(JackMove(crossing(onset), t1, target - held, target))
            held = target

    levels = [level for _, level in points]
    return TideWindow(
        tuple(windows), tuple(moves), hull_cd_m - max(levels), hull_cd_m - min(levels), initial
    )
