# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Coupled synthetic MBES patch test: swaths, matching, pre-checks and order.

Units: metres, seconds, degrees; depths positive down. Basis: NOAA Field
Procedures Manual (2020), section 1.5.6.2, pp. 26-28 (line geometries), with
the planar relations derived in docs/domains/subsea/survey_qa/patch_test_example.md
and IHO S-44 Edition 6.1.0 for the overlap screen (see :mod:`.s44`).

Planar first-order error model of a sounding. A line runs along world x with
``heading_sign`` s = +1 or -1, speed v and line offset y0. A beam's signed
across-track coordinate w maps to world ``y = y0 + s*w``. For a true seabed
point at depth z the reported sounding is::

    x_reported = x_true + s * (z*tan(pitch) + v*latency - w*tan(yaw))
    y_reported = y0 + s*w
    depth_reported = z + w*tan(roll)

These are the per-line relations of :mod:`.patch_test` written for every beam.
The model is not a ray-tracing or full rotation model; it is a synthetic test
bed for the estimators, not a real-survey calibration.

The default order (latency, pitch, roll, yaw) matters because reciprocal pitch
lines also carry the latency displacement ``2*v*latency``: pitch estimated
before latency is removed absorbs it. Roll and yaw are insensitive to the
others in this model (flat seabed and same-heading lines respectively).
"""

from __future__ import annotations

from dataclasses import dataclass, field
from math import isfinite, radians, tan
from typing import Callable, Mapping, Sequence

import numpy as np

from .patch_test import (
    ReciprocalSwaths,
    estimate_latency,
    estimate_pitch,
    estimate_roll,
    estimate_yaw,
)
from .s44 import S44_EDITION, maximum_tvu

STANDARD_ORDER = ("latency", "pitch", "roll", "yaw")
# Smallest change [m] of the rms profile difference across the shift search
# that counts as information about the shift (a numerical floor, not a survey
# tolerance; it separates exact flat or offset-only cases from real relief).
IDENTIFIABLE_RMS_M = 1e-6
# Largest distance [m] of the selected beam from nadir for pitch lines.
NADIR_TOLERANCE_M = 1e-9


class PatchTestPrecheckError(ValueError):
    """A pre-check failed; the message lists every failed condition."""


def _finite(value: float, name: str) -> float:
    try:
        result = float(value)
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(f"{name} must be finite") from exc
    if not isfinite(result):
        raise ValueError(f"{name} must be finite")
    return result


def _positive(value: float, name: str) -> float:
    result = _finite(value, name)
    if result <= 0:
        raise ValueError(f"{name} must be positive")
    return result


def _tan_deg(value: float, name: str) -> float:
    angle = _finite(value, name)
    if not -90 < angle < 90:
        raise ValueError(f"{name} must lie strictly between -90 and 90 degrees")
    return tan(radians(angle))


def _array(values, name: str) -> np.ndarray:
    result = np.array(values, dtype=float, copy=True).ravel()
    if not np.all(np.isfinite(result)):
        raise ValueError(f"{name} must be finite")
    result.setflags(write=False)
    return result


@dataclass(frozen=True)
class PatchBiases:
    """Angular biases in degrees and latency in seconds (signs: module model)."""

    roll_deg: float = 0.0
    pitch_deg: float = 0.0
    yaw_deg: float = 0.0
    latency_s: float = 0.0

    def __post_init__(self) -> None:
        for name in ("roll_deg", "pitch_deg", "yaw_deg"):
            _tan_deg(getattr(self, name), name)
        _finite(self.latency_s, "latency_s")


@dataclass(frozen=True)
class SyntheticSeabed:
    """Plane ``depth + along_slope*x`` with an optional Gaussian mound.

    The mound reduces depth by ``height*exp(-r**2/(2*radius**2))`` about
    (feature_x_m, feature_y_m). All values are synthetic inputs.
    """

    depth_m: float
    along_slope: float = 0.0
    feature_x_m: float | None = None
    feature_y_m: float | None = None
    feature_height_m: float = 0.0
    feature_radius_m: float = 1.0

    def __post_init__(self) -> None:
        _positive(self.depth_m, "depth_m")
        _finite(self.along_slope, "along_slope")
        _finite(self.feature_height_m, "feature_height_m")
        _positive(self.feature_radius_m, "feature_radius_m")
        has_x, has_y = self.feature_x_m is not None, self.feature_y_m is not None
        if has_x != has_y:
            raise ValueError("feature_x_m and feature_y_m must be given together")
        if has_x:
            _finite(self.feature_x_m, "feature_x_m")
            _finite(self.feature_y_m, "feature_y_m")

    def depth(self, x, y) -> np.ndarray:
        """True depth [m] at world coordinates; refuses a non-positive depth."""
        x, y = np.asarray(x, dtype=float), np.asarray(y, dtype=float)
        z = self.depth_m + self.along_slope * x
        if self.feature_x_m is not None:
            r2 = (x - self.feature_x_m) ** 2 + (y - self.feature_y_m) ** 2
            z = z - self.feature_height_m * np.exp(-r2 / (2.0 * self.feature_radius_m**2))
        if not np.all(z > 0):
            raise ValueError("synthetic seabed depth must stay positive along the line")
        return z


@dataclass(frozen=True)
class SwathLine:
    """Reported soundings of one survey line, flattened ping-major.

    ``beam_m`` is the signed across-track coordinate w of each sounding;
    ``time_s`` is the ping time stamp of each sounding.
    """

    heading_sign: int
    speed_m_s: float
    line_offset_m: float
    time_s: np.ndarray
    beam_m: np.ndarray
    x_m: np.ndarray
    y_m: np.ndarray
    depth_m: np.ndarray

    def __post_init__(self) -> None:
        if self.heading_sign not in (1, -1) or isinstance(self.heading_sign, bool):
            raise ValueError("heading_sign must be +1 or -1")
        _positive(self.speed_m_s, "speed_m_s")
        _finite(self.line_offset_m, "line_offset_m")
        names = ("time_s", "beam_m", "x_m", "y_m", "depth_m")
        for name in names:
            object.__setattr__(self, name, _array(getattr(self, name), name))
        if len({len(getattr(self, name)) for name in names}) != 1 or len(self.x_m) == 0:
            raise ValueError("sounding arrays must be non-empty and of equal length")
        if not np.all(self.depth_m > 0):
            raise ValueError("depth_m must be positive")


def synthetic_line(
    seabed: SyntheticSeabed,
    biases: PatchBiases,
    *,
    heading_sign: int,
    speed_m_s: float,
    line_offset_m: float,
    x_start_m: float,
    x_end_m: float,
    ping_spacing_m: float,
    beams_m: Sequence[float],
    depth_noise_m: Callable[[int], Sequence[float]] | Sequence[float] | None = None,
) -> SwathLine:
    """Generate one line over ``seabed`` with the injected ``biases``.

    Pings run from x_start_m to x_end_m in the heading direction, one every
    ping_spacing_m; time is distance run divided by speed. Noise, when given,
    is an explicit additive depth array (one value per sounding, ping-major).
    None means exactly zero noise; the generator draws no random numbers.
    """
    s = heading_sign
    if s not in (1, -1) or isinstance(s, bool):
        raise ValueError("heading_sign must be +1 or -1")
    speed = _positive(speed_m_s, "speed_m_s")
    y0 = _finite(line_offset_m, "line_offset_m")
    start, end = _finite(x_start_m, "x_start_m"), _finite(x_end_m, "x_end_m")
    step = _positive(ping_spacing_m, "ping_spacing_m")
    if (end - start) * s <= 0:
        raise ValueError("x_end_m must lie ahead of x_start_m in the heading direction")
    beams = _array(beams_m, "beams_m")
    if len(beams) == 0 or len(set(beams.tolist())) != len(beams):
        raise ValueError("beams_m must be non-empty and distinct")
    n_ping = int(np.floor(abs(end - start) / step + 1e-9)) + 1
    run = np.arange(n_ping) * step
    x_ping = start + s * run
    t_ping = run / speed
    x_true = np.repeat(x_ping, len(beams))
    w = np.tile(beams, n_ping)
    y = y0 + s * w
    z = seabed.depth(x_true, y)
    noise = np.zeros_like(z) if depth_noise_m is None else _array(depth_noise_m, "depth_noise_m")
    if noise.shape != z.shape:
        raise ValueError("depth_noise_m must have one value per sounding")
    tr, tp, th = (_tan_deg(biases.roll_deg, "roll_deg"), _tan_deg(biases.pitch_deg, "pitch_deg"),
                  _tan_deg(biases.yaw_deg, "yaw_deg"))
    along = z * tp + speed * biases.latency_s - w * th
    return SwathLine(s, speed, y0, np.repeat(t_ping, len(beams)), w, x_true + s * along, y,
                     z + w * tr + noise)


def correct_line(line: SwathLine, biases: PatchBiases) -> SwathLine:
    """Invert the error model: roll first (depth), then the along-track terms."""
    tr, tp, th = (_tan_deg(biases.roll_deg, "roll_deg"), _tan_deg(biases.pitch_deg, "pitch_deg"),
                  _tan_deg(biases.yaw_deg, "yaw_deg"))
    depth = line.depth_m - line.beam_m * tr
    along = depth * tp + line.speed_m_s * _finite(biases.latency_s, "latency_s") - line.beam_m * th
    return SwathLine(line.heading_sign, line.speed_m_s, line.line_offset_m, line.time_s,
                     line.beam_m, line.x_m - line.heading_sign * along, line.y_m, depth)


def _add(a: PatchBiases, b: PatchBiases) -> PatchBiases:
    """Sum of tangents for angles, sum for latency (planar model is linear in them)."""
    def angle(x, y):
        return float(np.degrees(np.arctan(tan(radians(x)) + tan(radians(y)))))

    return PatchBiases(angle(a.roll_deg, b.roll_deg), angle(a.pitch_deg, b.pitch_deg),
                       angle(a.yaw_deg, b.yaw_deg), a.latency_s + b.latency_s)


def nearest_beam(line: SwathLine, beam_m: float) -> float:
    """The line's beam nearest beam_m; a tie takes the smaller beam coordinate.

    Selection is over the sorted distinct beams, so it does not depend on the
    acquisition order. Every estimator uses this one selection for both the
    profile and the beam's lever arm.
    """
    beams = np.unique(line.beam_m)
    return float(beams[np.argmin(np.abs(beams - _finite(beam_m, "beam_m")))])


def beam_profile(line: SwathLine, beam_m: float) -> tuple[np.ndarray, np.ndarray]:
    """Along-track profile (reported x ascending, depth) of the beam nearest beam_m."""
    mask = line.beam_m == nearest_beam(line, beam_m)
    order = np.argsort(line.x_m[mask], kind="stable")
    return line.x_m[mask][order], line.depth_m[mask][order]


def match_shift(
    first: tuple[np.ndarray, np.ndarray],
    second: tuple[np.ndarray, np.ndarray],
    *,
    max_shift_m: float,
    fit_offset: bool,
) -> float:
    """Shift dx = x_first - x_second that best maps the second profile onto the first.

    Minimises the mean squared depth difference z_first(x) - z_second(x - dx)
    (less its mean when fit_offset) over the first profile's points that stay
    inside the second profile for every trial shift, so the comparison set does
    not change with dx. The matched profiles need relief (see require_relief).

    The search is exact. Linear interpolation is linear between the breakpoints
    dx = x_first[i] - x_second[j], so every residual (also after removing its
    mean) is linear in dx there and the cost is quadratic. The minimum of each
    piece over +/-max_shift_m, endpoints and flat pieces included, is found in
    closed form; so is the set of shifts whose rms lies within
    IDENTIFIABLE_RMS_M of the best.

    Refused, rather than returned, when the shift is not identifiable:

    * the retained first-profile points vary by less than IDENTIFIABLE_RMS_M
      (less their best-fit line when fit_offset), e.g. a feature outside the
      compared stretch, a flat bed, or a plane slope with a free offset;
    * the rms depth difference changes by less than IDENTIFIABLE_RMS_M over
      the whole search;
    * the shifts within IDENTIFIABLE_RMS_M rms of the best are not one
      connected stretch (several equally good minima, e.g. a periodic
      profile), or reach more than a quarter of the second profile's smallest
      nonzero point spacing from the optimum (a plateau);
    * any flat piece wider than 1e-9 * max(1, max_shift_m) m lies within
      IDENTIFIABLE_RMS_M rms of the best (an exact plateau);
    * two or more distinct shifts, more than 1e-9 * max(1, max_shift_m) m
      apart, reach the best rms at numerical precision (tied exact minima,
      however close together and whatever the band's width; residuals use
      local x differences, so this holds at map coordinates too);

    and when the optimum lies on the search boundary (the true shift may lie
    outside +/-max_shift_m). IDENTIFIABLE_RMS_M is a numerical floor: noisy
    data are not screened for a noise-level plateau, since no noise level is
    assumed.
    """
    xa, za = (np.asarray(v, dtype=float) for v in first)
    xb, zb = (np.asarray(v, dtype=float) for v in second)
    limit = _positive(max_shift_m, "max_shift_m")
    keep = (xa >= xb[0] + limit) & (xa <= xb[-1] - limit)
    if np.count_nonzero(keep) < 3:
        raise ValueError("profiles do not overlap over the shift search range")
    xa, za = xa[keep], za[keep]

    unidentifiable = (
        "shift is not identifiable: {why} over +/-" + f"{limit:g} m"
        + (" after removing the vertical offset" if fit_offset else "")
        + " (seabed lacks along-track relief for this test)")
    # The retained first-profile points are the only data the cost compares; a
    # profile without relief there matches any stretch of equal depth.
    if fit_offset:
        # With a free offset a plane slope is matched by every shift as well,
        # so only the departure from the best-fit line carries information.
        info = float(np.ptp(za - np.polyval(np.polyfit(xa, za, 1), xa)))
    else:
        info = float(np.ptp(za))
    if info < IDENTIFIABLE_RMS_M:
        raise ValueError(unidentifiable.format(
            why=f"the retained profile varies by less than {IDENTIFIABLE_RMS_M:g} m"))

    # Second profile per segment j: z = zb[j] + s (x - xb[j]).
    length = np.diff(xb)
    slope = np.divide(np.diff(zb), length, out=np.zeros_like(length), where=length > 0)
    knots = (xa[:, None] - xb[None, :]).ravel()
    knots = np.unique(np.concatenate(([-limit, limit], knots[np.abs(knots) < limit])))
    lo, hi = knots[:-1], knots[1:]
    mid = 0.5 * (lo + hi)
    # Residual of point i on piece k: a[k, i] + b[k, i] * (dx - mid[k]).
    j = np.clip(np.searchsorted(xb, xa[None, :] - mid[:, None], side="right") - 1,
                0, len(xb) - 2)
    b = slope[j]
    # Local differences only: an absolute-x intercept cancels terms the size of
    # the map coordinate (5e5 m) and loses more than the tie precision below.
    a = (za[None, :] - zb[j]) - b * ((xa[None, :] - xb[j]) - mid[:, None])
    if fit_offset:
        a = a - a.mean(axis=1, keepdims=True)
        b = b - b.mean(axis=1, keepdims=True)
    curv = np.mean(b * b, axis=1)

    def cost(t):  # t: local shift dx - mid per piece
        r = a + b * t[:, None]
        return np.mean(r * r, axis=1)

    with np.errstate(divide="ignore", invalid="ignore"):
        vertex = np.where(curv > 0, -np.mean(a * b, axis=1) / curv, 0.0)
    t0 = np.clip(vertex, lo - mid, hi - mid)  # flat piece: its lower end
    piece_min = cost(t0)
    best = int(np.argmin(piece_min))
    result = float(mid[best] + t0[best])
    best_rms = float(np.sqrt(piece_min[best]))
    # A convex quadratic peaks at a piece end.
    worst_rms = float(np.sqrt(max(cost(lo - mid).max(), cost(hi - mid).max())))
    if worst_rms - best_rms < IDENTIFIABLE_RMS_M:
        raise ValueError(unidentifiable.format(
            why=f"the profiles' rms depth difference changes by less than "
                f"{IDENTIFIABLE_RMS_M:g} m"))

    # Shifts with rms < best_rms + IDENTIFIABLE_RMS_M on each piece: about t0
    # the cost is piece_min + 2 g u + curv u**2 (u = t - t0), below T between
    # two roots (stable forms; infinite on a flat piece).
    level = (best_rms + IDENTIFIABLE_RMS_M) ** 2
    near = piece_min < level
    # A flat piece wider than tiny inside that band is an interval of equally
    # good shifts; every such piece is checked, since
    # the first winner may be a sloping piece that ends on the plateau.
    tiny = 1e-9 * max(1.0, limit)
    flat = near & (np.sqrt(curv) * (hi - lo) < tiny) & (hi - lo > tiny)
    if np.any(flat):
        # Report each separate plateau; flat pieces sharing a knot form one.
        f_lo, f_hi = lo[flat], hi[flat]
        brk = np.flatnonzero(f_lo[1:] > f_hi[:-1] + tiny) + 1
        spans = " and ".join(f"[{s:.6g}, {e:.6g}] m" for s, e in zip(
            f_lo[np.r_[0, brk]], f_hi[np.r_[brk - 1, len(f_hi) - 1]]))
        raise ValueError(
            f"shift is not identifiable: every shift in {spans} fits within "
            f"{IDENTIFIABLE_RMS_M:g} m rms (a plateau)")
    # Distinct global minimisers at numerical precision are a tie however close
    # together they lie; the band tests below only measure the band's extent.
    # A minimum on a shared knot appears once per adjacent piece: count it once.
    precision = 64 * np.finfo(float).eps * max(1.0, float(np.max(np.abs(za))))
    tied = np.sort((mid + t0)[np.sqrt(piece_min) <= best_rms + precision])
    distinct = tied[np.r_[True, np.diff(tied) > tiny]]
    if len(distinct) > 1:
        raise ValueError(
            "shift is not identifiable: shifts "
            + ", ".join(f"{d:.6g}" for d in distinct)
            + f" m fit equally well (rms {best_rms:.3g} m; several equally good minima)")
    room = level - piece_min[near]
    g = np.mean((a[near] + b[near] * t0[near, None]) * b[near], axis=1)
    root = np.sqrt(g * g + curv[near] * room)
    with np.errstate(divide="ignore"):
        up = np.where(root + g > 0, room / (root + g), np.inf)
        down = np.where(root - g > 0, -room / (root - g), -np.inf)
    start = np.maximum(lo[near], mid[near] + t0[near] + down)
    end = np.minimum(hi[near], mid[near] + t0[near] + up)
    order = np.argsort(start)
    start, end = start[order], end[order]
    gap = start[1:] > np.maximum.accumulate(end)[:-1] + 1e-9 * max(1.0, limit)
    resolution = float(np.min(length[length > 0])) / 4.0
    if np.any(gap) or max(result - start[0], end.max() - result) > resolution:
        raise ValueError(
            "shift is not identifiable: shifts from "
            f"{start[0]:.6g} to {end.max():.6g} m match within {IDENTIFIABLE_RMS_M:g} m "
            "rms (a plateau or several equally good minima)")
    if limit - abs(result) <= 1e-6 * max(1.0, limit):
        raise ValueError(f"shift optimum lies on the search boundary +/-{limit:g} m; "
                         "widen max_shift_m")
    return result


def require_relief(line: SwathLine, *, minimum_relief_m: float, beam_m: float = 0.0) -> None:
    """Pitch and latency need along-track relief: depth range >= minimum_relief_m."""
    minimum = _positive(minimum_relief_m, "minimum_relief_m")
    _, z = beam_profile(line, beam_m)
    relief = float(z.max() - z.min())
    if relief < minimum:
        raise PatchTestPrecheckError(
            f"seabed unsuitable: along-track relief {relief:.4g} m is below the "
            f"required {minimum:.4g} m (pitch and latency need a slope or feature)")


def require_flat(first: SwathLine, second: SwathLine, *, maximum_relief_m: float) -> None:
    """Roll needs a flat seabed: the two lines' mean depth per beam position,
    in which the opposing roll terms cancel, may vary by at most maximum_relief_m."""
    maximum = _positive(maximum_relief_m, "maximum_relief_m")
    y, zf, zr = _reciprocal_beam_means(first, second)
    mean = (zf + zr) / 2.0
    across = float(mean.max() - mean.min())
    along = max(float(np.ptp(line.depth_m[line.beam_m == b]))
                for line in (first, second) for b in np.unique(line.beam_m))
    relief = max(across, along)
    if relief > maximum:
        raise PatchTestPrecheckError(
            f"seabed unsuitable: relief {relief:.4g} m exceeds the allowed "
            f"{maximum:.4g} m for a roll test (needs a flat seabed)")


@dataclass(frozen=True)
class SurveyMetadata:
    """Acquisition metadata that a patch test needs before any estimate.

    sensor_offsets_m maps a sensor name to its (x, y, z) lever arm in metres;
    sound_velocity_profile is a sequence of (depth m, sound speed m/s) pairs;
    navigation_time_s are the position time stamps used for all lines.
    """

    sensor_offsets_m: Mapping[str, Sequence[float]] | None
    sound_velocity_profile: Sequence[Sequence[float]] | None
    navigation_time_s: Sequence[float] | None
    required_sensors: tuple[str, ...] = field(
        default=("transducer", "motion_sensor", "position_antenna"))


def check_metadata(meta: SurveyMetadata, lines: Sequence[SwathLine]) -> None:
    """Refuse missing offsets, sound velocity or unsynchronised time stamps.

    All failures are collected and raised together; nothing is defaulted.
    Synchronised here means every ping time lies inside the navigation record.
    """
    problems = []
    offsets = meta.sensor_offsets_m
    if not offsets:
        problems.append("sensor offsets missing")
    else:
        for sensor in meta.required_sensors:
            arm = offsets.get(sensor)
            if arm is None:
                problems.append(f"sensor offset missing for {sensor}")
            elif len(arm) != 3 or not all(isfinite(float(v)) for v in arm):
                problems.append(f"sensor offset for {sensor} must be three finite values")
    svp = meta.sound_velocity_profile
    if not svp:
        problems.append("sound-velocity profile missing")
    else:
        try:
            table = np.array(svp, dtype=float)
        except (TypeError, ValueError):
            table = None
        if table is None or table.ndim != 2 or table.shape[1] != 2 or len(table) < 2:
            problems.append("sound-velocity profile must hold at least two (depth, speed) pairs")
        elif not np.all(np.isfinite(table)) or np.any(table[:, 1] <= 0):
            problems.append("sound-velocity profile must be finite with positive speeds")
        elif np.any(np.diff(table[:, 0]) <= 0):
            problems.append("sound-velocity profile depths must increase strictly")
    nav = meta.navigation_time_s
    if nav is None or len(nav) < 2:
        problems.append("navigation time stamps missing")
        nav = None
    else:
        nav = np.array(nav, dtype=float)
        if not np.all(np.isfinite(nav)) or np.any(np.diff(nav) <= 0):
            problems.append("navigation time stamps must be finite and strictly increasing")
            nav = None
    for index, line in enumerate(lines):
        # A ping is a run of equal time stamps; one ping holds each beam once.
        starts = np.flatnonzero(np.r_[True, np.diff(line.time_s) != 0, True])
        if any(len(np.unique(line.beam_m[a:b])) != b - a
               for a, b in zip(starts[:-1], starts[1:])):
            problems.append(f"line {index}: ping time stamps repeat a beam within one time "
                            "stamp (pings collapsed onto one time)")
        pings = np.unique(line.time_s)
        ordered = line.time_s[np.r_[True, np.diff(line.time_s) != 0]]
        if len(ordered) != len(pings) or np.any(np.diff(ordered) <= 0):
            problems.append(f"line {index}: ping time stamps are not monotonic")
        if nav is not None and (pings[0] < nav[0] or pings[-1] > nav[-1]):
            problems.append(f"line {index}: ping times fall outside the navigation record "
                            "(not synchronised)")
    if problems:
        raise PatchTestPrecheckError("; ".join(problems))


def _reciprocal_beam_means(first: SwathLine, second: SwathLine):
    if first.heading_sign != -second.heading_sign:
        raise ValueError("roll lines must have reciprocal headings")
    if first.line_offset_m != second.line_offset_m:
        raise ValueError("roll lines must run along the same line offset")
    y = np.unique(first.y_m)
    if not np.array_equal(y, np.unique(second.y_m)):
        raise ValueError("roll lines must share the same beam positions")
    zf = np.array([first.depth_m[first.y_m == v].mean() for v in y])
    zr = np.array([second.depth_m[second.y_m == v].mean() for v in y])
    return y, zf, zr


def estimate_roll_from_lines(first: SwathLine, second: SwathLine) -> float:
    """Roll [deg] from reciprocal lines over a flat seabed (estimate_roll fit).

    Depths are averaged per beam position along the line; the fit uses the
    first line's across-track axis, so the sign follows its heading.
    """
    y, zf, zr = _reciprocal_beam_means(first, second)
    roll = estimate_roll(ReciprocalSwaths(first.heading_sign * (y - first.line_offset_m),
                                          zf, zr)).roll_deg
    return roll


def estimate_pitch_from_lines(first: SwathLine, second: SwathLine, *, max_shift_m: float) -> float:
    """Pitch [deg] from reciprocal lines at equal speed over a slope or feature.

    Any uncorrected latency adds 2*v*latency to the measured shift; correct
    latency first (STANDARD_ORDER).
    """
    if first.heading_sign != -second.heading_sign:
        raise ValueError("pitch lines must have reciprocal headings")
    if first.speed_m_s != second.speed_m_s:
        raise ValueError("pitch lines must run at the same speed")
    if first.line_offset_m != second.line_offset_m:
        raise ValueError("pitch lines must run along the same line offset")
    # The reciprocal relation assumes both profiles follow the common nadir
    # track; an off-nadir beam lies on opposite sides of the track on the two
    # lines and brings yaw and roll into the shift.
    for line in (first, second):
        if abs(nearest_beam(line, 0.0)) > NADIR_TOLERANCE_M:
            raise ValueError("pitch lines need a nadir beam (w = 0) so both profiles share "
                             "the nadir track")
    a, b = beam_profile(first, 0.0), beam_profile(second, 0.0)
    shift = match_shift(a, b, max_shift_m=max_shift_m, fit_offset=False)
    depth = float(np.mean(a[1]))
    return estimate_pitch(first.heading_sign * shift, depth_m=depth)


def estimate_latency_from_lines(first: SwathLine, second: SwathLine, *, max_shift_m: float) -> float:
    """Latency [s] from the same line run at two speeds over a slope or feature."""
    if first.heading_sign != second.heading_sign:
        raise ValueError("latency lines must share a heading")
    if first.line_offset_m != second.line_offset_m:
        raise ValueError("latency lines must run along the same line offset")
    if nearest_beam(first, 0.0) != nearest_beam(second, 0.0):
        raise ValueError("latency lines must profile the same beam")
    shift = match_shift(beam_profile(first, 0.0), beam_profile(second, 0.0),
                        max_shift_m=max_shift_m, fit_offset=False)
    return estimate_latency(first.heading_sign * shift, first_speed_m_s=first.speed_m_s,
                            second_speed_m_s=second.speed_m_s)


def estimate_yaw_from_lines(
    first: SwathLine,
    second: SwathLine,
    *,
    feature_y_m: float,
    max_shift_m: float,
    y_tolerance_m: float,
) -> float:
    """Yaw [deg] from adjacent same-heading, same-speed lines past a feature.

    The beam of each line nearest feature_y_m is matched along track with a
    free vertical offset (roll and depth differences between beams). Both
    beams must lie within y_tolerance_m of each other; no default is assumed.
    """
    if first.heading_sign != second.heading_sign:
        raise ValueError("yaw lines must share a heading")
    if first.speed_m_s != second.speed_m_s:
        raise ValueError("yaw lines must run at the same speed")
    if first.line_offset_m == second.line_offset_m:
        raise ValueError("yaw lines must be offset across track")
    target = _finite(feature_y_m, "feature_y_m")
    s = first.heading_sign
    # One selection per line, reused for the profile, the gap and the lever arm.
    w1 = nearest_beam(first, s * (target - first.line_offset_m))
    w2 = nearest_beam(second, s * (target - second.line_offset_m))
    xa, za = beam_profile(first, w1)
    xb, zb = beam_profile(second, w2)
    gap = abs((first.line_offset_m + s * w1) - (second.line_offset_m + s * w2))
    if gap > _finite(y_tolerance_m, "y_tolerance_m"):
        raise ValueError(f"matched beams are {gap:.4g} m apart across track; "
                         "the feature is not covered by both lines at one position")
    shift = match_shift((xa, za), (xb, zb), max_shift_m=max_shift_m, fit_offset=True)
    return estimate_yaw(s * shift, first_across_track_m=w1, second_across_track_m=w2)


@dataclass(frozen=True)
class PatchTestLines:
    """The four line pairs of a patch test, each over a suitable seabed."""

    latency: tuple[SwathLine, SwathLine]
    pitch: tuple[SwathLine, SwathLine]
    roll: tuple[SwathLine, SwathLine]
    yaw: tuple[SwathLine, SwathLine]


@dataclass(frozen=True)
class PatchTestResult:
    """Cumulative estimates in the order they were made."""

    biases: PatchBiases
    order: tuple[str, ...]


def run_patch_test(
    lines: PatchTestLines,
    *,
    max_shift_m: float,
    yaw_feature_y_m: float,
    yaw_y_tolerance_m: float,
    order: Sequence[str] = STANDARD_ORDER,
) -> PatchTestResult:
    """Estimate each parameter in ``order``, correcting every line before the next.

    The default is the order latency, pitch, roll, yaw. Another
    permutation is accepted only to demonstrate order dependence.
    """
    order = tuple(order)
    if sorted(order) != sorted(STANDARD_ORDER):
        raise ValueError(f"order must be a permutation of {STANDARD_ORDER}")
    found = PatchBiases()
    for name in order:
        pair = tuple(correct_line(line, found) for line in getattr(lines, name))
        if name == "latency":
            step = PatchBiases(latency_s=estimate_latency_from_lines(*pair, max_shift_m=max_shift_m))
        elif name == "pitch":
            step = PatchBiases(pitch_deg=estimate_pitch_from_lines(*pair, max_shift_m=max_shift_m))
        elif name == "roll":
            step = PatchBiases(roll_deg=estimate_roll_from_lines(*pair))
        else:
            step = PatchBiases(yaw_deg=estimate_yaw_from_lines(
                *pair, feature_y_m=yaw_feature_y_m, max_shift_m=max_shift_m,
                y_tolerance_m=yaw_y_tolerance_m))
        found = _add(found, step)
    return PatchTestResult(found, order)


@dataclass(frozen=True)
class OverlapCheck:
    """Overlap depth differences of two lines against IHO S-44 TVU_max.

    A screening comparison of gridded depth differences with TVU_max at each
    cell's mean depth; it is not a total propagated uncertainty assessment.
    """

    order: str
    edition: str
    cell_count: int
    max_abs_difference_m: float
    min_tvu_m: float
    fraction_within: float
    all_within: bool


def overlap_check(a: SwathLine, b: SwathLine, *, cell_size_m: float, order: str) -> OverlapCheck:
    """Grid both lines into square cells and compare mean depths per shared cell."""
    size = _positive(cell_size_m, "cell_size_m")

    def grid(line):
        keys = np.stack([np.floor(line.x_m / size), np.floor(line.y_m / size)], axis=1)
        cells = {}
        for key, z in zip(map(tuple, keys.astype(np.int64)), line.depth_m):
            cells.setdefault(key, []).append(z)
        return {key: float(np.mean(v)) for key, v in cells.items()}

    ga, gb = grid(a), grid(b)
    shared = sorted(set(ga) & set(gb))
    if not shared:
        raise ValueError("lines share no overlap cells")
    diff = np.array([ga[k] - gb[k] for k in shared])
    tvu = np.array([maximum_tvu((ga[k] + gb[k]) / 2.0, order) for k in shared])
    within = np.abs(diff) <= tvu
    return OverlapCheck(order, S44_EDITION, len(shared), float(np.max(np.abs(diff))),
                        float(np.min(tvu)), float(np.mean(within)), bool(np.all(within)))
