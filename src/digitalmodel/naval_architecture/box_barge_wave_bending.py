"""Box barge balanced on a cosine wave of the user's height (#9477).

Still water, hogging (crest amidships) and sagging (trough amidships) for a
wall-sided box barge of constant breadth. The wave surface is
``eta(x) = s * (H / 2) * cos(2 * pi * (x - L / 2) / wave_length)`` with
``s = +1`` (hogging), ``-1`` (sagging) or ``0`` (still water); ``H`` and the
wave length are the caller's. Local buoyancy per metre is
``rho * B * (T + theta * (x - L / 2) + eta(x))``. Mean draft ``T`` and trim
slope ``theta`` are solved so that force and moment balance the weight for
the load taken as linear between stations; shear and bending are the exact
integrals of that load (``still_water_sf_bm``), so frames between stations
match the station values. Positive moment denotes hogging.

This is the classical static balance on a wave (E. V. Lewis (ed.),
*Principles of Naval Architecture*, Vol. I, SNAME, longitudinal strength:
the ship poised on a trochoidal or cosine wave of its own length). No
classification-rule wave height or coefficient is built in. Not covered:
Smith correction for orbital pressure, dynamic and slamming loads, a hull
that is not wall-sided, and a waterline that reaches the deck edge or uncovers
the bottom, which are refused. ``box_barge_wave_load_strips`` gives the same
case as uniform ``LoadStrip`` pieces for the shell model. Kept apart from ``hull_girder_screening`` so
the reports that pin that file's digest stay reproducible.
"""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass
from math import isfinite, pi

import numpy as np

from digitalmodel.common import validate
from digitalmodel.naval_architecture.hull_girder_screening import (
    LoadStrip,
    StillWaterResult,
    _cumtrapz,
    _linear_closure,
    _moment,
    still_water_sf_bm,
)

_CASE_SIGN = {"still": 0.0, "hogging": 1.0, "sagging": -1.0}
# Trapezoidal integration of the cosine buoyancy needs a fine grid; 20 stations
# per wave length is the floor below which a wave case is refused.
_STATIONS_PER_WAVE = 20


def _draft_extrema(
    mean_draft: float, trim_slope: float, amplitude: float, k: float, mid: float
) -> np.ndarray:
    """Local drafts at the ends and every interior stationary point (#9495 review).

    d(u) = T + theta u + a cos(k u), u = x - mid in [-mid, mid]. Stationary
    where sin(k u) = theta / (a k); the stations alone can miss a trough.
    """
    u = [-mid, mid]
    if amplitude != 0.0:
        r = trim_slope / (amplitude * k)
        if abs(r) <= 1.0:
            period = 2.0 * pi / k
            for base in (np.arcsin(r) / k, (pi - np.arcsin(r)) / k):
                n0 = int(np.floor((-mid - base) / period))
                n1 = int(np.ceil((mid - base) / period))
                u.extend(
                    base + n * period for n in range(n0, n1 + 1)
                    if -mid <= base + n * period <= mid
                )
    uu = np.asarray(u)
    return mean_draft + trim_slope * uu + amplitude * np.cos(k * uu)


@dataclass(frozen=True)
class WeightStrip:
    """Uniform weight in t/m from the preceding end (initially x=0) to x_end_m."""

    x_end_m: float
    weight_t_per_m: float


def _positive(name: str, value: float) -> None:
    if not isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive")


def box_barge_wave_bending(
    strips: Sequence[WeightStrip],
    *,
    breadth_m: float,
    depth_m: float,
    water_density_t_m3: float,
    wave_height_m: float,
    wave_length_m: float,
    case: str,
    stations_per_strip: int = 400,
) -> StillWaterResult:
    """Shear and bending of a box barge in still water or poised on a wave.

    ``case`` is ``"still"``, ``"hogging"`` or ``"sagging"``. The wave height
    and length are the caller's (a wave as long as the barge is the usual
    choice); the still case ignores them after validation. Stations are
    paired at each weight step and spaced evenly inside each strip; the
    cosine buoyancy, linear between stations, converges with ``stations_per_strip``;
    a wave case with fewer than 20 stations per wave length is refused. The
    bottom and deck checks use the continuous waterline, not only the stations.
    ``equilibrium`` holds the case, wave, mean draft at midlength, trim slope
    and the least and greatest local drafts. The result feeds
    ``hull_girder_deflection`` directly.

    Supply finite real measurements. Breadth, depth, density and wavelength
    are positive. Wave height and strip weights per metre are nonnegative.
    WeightStrip ends increase from zero and total weight must be positive.
    stations_per_strip is an integer of at least two. Peaks include the
    zero-shear points between stations.
    """
    if not isinstance(case, str) or case not in _CASE_SIGN:
        raise ValueError("case must be 'still', 'hogging' or 'sagging'")
    breadth_m = validate.positive("breadth_m", breadth_m)
    depth_m = validate.positive("depth_m", depth_m)
    water_density_t_m3 = validate.positive("water_density_t_m3", water_density_t_m3)
    wave_length_m = validate.positive("wave_length_m", wave_length_m)
    wave_height_m = validate.non_negative("wave_height_m", wave_height_m)
    count = validate.positive("stations_per_strip", stations_per_strip)
    if not isinstance(stations_per_strip, (int, np.integer)) or count < 2:
        raise ValueError("stations_per_strip must be an integer of at least 2")
    if not isinstance(strips, Sequence) or not strips:
        raise ValueError("strips must be a nonempty sequence of WeightStrip records")

    xs: list[float] = []
    ws: list[float] = []
    start = 0.0
    for strip in strips:
        if not isinstance(strip, WeightStrip):
            raise ValueError("strips must contain WeightStrip records")
        end = validate.positive("x_end_m", strip.x_end_m)
        w = validate.non_negative("weight_t_per_m", strip.weight_t_per_m)
        if end <= start:
            raise ValueError("strip x_end_m must be strictly increasing from 0")
        pts = np.linspace(start, end, int(stations_per_strip) + 1)
        xs.extend(float(p) for p in pts)
        ws.extend([float(w)] * len(pts))
        start = end
    x = np.asarray(xs)
    weight = np.asarray(ws)
    if not np.any(weight > 0):
        raise ValueError("weight strips must give positive displacement")

    length = float(x[-1])
    mid = 0.5 * length
    if case != "still" and float(np.max(np.diff(x))) > wave_length_m / _STATIONS_PER_WAVE:
        raise ValueError(
            f"stations are too far apart to resolve the wave; give at least "
            f"{_STATIONS_PER_WAVE} stations per wave length (raise stations_per_strip)"
        )
    rho_b = water_density_t_m3 * breadth_m
    sign = _CASE_SIGN[case]
    eta = sign * 0.5 * wave_height_m * np.cos(2.0 * pi * (x - mid) / wave_length_m)
    wave_b = rho_b * eta

    # Linear part of the buoyancy balances what the wave buoyancy leaves.
    rest = weight - wave_b
    # Close force and moment with the same exact piecewise-linear integrals
    # that still_water_sf_bm and the frame evaluator use (review r7.1).
    linear = _linear_closure(x, _cumtrapz(rest, x)[-1], _moment(rest, x)[-1])
    mean_draft = float(np.interp(mid, x, linear) / rho_b)
    trim_slope = float((linear[-1] - linear[0]) / (rho_b * length))
    draft = _draft_extrema(
        mean_draft, trim_slope, sign * 0.5 * wave_height_m, 2.0 * pi / wave_length_m, mid
    )
    if float(np.min(draft)) <= 0.0:
        raise ValueError("the waterline uncovers the bottom; a box on a wave is not valid here")
    if float(np.max(draft)) > depth_m:
        raise ValueError("the waterline reaches the deck edge; deck immersion is not modelled")

    buoyancy = validate.non_negative_values("buoyancy", linear + wave_b)
    return still_water_sf_bm(
        x, weight, buoyancy, closure_correction=False, closure_tolerance=1e-9,
        equilibrium={
            "method": "box_on_cosine_wave",
            "case": case,
            "wave_height_m": float(wave_height_m),
            "wave_length_m": float(wave_length_m),
            "mean_draft_m": mean_draft,
            "trim_slope": trim_slope,
            "min_draft_m": float(np.min(draft)),
            "max_draft_m": float(np.max(draft)),
        },
    )


def box_barge_wave_load_strips(
    strips: Sequence[WeightStrip],
    *,
    breadth_m: float,
    depth_m: float,
    water_density_t_m3: float,
    wave_height_m: float,
    wave_length_m: float,
    case: str,
    pieces_per_strip: int = 20,
) -> tuple[LoadStrip, ...]:
    """Uniform weight and buoyancy pieces of a box barge poised on the wave.

    For the shell model of slice 2 (``BoxBargeShellInput.strips``), which
    takes piecewise-uniform loads. Each weight strip is cut into
    ``pieces_per_strip`` equal pieces. A piece's buoyancy is
    ``rho * B * (T + theta * u_mean + eta_mean)``, where ``u_mean`` and
    ``eta_mean`` are the exact means of ``x - L / 2`` and of the cosine wave
    surface over the piece. Mean draft ``T`` and trim slope ``theta`` are
    solved on these pieces, so weight and buoyancy balance in force and moment
    to rounding and pass ``still_water_from_strips``. The stepped buoyancy
    converges to ``box_barge_wave_bending`` as the pieces get shorter; it is a
    representation of that balance, not a second method. The bottom and deck
    checks use the continuous waterline of the solved ``T`` and ``theta``.
    One piece in all, and a wave case with fewer than 20 pieces per wave
    length, are refused: piece means would average the wave out.
    """
    if case not in _CASE_SIGN:
        raise ValueError("case must be 'still', 'hogging' or 'sagging'")
    for name, value in (("breadth_m", breadth_m), ("depth_m", depth_m),
                        ("water_density_t_m3", water_density_t_m3),
                        ("wave_length_m", wave_length_m)):
        _positive(name, value)
    if not isfinite(wave_height_m) or wave_height_m < 0:
        raise ValueError("wave_height_m must be finite and non-negative")
    if type(pieces_per_strip) is not int or pieces_per_strip < 1:
        raise ValueError("pieces_per_strip must be a positive integer")
    if not strips:
        raise ValueError("at least one weight strip is required")

    x0s: list[float] = []
    x1s: list[float] = []
    ws: list[float] = []
    start = 0.0
    for strip in strips:
        end, w = strip.x_end_m, strip.weight_t_per_m
        if not isfinite(end) or end <= start:
            raise ValueError("strip ends must be finite and strictly increasing from 0")
        if not isfinite(w) or w < 0:
            raise ValueError("weight per metre must be finite and non-negative")
        cuts = np.linspace(start, end, pieces_per_strip + 1)
        cuts[-1] = end  # keep the caller's strip end exactly
        x0s.extend(cuts[:-1])
        x1s.extend(cuts[1:])
        ws.extend([float(w)] * pieces_per_strip)
        start = end
    x0, x1, weight = np.asarray(x0s), np.asarray(x1s), np.asarray(ws)
    if not np.any(weight > 0):
        raise ValueError("weight strips must give positive displacement")

    if len(x1) < 2:
        raise ValueError(
            "at least two pieces are needed: one piece leaves the trim undetermined"
        )
    length = float(x1[-1])
    mid = 0.5 * length
    dx = x1 - x0
    # Relative 1e-9 allows the rounding of linspace at exactly 20 pieces per wave.
    if case != "still" and float(np.max(dx)) > wave_length_m / _STATIONS_PER_WAVE * (1 + 1e-9):
        raise ValueError(
            f"pieces are too long to resolve the wave; give at least "
            f"{_STATIONS_PER_WAVE} pieces per wave length (raise pieces_per_strip)"
        )
    u_mean = 0.5 * (x0 + x1) - mid
    amplitude = _CASE_SIGN[case] * 0.5 * wave_height_m
    k = 2.0 * pi / wave_length_m
    eta_mean = amplitude * (np.sin(k * (x1 - mid)) - np.sin(k * (x0 - mid))) / (k * dx)

    # Force and moment about midlength of the pieces, solved for T and theta.
    rho_b = water_density_t_m3 * breadth_m
    matrix = rho_b * np.array([[dx.sum(), (dx * u_mean).sum()],
                               [(dx * u_mean).sum(), (dx * u_mean**2).sum()]])
    rhs = np.array([
        (weight * dx).sum() - rho_b * (eta_mean * dx).sum(),
        (weight * dx * u_mean).sum() - rho_b * (eta_mean * dx * u_mean).sum(),
    ])
    mean_draft, trim_slope = (float(v) for v in np.linalg.solve(matrix, rhs))

    draft = _draft_extrema(mean_draft, trim_slope, amplitude, k, mid)
    if float(np.min(draft)) <= 0.0:
        raise ValueError("the waterline uncovers the bottom; a box on a wave is not valid here")
    if float(np.max(draft)) > depth_m:
        raise ValueError("the waterline reaches the deck edge; deck immersion is not modelled")

    buoyancy = rho_b * (mean_draft + trim_slope * u_mean + eta_mean)
    return tuple(
        LoadStrip(float(e), float(w), float(b)) for e, w, b in zip(x1, weight, buoyancy)
    )
