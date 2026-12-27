# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Equilibrium scour depth below a pipeline in current, waves or both.

Source: Larsen, Fuhrman and Sumer (2016), "Simulation of Wave-Plus-Current Scour
beneath Submarine Pipelines", J. Waterway, Port, Coastal, Ocean Eng. 142(5),
doi:10.1061/(ASCE)WW.1943-5460.0000338. Equation and page numbers below are those
of the public author version. The paper restates the laboratory fits of Sumer and
Fredsoe (1990, 1996) and checks them with a numerical model.

These are research fits to laboratory tests, not a design code. They describe a
pipe resting on a sand bed, with flow at right angles to it. The function does not
check that the sand moves: below the threshold the depth can be smaller. It does
not cover a buried or raised pipe, clay, scour along the pipe, or how long the
scour takes. ``scour.pipeline_scour_depth`` gives the sand motion check.
"""

from __future__ import annotations

from dataclasses import dataclass
import math

# Equation 4, page 7: current-only S/D is 0.6, with a standard deviation of 0.2.
CURRENT_MEAN_RATIO = 0.6
CURRENT_STD_RATIO = 0.2
# Table 1, page 14: KC range over which the paper checked the combined-flow fit.
KC_CHECKED_RANGE = (5.6, 51.0)


@dataclass(frozen=True)
class PipelineScourDepth:
    """Mean equilibrium scour depth with its one standard deviation scatter.

    ``in_checked_range`` is False when waves affect the result and KC lies outside
    the range the source checked. Treat the depth as an extrapolation then.
    """

    scour_depth_m: float
    standard_deviation_m: float
    keulegan_carpenter: float
    current_ratio: float
    wave_factor: float
    in_checked_range: bool


def _number(name: str, value: float, *, positive: bool) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    if not math.isfinite(value) or value < 0 or (positive and value == 0):
        raise ValueError(f"{name} must be finite and {'positive' if positive else 'nonnegative'}")
    return float(value)


def _snap_ratio(ratio: float) -> float:
    # Preserve the lower branch at an exact velocity-ratio boundary.
    for limit in (0.4, 0.7):
        if abs(ratio - limit) <= 2 * math.ulp(limit):
            return limit
    return ratio


def wave_factor(keulegan_carpenter: float, current_ratio: float) -> float:
    """Return F, the scour depth divided by its current-only value.

    Equations 14 to 16, pages 16 and 17. ``current_ratio`` is m = Uc/(Uc + Um):
    0 for waves alone and 1 for current alone. F is 1 for m above 0.7.
    """
    kc = _number("keulegan_carpenter", keulegan_carpenter, positive=False)
    m = _snap_ratio(_number("current_ratio", current_ratio, positive=False))
    if m > 1:
        raise ValueError("current_ratio must not exceed 1")
    if m > 0.7:
        return 1.0
    if m <= 0.4:
        a = 0.557 - 0.912 * (m - 0.25) ** 2
        b = -1.14 + 2.24 * (m - 0.25) ** 2
    else:
        a = -2.14 * m + 1.46
        b = 3.3 * m - 2.5
    if kc == 0:
        raise ValueError("keulegan_carpenter must be positive when waves matter")
    return 5 / 3 * kc**a * math.exp(2.3 * b)


def pipeline_equilibrium_scour(
    *,
    pipe_diameter_m: float,
    current_velocity_ms: float,
    wave_velocity_ms: float = 0.0,
    wave_period_s: float | None = None,
) -> PipelineScourDepth:
    """Return the equilibrium scour depth below a pipe resting on sand.

    Args:
        pipe_diameter_m: Outside diameter, including coating.
        current_velocity_ms: Undisturbed current at the height of the pipe centre.
        wave_velocity_ms: Amplitude of the wave velocity at the bed.
        wave_period_s: Wave period; required when there are waves.

    Returns:
        The mean depth Se = 0.6 D F (equations 4 and 13) and 0.2 D F, its standard
        deviation, as in the source's example on page 31. Both are zero without flow.
    """
    diameter = _number("pipe_diameter_m", pipe_diameter_m, positive=True)
    current = _number("current_velocity_ms", current_velocity_ms, positive=False)
    wave = _number("wave_velocity_ms", wave_velocity_ms, positive=False)
    if wave_period_s is not None:
        _number("wave_period_s", wave_period_s, positive=True)
    if wave and wave_period_s is None:
        raise ValueError("wave_period_s is required when there are waves")
    if not wave and not current:
        return PipelineScourDepth(0.0, 0.0, 0.0, 0.0, 0.0, True)
    kc = wave * wave_period_s / diameter if wave else 0.0
    ratio = _snap_ratio(current / (current + wave))
    factor = wave_factor(kc, ratio)
    low, high = KC_CHECKED_RANGE
    return PipelineScourDepth(
        scour_depth_m=CURRENT_MEAN_RATIO * diameter * factor,
        standard_deviation_m=CURRENT_STD_RATIO * diameter * factor,
        keulegan_carpenter=kc,
        current_ratio=ratio,
        wave_factor=factor,
        in_checked_range=ratio > 0.7 or low <= kc <= high,
    )
