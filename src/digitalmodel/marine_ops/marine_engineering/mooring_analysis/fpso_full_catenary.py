"""Catenary setup helpers for the FPSO full mooring workflow."""

from __future__ import annotations

from math import isfinite
from typing import Callable

import numpy as np

from .component_database import ChainProperties


def baseline_bounds(
    solver: object,
    solve_line: Callable,
    chain: ChainProperties,
    water_depth: float,
    line_length: float,
    pretension: float,
    max_span: float,
) -> tuple[float, float]:
    weight = chain.weight_force_water
    for name, value in (("line_length", line_length), ("pretension", pretension),
                        ("max_span", max_span), ("weight", weight)):
        if not isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and positive")
    if not isfinite(water_depth) or water_depth < 0:
        raise ValueError("water_depth must be finite and nonnegative")
    if line_length <= water_depth:
        raise ValueError("line_length must exceed water_depth for a positive span")

    # With the anchor on the bed, the reach of a slack line tends to
    # line_length - water_depth as H -> 0 (grounded part plus a vertical
    # hang); shorter spans have no catenary solution (#4278 item 3).
    min_span = line_length - water_depth
    low = None
    for fraction in (0.1, *np.linspace(0.2, 0.9, 15), 0.95, 1.0):
        span = max_span * float(fraction)
        try:
            tension = solve_line(solver, line_length, span, water_depth, weight, chain)
        except ValueError:
            if span <= min_span:
                continue  # Slack: below the minimum reach, H -> 0 < pretension.
            raise
        horizontal = tension["horizontal_tension_N"]
        if not isfinite(horizontal):
            raise ValueError("nonfinite line tension in pretension bracket")
        if horizontal == pretension:
            return span, span
        if horizontal > pretension:
            if low is None:
                raise ValueError("pretension below tension at minimum search span")
            return low, span
        low = span
    raise ValueError("pretension above tension at maximum search span")
