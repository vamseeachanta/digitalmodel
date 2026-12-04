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

    low = max_span * 0.1
    high = max_span * 0.8
    for fraction in np.linspace(0.2, 0.9, 15):
        span = max_span * float(fraction)
        try:
            tension = solve_line(
                solver, line_length, span, water_depth, weight, chain
            )
        except ValueError:
            break
        if tension["horizontal_tension_N"] < pretension:
            low = span
        else:
            high = span
            break
    return low, high
