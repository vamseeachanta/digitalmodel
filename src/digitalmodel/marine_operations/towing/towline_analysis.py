"""Free-hanging, inextensible towline between bridle apex and tug."""

import math
from dataclasses import dataclass

from ._validation import number, positive


@dataclass(frozen=True)
class Towline:
    """Vertical reactions act on the line, positive upward at either end."""

    length_m: float
    weight_n_m: float
    span_m: float
    sag_m: float  # Drop below the lower endpoint, zero for a monotone line
    horizontal_pull_n: float
    apex_vertical_n: float
    tug_vertical_n: float

    def __post_init__(self) -> None:
        for name in ("apex_vertical_n", "tug_vertical_n"):
            reaction = number(name, getattr(self, name))
            if not math.isfinite(reaction):
                raise ValueError(f"{name} must be finite")
            object.__setattr__(self, name, reaction)

    @property
    def apex_tension_n(self) -> float:
        return math.hypot(self.horizontal_pull_n, self.apex_vertical_n)

    @property
    def tug_tension_n(self) -> float:
        return math.hypot(self.horizontal_pull_n, self.tug_vertical_n)

    @property
    def max_tension_n(self) -> float:
        return max(self.apex_tension_n, self.tug_tension_n)

    def point_at(self, arc_m: float) -> tuple[float, float]:
        """Horizontal distance and elevation from the apex at a given arc length."""
        arc_m = number("arc_m", arc_m)
        if not 0 <= arc_m <= self.length_m:
            raise ValueError("arc_m must be on the suspended line")
        h = self.horizontal_pull_n
        v0 = -self.apex_vertical_n
        v = v0 + self.weight_n_m * arc_m
        x = h / self.weight_n_m * (math.asinh(v / h) - math.asinh(v0 / h))
        z = arc_m * (v + v0) / (math.hypot(h, v) + self.apex_tension_n)
        return x, z


def solve_towline(
    *,
    length_m: float,
    weight_n_m: float,
    rise_m: float = 0.0,
    horizontal_pull_n: float | None = None,
    span_m: float | None = None,
) -> Towline:
    """Solve from either horizontal pull or horizontal span.

    Use uniform submerged weight (force per length) and signed rise from
    the bridle apex to the tug. No seabed contact or distributed drag.
    """
    positive(length_m=length_m, weight_n_m=weight_n_m)
    length_m, weight_n_m = float(length_m), float(weight_n_m)
    rise_m = number("rise_m", rise_m)
    if not abs(rise_m) < length_m:
        raise ValueError("absolute rise_m must be less than length_m")
    if (horizontal_pull_n is None) == (span_m is None):
        raise ValueError("specify exactly one of horizontal_pull_n and span_m")

    if span_m is not None:
        positive(span_m=span_m)
        span_m = float(span_m)
        if math.hypot(span_m, rise_m) >= length_m:
            raise ValueError("length_m must exceed the straight distance")
        # Only a prescribed span needs a boundary-value solve.
        from digitalmodel.marine_ops.marine_analysis.catenary import (
            CatenaryInput,
            CatenarySolver,
        )

        result = CatenarySolver().solve(
            CatenaryInput(length_m, span_m, rise_m, weight_n_m, math.inf)
        )
        if not result.converged:
            raise ValueError("towline endpoints did not converge")
        horizontal_pull_n = float(result.horizontal_tension)

    assert horizontal_pull_n is not None
    positive(horizontal_pull_n=horizontal_pull_n)
    horizontal_pull_n = float(horizontal_pull_n)
    # With a = H/w, eliminate the low point from the arc and rise:
    # sqrt(L² - rise²) = 2a sinh(span / (2a)).
    a = horizontal_pull_n / weight_n_m
    projected = math.sqrt((length_m - rise_m) * (length_m + rise_m))
    if span_m is None:
        span_m = 2 * a * math.asinh(projected / (2 * a))
    half_weight = weight_n_m * length_m / 2
    offset = weight_n_m * rise_m * math.hypot(0.5, a / projected)
    # The low point lies outside the line if the lower reaction is negative.
    # Rationalize (T_lower - H) / w to retain small sags under high tension.
    lower = max(0.0, half_weight - abs(offset))
    sag = lower**2 / (
        weight_n_m * (math.hypot(horizontal_pull_n, lower) + horizontal_pull_n)
    )
    return Towline(
        length_m=length_m,
        weight_n_m=weight_n_m,
        span_m=span_m,
        sag_m=sag,
        horizontal_pull_n=horizontal_pull_n,
        apex_vertical_n=half_weight - offset,
        tug_vertical_n=half_weight + offset,
    )
