"""Place a vessel so that a point fixed to it lands on a global position.

Axes are right-handed with z up: global directions and vessel heading are
anticlockwise from global X, and vessel y is to port when x is forward.
"""

import math
from typing import Sequence


def rotate_to_global(reference_point: Sequence[float], heading_deg: float) -> tuple[float, float]:
    """Global (X, Y) offset of a vessel-fixed (x, y) point from the vessel origin."""
    x, y = reference_point[0], reference_point[1]
    cos_h = math.cos(math.radians(heading_deg))
    sin_h = math.sin(math.radians(heading_deg))
    return x * cos_h - y * sin_h, x * sin_h + y * cos_h


def vessel_origin(
    target: Sequence[float], reference_point: Sequence[float], heading_deg: float
) -> tuple[float, float]:
    """Global (X, Y) of the vessel origin that puts ``reference_point`` on ``target``."""
    dx, dy = rotate_to_global(reference_point, heading_deg)
    return target[0] - dx, target[1] - dy
