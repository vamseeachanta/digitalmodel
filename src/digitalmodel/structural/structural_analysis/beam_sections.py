"""Ideal sharp-corner sections for elastic beam bending.

O. W. Blodgett (1966), Design of Welded Structures, §2.2, properties of
sections. Combine non-overlapping elements by the parallel-axis theorem.
Use consistent lengths. The bounding box starts at the lower left, x runs
right and y up. All inertias are centroidal, excluding fillets and welds.
The tee and angle have their flange at the bottom for plating above.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from math import isfinite, sqrt

import numpy as np

from digitalmodel.structural.parachute.frame_model import tube_section_properties


def _check(*dimensions: float) -> None:
    # A boolean would pass as 1 or 0; refuse it before the arithmetic.
    if any(isinstance(d, (bool, np.bool_)) for d in dimensions):
        raise TypeError("Booleans are not accepted as section dimensions")
    if not all(isfinite(d) and d > 0 for d in dimensions):
        raise ValueError(
            "Section dimensions and clearances must be positive and finite"
        )


@dataclass(frozen=True)
class Section:
    """Area, centroid, second moments and product integral of x*y.

    Elastic section moduli use the indicated extreme fibers. For an
    unsymmetric section check the principal axes before using a scalar EI.
    ``top`` is the x extent of the element at the top fiber, measured from
    the left of the bounding box; None means the full width. A tube touches
    the top at one point, so its extent has zero length.
    """

    width: float
    depth: float
    area: float
    x: float
    y: float
    ix: float
    iy: float
    ixy: float = 0.0
    top: tuple[float, float] | None = field(default=None, compare=False)

    @property
    def top_extent(self) -> tuple[float, float]:
        return self.top if self.top is not None else (0.0, self.width)

    @property
    def s_top(self) -> float:
        return self.ix / (self.depth - self.y)

    @property
    def s_bottom(self) -> float:
        return self.ix / self.y

    @property
    def s_left(self) -> float:
        return self.iy / self.x

    @property
    def s_right(self) -> float:
        return self.iy / (self.width - self.x)

    @property
    def rx(self) -> float:
        return sqrt(self.ix / self.area)

    @property
    def ry(self) -> float:
        return sqrt(self.iy / self.area)

    def with_plate(
        self,
        spacing: float,
        thickness: float,
        *,
        width_ratio: float | None = None,
        offset: float = 0.0,
    ) -> Section:
        """Attach effective plate above the section with full composite action.

        Use the tributary spacing, capped at width_ratio times thickness
        when supplied. Choose this limit from the applicable design rules.
        The plate center is offset to the right of the bounding box center.
        The plate must overlap the element at the top fiber by a nonzero
        width, or straddle the crown of a tube; overlapping only the
        bounding box is refused.
        """
        _check(spacing, thickness)
        if isinstance(offset, (bool, np.bool_)):
            raise TypeError("Booleans are not accepted as a plate offset")
        if not isfinite(offset):
            raise ValueError("Plate offset must be finite")
        width = spacing
        if width_ratio is not None:
            _check(width_ratio)
            width = min(width, width_ratio * thickness)
        left = (self.width - width) / 2 + offset
        low, high = self.top_extent
        if not (left < high and left + width > low):
            raise ValueError("Plate must overlap the element at the section top")
        return _combine((self, 0, 0), (_rectangle(width, thickness), left, self.depth))


def _rectangle(width: float, depth: float) -> Section:
    _check(width, depth)
    area = width * depth
    return Section(
        width,
        depth,
        area,
        width / 2,
        depth / 2,
        area * depth**2 / 12,
        area * width**2 / 12,
    )


def _combine(*parts: tuple[Section, float, float]) -> Section:
    """Place each component by its lower left corner and reset the datum."""
    left = min(x for _, x, _ in parts)
    right = max(x + s.width for s, x, _ in parts)
    depth = max(y + s.depth for s, _, y in parts)
    area = sum(s.area for s, _, _ in parts)
    cx = sum(s.area * (x + s.x) for s, x, _ in parts) / area
    cy = sum(s.area * (y + s.y) for s, _, y in parts) / area
    ix = iy = ixy = 0.0
    for s, x, y in parts:
        dx, dy = x + s.x - cx, y + s.y - cy
        ix += s.ix + s.area * dy**2
        iy += s.iy + s.area * dx**2
        ixy += s.ixy + s.area * dx * dy
    extents = [
        (x + s.top_extent[0], x + s.top_extent[1])
        for s, x, y in parts
        if y + s.depth == depth
    ]
    top = (min(a for a, _ in extents) - left, max(b for _, b in extents) - left)
    return Section(right - left, depth, area, cx - left, cy, ix, iy, ixy, top)


def tee(width: float, depth: float, web: float, flange: float) -> Section:
    """Inverted T with overall width and depth, web and flange thicknesses."""
    _check(width, depth, web, flange)
    _check(width - web)
    return _combine(
        (_rectangle(width, flange), 0, 0),
        (_rectangle(web, depth - flange), (width - web) / 2, flange),
    )


def plate_girder(
    web_height: float,
    web: float,
    bottom_width: float,
    bottom_thickness: float,
    top_width: float,
    top_thickness: float,
) -> Section:
    """Centered built-up girder. Measure clear web height between flanges."""
    _check(web_height, web, bottom_width, bottom_thickness, top_width, top_thickness)
    _check(bottom_width - web, top_width - web)
    return _combine(
        (_rectangle(bottom_width, bottom_thickness), -bottom_width / 2, 0),
        (_rectangle(web, web_height), -web / 2, bottom_thickness),
        (
            _rectangle(top_width, top_thickness),
            -top_width / 2,
            bottom_thickness + web_height,
        ),
    )


def wide_flange(width: float, depth: float, web: float, flange: float) -> Section:
    """W shape of overall width and depth with equal flanges."""
    _check(width, depth, web, flange)
    return plate_girder(depth - 2 * flange, web, width, flange, width, flange)


def angle(width: float, depth: float, thickness: float) -> Section:
    """L with outside leg dimensions and equal thickness."""
    _check(width, depth, thickness)
    _check(width - thickness)
    return _combine(
        (_rectangle(width, thickness), 0, 0),
        (_rectangle(thickness, depth - thickness), 0, thickness),
    )


def channel(width: float, depth: float, web: float, flange: float) -> Section:
    """C open to the right. Width includes the web."""
    _check(width, depth, web, flange)
    _check(width - web)
    face = _rectangle(width, flange)
    return _combine(
        (face, 0, 0),
        (_rectangle(web, depth - 2 * flange), 0, flange),
        (face, 0, depth - flange),
    )


def box(width: float, depth: float, web: float, flange: float) -> Section:
    """Rectangular hollow section with side wall and face thicknesses."""
    _check(width, depth, web, flange)
    _check(width - 2 * web)
    face = _rectangle(width, flange)
    wall = _rectangle(web, depth - 2 * flange)
    return _combine(
        (face, 0, 0),
        (wall, 0, flange),
        (wall, width - web, flange),
        (face, 0, depth - flange),
    )


def tube(diameter: float, wall: float) -> Section:
    """Circular hollow tube with outside diameter and radial wall thickness."""
    _check(diameter, wall)
    props = tube_section_properties(diameter, wall)
    radius = diameter / 2
    return Section(
        diameter,
        diameter,
        props["A"],
        radius,
        radius,
        props["I"],
        props["I"],
        top=(radius, radius),
    )
