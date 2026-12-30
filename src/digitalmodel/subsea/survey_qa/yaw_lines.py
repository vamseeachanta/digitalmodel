"""Beam-by-beam lines past a seabed feature, and yaw from its outer-beam shift.

Units: metres and degrees; depths positive down; x and y are shared map axes.
A line runs with heading sign s = +1 or -1 at across-track position line_y_m;
a beam's signed coordinate w (own vessel frame) lies at y = line_y + s*w. Under
the planar model of patch_test.estimate_yaw a sounding reported at ping
position x_k truly lies at x_k + s*w*tan(yaw), so a feature at x_f appears at
x_f - s*w*tan(yaw). Two adjacent same-heading lines that see the feature in
different beams w1 and w2 give s*(x1 - x2) = (w2 - w1)*tan(yaw) (NOAA Field
Procedures Manual, 2020, section 1.5.6.2, adjacent lines past a feature;
derivation in patch_test_example.md). Pitch, roll and latency are assumed
already removed. The package ``__init__`` re-exports the public names of
this module.
"""

from dataclasses import dataclass
from math import fsum, radians, tan

import numpy as np

from digitalmodel.common import validate

from .patch_test import estimate_yaw
from .swath import _array, _heading, _raw_bytes, _scalar


@dataclass(frozen=True)
class FeatureLine:
    """One line's reported depth grid, pings by beams, past a seabed feature.

    heading_sign is +1 or -1; ping_x_m holds at least three strictly increasing
    finite shared along-track ping positions; beam_m holds distinct finite beam
    coordinates; depth_m is a finite positive grid of shape (pings, beams).
    """

    heading_sign: int
    ping_x_m: np.ndarray
    beam_m: np.ndarray
    depth_m: np.ndarray

    def __post_init__(self) -> None:
        object.__setattr__(self, "heading_sign", _heading(self.heading_sign))
        pings = _array(validate.finite_values, "ping_x_m", self.ping_x_m)
        if pings.size < 3 or not np.all(np.diff(pings) > 0):
            raise ValueError("ping_x_m must hold at least three strictly increasing positions")
        beams = _array(validate.finite_values, "beam_m", self.beam_m)
        if beams.size == 0 or np.unique(beams).size != beams.size:
            raise ValueError("beam_m must hold distinct beams")
        if _raw_bytes(self.depth_m) or (
            isinstance(self.depth_m, (tuple, list)) and any(map(_raw_bytes, self.depth_m))
        ):
            raise ValueError("depth_m requires numeric observations, not raw bytes")
        try:
            depth = validate.non_negative_values("depth_m", self.depth_m).copy()
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if depth.shape != (pings.size, beams.size):
            raise ValueError("depth_m must have shape (pings, beams)")
        if not np.all(depth > 0):
            raise ValueError("depth_m must be positive")
        depth.setflags(write=False)
        for name, value in (("ping_x_m", pings), ("beam_m", beams), ("depth_m", depth)):
            object.__setattr__(self, name, value)


def feature_yaw_line(depth_m, yaw_deg, heading_sign, line_y_m, ping_x_m, beams_m, *,
                     feature_x_m, feature_y_m, height_m, radius_m) -> FeatureLine:
    """Generate a flat seabed of depth_m with a Gaussian shoal, seen with a yaw bias.

    z = depth - height*exp(-r2 / (2*radius**2)), r2 measured from the feature at
    the true position (x_k + s*w*tan(yaw), line_y + s*w). depth_m, height_m and
    radius_m are finite and positive. The crest must remain submerged even
    between pings. yaw_deg lies strictly inside (-90, 90); the other scalars are
    finite reals; ping_x_m and beams_m as FeatureLine requires.
    """
    depth = _scalar(validate.positive, "depth_m", depth_m)
    yaw = _scalar(validate.in_range, "yaw_deg", yaw_deg, -90, 90,
                  low_inclusive=False, high_inclusive=False)
    sign = _heading(heading_sign)
    line_y = _scalar(validate.finite, "line_y_m", line_y_m)
    fx = _scalar(validate.finite, "feature_x_m", feature_x_m)
    fy = _scalar(validate.finite, "feature_y_m", feature_y_m)
    height = _scalar(validate.positive, "height_m", height_m)
    if height >= depth:
        raise ValueError("height_m must be less than depth_m for positive crest depth")
    radius = _scalar(validate.positive, "radius_m", radius_m)
    pings = _array(validate.finite_values, "ping_x_m", ping_x_m)
    beams = _array(validate.finite_values, "beams_m", beams_m)
    # Local differences: no map-scale coordinate is squared.
    dx = (pings - fx)[:, None] + sign * beams[None, :] * tan(radians(yaw))
    dy = (line_y - fy) + sign * beams[None, :]
    depths = depth - height * np.exp(-(dx**2 + dy**2) / (2 * radius**2))
    return FeatureLine(sign, pings, beams, depths)


def feature_x(line: FeatureLine) -> tuple[float, float]:
    """(Reported along-track feature position [m], beam w) in the strongest beam.

    Each beam's anomaly is its deepest sounding less each depth (flat seabed);
    the beam with the largest anomaly is used and the position is the
    anomaly-weighted centroid of its pings, summed as offsets from the peak
    ping (at a 5000 km origin this keeps yaw within rel 4e-10, against 2e-9
    for the absolute sum).
    The centroid requires uniform ping spacing and a nonzero anomaly.
    Both tails must fall to at most 0.1% of the peak anomaly at the ends
    of the line (about 3.7 radii for a Gaussian above a flat baseline).
    """
    if not isinstance(line, FeatureLine):
        raise ValueError("line must be a FeatureLine")
    anomaly = line.depth_m.max(axis=0) - line.depth_m
    beam = int(np.argmax(anomaly.max(axis=0)))
    weights = anomaly[:, beam]
    if not weights.max() > 0:
        raise ValueError("no feature: the line is flat")
    peak = int(np.argmax(weights))
    edge = max(weights[0], weights[-1])
    if edge == weights[peak]:
        raise ValueError("feature peaks at the first or last ping; not covered along track")
    if edge > 0.001 * weights[peak]:
        raise ValueError("insufficient along-track coverage of the feature")
    x = line.ping_x_m
    spacing = np.diff(x)
    if not np.allclose(spacing, spacing[0], rtol=1e-6, atol=0):
        raise ValueError("feature centroid requires uniform ping spacing")
    offset = fsum((weights * (x - x[peak])).tolist()) / fsum(weights.tolist())
    return float(x[peak] + offset), float(line.beam_m[beam])


def estimate_yaw_from_lines(first: FeatureLine, second: FeatureLine) -> float:
    """Yaw [deg] from adjacent same-heading lines that see one feature.

    The lines need the same heading sign and must see the feature in distinct
    beams; outer beams on opposite sides give the largest lever.
    """
    if not isinstance(first, FeatureLine) or not isinstance(second, FeatureLine):
        raise ValueError("yaw lines must be FeatureLine objects")
    if first.heading_sign != second.heading_sign:
        raise ValueError("yaw lines must share a heading")
    (x1, w1), (x2, w2) = feature_x(first), feature_x(second)
    return estimate_yaw(first.heading_sign * (x1 - x2),
                        first_across_track_m=w1, second_across_track_m=w2)
