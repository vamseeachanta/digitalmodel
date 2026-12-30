"""Beam-by-beam reciprocal lines over a flat seabed, and roll from beam means.

Units: metres and degrees; depths positive down. A line runs with heading sign
s = +1 or -1; a beam's signed across-track coordinate w lies at the shared
across-track position y = s*w. On a flat seabed of depth d with a roll bias r
the planar model of patch_test.py gives each sounding the reported depth
d + w*tan(r). The reciprocal line sees the same y at -w, so averaging each
beam over its pings and fitting the two lines is the estimate_roll fit in the
first line's frame (NOAA Field Procedures Manual, 2020, section 1.5.6.2,
reciprocal flat-bottom roll lines; derivation in patch_test_example.md).

The package ``__init__`` re-exports the public names of this module.
"""

from dataclasses import dataclass
from math import isclose, radians, tan

import numpy as np

from digitalmodel.common import validate

from .patch_test import ReciprocalSwaths, estimate_roll


def _scalar(check, name, value, *args, **kw):
    try:
        return check(name, value, *args, **kw)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _raw_bytes(value) -> bool:
    return isinstance(value, (bytes, bytearray)) or (
        isinstance(value, memoryview) and value.format in ("b", "B", "c")
    )


def _array(check, name, values) -> np.ndarray:
    if _raw_bytes(values):
        raise ValueError(f"{name} requires numeric observations, not raw bytes")
    try:
        array = check(name, values)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if array.ndim != 1:
        raise ValueError(f"{name} must be one-dimensional")
    array = array.copy()
    array.setflags(write=False)
    return array


def _heading(value) -> int:
    sign = _scalar(validate.finite, "heading_sign", value)
    if sign not in (1.0, -1.0):
        raise ValueError(f"heading_sign must be +1 or -1, got {value!r}")
    return int(sign)


@dataclass(frozen=True)
class SwathLine:
    """Reported soundings of one line, ping-major: beam coordinate w and depth.

    heading_sign is +1 or -1; beam_m holds finite reals and depth_m finite
    positive depths, one per sounding, 1-D and of the same non-zero length.
    """

    heading_sign: int
    beam_m: np.ndarray
    depth_m: np.ndarray

    def __post_init__(self) -> None:
        object.__setattr__(self, "heading_sign", _heading(self.heading_sign))
        beam = _array(validate.finite_values, "beam_m", self.beam_m)
        depth = _array(validate.non_negative_values, "depth_m", self.depth_m)
        if beam.size == 0 or beam.shape != depth.shape:
            raise ValueError("beam_m and depth_m must be non-empty and of the same length")
        if not np.all(depth > 0):
            raise ValueError("depth_m must be positive")
        object.__setattr__(self, "beam_m", beam)
        object.__setattr__(self, "depth_m", depth)


def flat_roll_line(depth_m, roll_deg, heading_sign, beams_m, pings, *, noise_m=None) -> SwathLine:
    """Generate ``pings`` pings of z = depth + w*tan(roll) for each beam w.

    depth_m is finite and positive; roll_deg lies strictly inside (-90, 90);
    heading_sign is +1 or -1; beams_m are at least two distinct finite reals;
    pings is a whole number of at least one. noise_m, if given, is one finite
    additive depth per sounding (ping-major); None means exactly zero noise.
    """
    depth = _scalar(validate.positive, "depth_m", depth_m)
    roll = _scalar(validate.in_range, "roll_deg", roll_deg, -90, 90,
                   low_inclusive=False, high_inclusive=False)
    sign = _heading(heading_sign)
    count = _scalar(validate.positive, "pings", pings)
    if not count.is_integer():
        raise ValueError(f"pings must be a whole number, got {pings!r}")
    beams = _array(validate.finite_values, "beams_m", beams_m)
    if len(np.unique(beams)) != beams.size or beams.size < 2:
        raise ValueError("beams_m must hold at least two distinct beams")
    w = np.tile(beams, int(count))
    noise = np.zeros_like(w) if noise_m is None else _array(
        validate.finite_values, "noise_m", noise_m)
    if noise.shape != w.shape:
        raise ValueError("noise_m needs one value per sounding")
    return SwathLine(sign, w, depth + w * tan(radians(roll)) + noise)


def _beam_means(line: SwathLine) -> tuple[np.ndarray, np.ndarray]:
    """Beams sorted by shared position y = s*w, with each beam's mean depth."""
    beams, index = np.unique(line.beam_m, return_inverse=True)
    means = np.bincount(index, weights=line.depth_m) / np.bincount(index)
    order = np.argsort(line.heading_sign * beams, kind="stable")
    return beams[order], means[order]


def estimate_roll_from_lines(first: SwathLine, second: SwathLine) -> float:
    """Roll [deg] from reciprocal flat-seabed lines, beams averaged over pings.

    The lines need opposite heading signs and the same shared positions
    y = s*w (each pair equal within rel 1e-9, so decimal-built beams pair);
    an unpaired beam is refused. Each w is in its own vessel's frame, so the
    roll bias, common to both lines, does not depend on the line order.
    """
    if not isinstance(first, SwathLine) or not isinstance(second, SwathLine):
        raise ValueError("roll lines must be SwathLine objects")
    if first.heading_sign != -second.heading_sign:
        raise ValueError("roll lines must have reciprocal headings")
    w_first, z_first = _beam_means(first)
    w_second, z_second = _beam_means(second)
    y_first, y_second = first.heading_sign * w_first, second.heading_sign * w_second
    if y_first.size != y_second.size or not all(
        isclose(a, b, rel_tol=1e-9) for a, b in zip(y_first.tolist(), y_second.tolist())
    ):
        raise ValueError("roll lines must share the same beam positions")
    return estimate_roll(ReciprocalSwaths(w_first, z_first, z_second)).roll_deg
