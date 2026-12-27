"""Match nadir depth profiles over a slope into the contours used by ``calibrate``.

Each profile is reported along-track positions ``x`` (m, common frame) and
depths ``z`` (m, positive down) of one line. On a slope every depth occurs at
one position, so the position of a first-line depth on another line is read
off that line's profile by linear interpolation in depth. The difference of
the two positions is the along-track shift of the slope (patch_test_example.md).
On a plane the interpolation is exact. Ends and the inside test use depths
only, so moving all lines 500 km along track changes no shift beyond float
spacing (the origin review point on #2955).

Import from this module: the package ``__init__`` and its pinned module report
are left unchanged.
"""

from math import isclose

import numpy as np

from digitalmodel.common import validate

from .survey import SlopeSample


def _profile(profile, name: str) -> tuple[np.ndarray, np.ndarray]:
    """Return (x, z) as float arrays sorted by x; refuse what cannot be matched."""
    if not isinstance(profile, (tuple, list)) or len(profile) != 2:
        raise ValueError(f"{name} must be a pair (x_m, depth_m)")
    try:
        x = validate.finite_values(f"{name} x_m", profile[0])
        z = validate.non_negative_values(f"{name} depth_m", profile[1])
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if x.ndim != 1 or z.ndim != 1 or x.shape != z.shape:
        raise ValueError(f"{name} needs one depth per position (1-D, same length)")
    if x.size < 2:
        raise ValueError(f"{name} needs at least two soundings")
    order = np.argsort(x, kind="stable")
    x, z = x[order], z[order]
    if np.any(np.diff(x) <= 0):
        raise ValueError(f"{name} positions must be distinct")
    step = np.diff(z)
    if not (np.all(step > 0) or np.all(step < 0)):
        raise ValueError(f"{name} depth must change monotonically: pitch and latency need a slope")
    return x, z


def _position(depth: float, x: np.ndarray, z: np.ndarray) -> float | None:
    """Position on (x, z) at ``depth``, or None when the depth is outside it."""
    if z[0] > z[-1]:
        x, z = x[::-1], z[::-1]
    low, high = float(z[0]), float(z[-1])
    # A depth on an end counts as on it, though the decimal inputs round.
    if isclose(depth, low, rel_tol=1e-9):
        return float(x[0])
    if isclose(depth, high, rel_tol=1e-9):
        return float(x[-1])
    if not low < depth < high:
        return None
    return float(np.interp(depth, z, x))


def slope_samples(fast, slow, reverse) -> tuple[SlopeSample, ...]:
    """Match the fast line's soundings to the slow and reciprocal fast lines.

    Each argument is ``(x_m, depth_m)``: positions are any finite reals and
    depths finite and non-negative, with depth strictly monotonic along x.
    Every fast sounding whose depth lies inside both other profiles (ends
    included) gives one ``SlopeSample``; others are left out. Refuses
    booleans, NaN, None, complex, masked, text and time values, unequal
    lengths, repeated positions and a profile without a slope.
    """
    fx, fz = _profile(fast, "fast")
    sx, sz = _profile(slow, "slow")
    rx, rz = _profile(reverse, "reverse")
    samples = []
    for x, z in zip(fx.tolist(), fz.tolist()):
        slow_x = _position(z, sx, sz)
        reverse_x = _position(z, rx, rz)
        if slow_x is not None and reverse_x is not None:
            samples.append(SlopeSample(z, x, slow_x, reverse_x))
    if len({row.depth_m for row in samples}) < 2:
        raise ValueError("fewer than two fast-line depths are seen on all three lines")
    return tuple(samples)
