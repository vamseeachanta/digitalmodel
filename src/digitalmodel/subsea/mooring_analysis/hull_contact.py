"""Does a straight line from a chock touch the ship's side?

Given a closed plan outline of the hull (waterline or deck edge), a chock position and a far point
(a bollard, hook or bitt), this finds where the straight line runs inside the outline, where it leaves it,
and how close the rest of the line passes to the hull. Where the line touches, a fairlead or chafe
protection is needed at the point of contact.

Everything is in plan, in one frame and one length unit (metres). The outline is a polygon: sample a curved
bow finely enough that the chord error is small against the clearance of interest (the sagitta of a chord
of length c on a radius R is c^2 / 8R). Winding order does not matter.

Results:

* ``runs``: each stretch of the line inside the outline (or lying along it), with entry and exit points.
* ``exit_point``: where the line first leaves the hull, the exit of the first run.
* ``inside_length_m``: total length of the line inside the outline.
* ``clearance_m``: the smallest distance from the part of the line outside the hull to the outline,
  ignoring the edges at the chock and at each entry and exit, which the line touches by construction. This
  is the gap at the nearest corner or shoulder, not the distance at the point of departure (which is zero).
* ``contact``: the line runs inside the hull, or its clearance is within the touch tolerance.

Lead angle, as two named conventions that must not be mixed:

* ``lead_from_chock_deg``: signed angle from the chock axis (the outward direction the chock faces) to the
  line direction, in (-180, 180], positive counter-clockwise. Over 90 degrees in size means the line
  points back across the ship.
* ``lead_from_exit_deg``: signed angle from the outward hull normal at the exit point to the line
  direction; ``None`` when the line does not run inside the hull. It is the angle the line makes with the
  hull side where it leaves it, and is zero when the line leaves square to the side.

The clause for lead angles in OCIMF MEG4 (2018), section 3, is not confirmed: neither angle is compared
with a limit here.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

import numpy as np

Point2 = tuple[float, float]


@dataclass(frozen=True)
class Run:
    """One stretch of the line inside, or along, the hull outline."""

    entry: Point2
    exit: Point2
    length_m: float


@dataclass(frozen=True)
class HullContact:
    contact: bool
    inside_length_m: float
    runs: tuple[Run, ...]
    exit_point: Point2 | None
    clearance_m: float | None
    line_length_m: float
    lead_from_chock_deg: float
    lead_from_exit_deg: float | None


def _wrap(deg: float) -> float:
    d = (deg + 180.0) % 360.0 - 180.0
    return 180.0 if d == -180.0 else d


def _seg_point_dist(p: np.ndarray, a: np.ndarray, b: np.ndarray) -> float:
    ab = b - a
    n = float(ab @ ab)
    s = 0.0 if n == 0 else min(1.0, max(0.0, float((p - a) @ ab) / n))
    return float(np.linalg.norm(p - (a + s * ab)))


def _cross(u: np.ndarray, v: np.ndarray) -> float:
    return float(u[0] * v[1] - u[1] * v[0])


def _seg_seg_dist(p: np.ndarray, q: np.ndarray, a: np.ndarray, b: np.ndarray) -> float:
    r, s = q - p, b - a
    den = _cross(r, s)
    if den != 0:
        t = _cross(a - p, s) / den
        u = _cross(a - p, r) / den
        if 0 <= t <= 1 and 0 <= u <= 1:
            return 0.0
    return min(
        _seg_point_dist(p, a, b),
        _seg_point_dist(q, a, b),
        _seg_point_dist(a, p, q),
        _seg_point_dist(b, p, q),
    )


def _inside(pt: np.ndarray, poly: np.ndarray) -> bool:
    x, y = pt
    hit = False
    for a, b in zip(poly, np.roll(poly, -1, axis=0)):
        if (a[1] > y) != (b[1] > y) and x < a[0] + (y - a[1]) * (b[0] - a[0]) / (b[1] - a[1]):
            hit = not hit
    return hit


def _signed_area(poly: np.ndarray) -> float:
    return 0.5 * float(np.sum(poly[:, 0] * np.roll(poly[:, 1], -1) - np.roll(poly[:, 0], -1) * poly[:, 1]))


def _angle(v: np.ndarray) -> float:
    return math.degrees(math.atan2(v[1], v[0]))


def line_hull_contact(
    outline: Sequence[Point2],
    chock: Point2,
    far: Point2,
    chock_axis: Point2,
    *,
    touch_tol_m: float = 1e-6,
) -> HullContact:
    """Where the straight line from ``chock`` to ``far`` runs against the hull ``outline``.

    ``chock_axis`` is a plan vector for the outward direction the chock faces. ``touch_tol_m`` is the
    distance within which a point counts as on the outline.
    """
    poly = np.asarray(outline, dtype=float)
    if poly.ndim != 2 or poly.shape[1] != 2 or len(poly) < 3 or not np.all(np.isfinite(poly)):
        raise ValueError("the outline needs at least three finite (x, y) points")
    if np.allclose(poly[0], poly[-1], rtol=0) and len(poly) > 3:
        poly = poly[:-1]  # closed explicitly: drop the repeated point
    if abs(_signed_area(poly)) <= 0:
        raise ValueError("the outline encloses no area")
    p0, p1 = np.asarray(chock, dtype=float), np.asarray(far, dtype=float)
    axis = np.asarray(chock_axis, dtype=float)
    if not (np.all(np.isfinite(p0)) and np.all(np.isfinite(p1)) and np.all(np.isfinite(axis))):
        raise ValueError("chock, far point and chock axis must be finite")
    if not touch_tol_m > 0 or not math.isfinite(touch_tol_m):
        raise ValueError("touch_tol_m must be positive")
    d = p1 - p0
    length = float(np.linalg.norm(d))
    if length == 0:
        raise ValueError("chock and far point are the same point")
    if float(np.linalg.norm(axis)) == 0:
        raise ValueError("the chock axis must not be zero")
    edges = list(zip(poly, np.roll(poly, -1, axis=0)))

    # Parameters t in [0, 1] where the line meets an edge, or runs along one.
    ts = [0.0, 1.0]
    for a, b in edges:
        e = b - a
        den = _cross(d, e)
        if abs(den) > 1e-12 * length * float(np.linalg.norm(e)):
            t = _cross(a - p0, e) / den
            u = _cross(a - p0, d) / den
            if -1e-12 <= t <= 1 + 1e-12 and -1e-12 <= u <= 1 + 1e-12:
                ts.append(min(1.0, max(0.0, t)))
        elif abs(_cross(a - p0, d)) / length <= touch_tol_m:  # parallel and on the same line
            for v in (a, b):
                t = float((v - p0) @ d) / (length * length)
                if 0 <= t <= 1:
                    ts.append(t)
    ts = sorted(ts)
    breaks = [ts[0]]
    for t in ts[1:]:
        if t - breaks[-1] > 1e-12:
            breaks.append(t)

    def on_or_in(pt: np.ndarray) -> bool:
        return _inside(pt, poly) or min(_seg_point_dist(pt, a, b) for a, b in edges) <= touch_tol_m

    spans = []  # (t0, t1, inside)
    for t0, t1 in zip(breaks[:-1], breaks[1:]):
        spans.append([t0, t1, on_or_in(p0 + 0.5 * (t0 + t1) * d)])
    merged: list[list] = []
    for s in spans:
        if merged and merged[-1][2] == s[2]:
            merged[-1][1] = s[1]
        else:
            merged.append(list(s))
    inside_runs = [(a, b) for a, b, inside in merged if inside]
    outside_runs = [(a, b) for a, b, inside in merged if not inside]
    if (
        inside_runs
        and inside_runs[-1][1] >= 1 - 1e-12
        and _inside(p1, poly)
        and min(_seg_point_dist(p1, a, b) for a, b in edges) > touch_tol_m
    ):
        raise ValueError("the far point lies inside the hull outline")

    def at(t: float) -> Point2:
        pt = p0 + t * d
        return (float(pt[0]), float(pt[1]))

    runs = tuple(Run(at(a), at(b), (b - a) * length) for a, b in inside_runs)
    inside_length = float(sum(r.length_m for r in runs))
    exit_point = runs[0].exit if runs else None

    # Edges the line touches by construction: at the chock, and at each entry and exit.
    contact_points = []
    if min(_seg_point_dist(p0, a, b) for a, b in edges) <= touch_tol_m:
        contact_points.append(p0)
    for a, b in inside_runs:
        contact_points += [p0 + a * d, p0 + b * d]
    skip = {
        i
        for i, (a, b) in enumerate(edges)
        if any(_seg_point_dist(c, a, b) <= touch_tol_m for c in contact_points)
    }
    keep = [e for i, e in enumerate(edges) if i not in skip]
    clearance = None
    if keep:
        for a, b in outside_runs:
            if b - a <= 1e-12:
                continue
            q0, q1 = p0 + a * d, p0 + b * d
            for ea, eb in keep:
                gap = _seg_seg_dist(q0, q1, ea, eb)
                clearance = gap if clearance is None else min(clearance, gap)
    contact = inside_length > touch_tol_m or (clearance is not None and clearance <= touch_tol_m)

    lead_chock = _wrap(_angle(d) - _angle(axis))
    lead_exit = None
    if exit_point is not None:
        ex = np.asarray(exit_point)
        tangent = np.zeros(2)
        for a, b in edges:  # edges at the exit point; a corner averages its two sides
            if _seg_point_dist(ex, a, b) <= touch_tol_m:
                e = (b - a) / np.linalg.norm(b - a)
                tangent += e
        if np.linalg.norm(tangent) <= 1e-9:
            lead_exit = None
        else:
            tangent /= np.linalg.norm(tangent)
            # Counter-clockwise outline: the outward normal is the tangent turned clockwise.
            normal = np.array([tangent[1], -tangent[0]])
            if _signed_area(poly) < 0:
                normal = -normal
            lead_exit = _wrap(_angle(d) - _angle(normal))
    return HullContact(
        contact=bool(contact),
        inside_length_m=inside_length,
        runs=runs,
        exit_point=exit_point,
        clearance_m=None if clearance is None else float(clearance),
        line_length_m=length,
        lead_from_chock_deg=float(lead_chock),
        lead_from_exit_deg=None if lead_exit is None else float(lead_exit),
    )
