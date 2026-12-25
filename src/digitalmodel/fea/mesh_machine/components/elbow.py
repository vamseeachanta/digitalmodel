"""S8R mid-surface shell mesh of a 90 degree elbow with straight tangents (#6444).

The bend lies in the xy plane about the z axis. The first tangent runs along
+y at x = R from y = -L to the bend start (R, 0, 0); the bend turns through
90 degrees to (0, R, 0); the second tangent runs along -x to (-L, R, 0).
Around each ring, theta = 0 is the extrados, theta = pi the intrados and
theta = pi/2 the +z flank. Elements are 8-node quadrilaterals whose corner
order gives an outward normal. All indices start at zero.

Accepted input: bend and pipe (mid-surface) radii finite and positive, with
the pipe radius below the bend radius; tangent length finite and
non-negative; division counts plain or NumPy integers (not booleans).
"""

import math
import operator
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import non_negative, positive


@dataclass(frozen=True)
class ElbowMesh:
    nodes: np.ndarray
    elements: np.ndarray
    start_ring: list[int]  # free end of the first tangent, theta ascending
    end_ring: list[int]  # free end of the second tangent, theta ascending
    mid_bend_ring: list[int]  # bend angle 45 degrees, theta ascending


def _count(name: str, value: object, minimum: int) -> int:
    if isinstance(value, (bool, np.bool_)):
        raise TypeError(f"{name} must be an integer, got {value!r}")
    try:
        number = operator.index(value)
    except TypeError as exc:
        raise TypeError(f"{name} must be an integer, got {value!r}") from exc
    if number < minimum:
        raise ValueError(f"{name} must be at least {minimum}, got {value!r}")
    return number


def _stations(big_r: float, length: float, nb: int, nt: int) -> list:
    """Return (centre, outward in-plane radial direction) per half element row."""
    stations = []
    for k in range(2 * nt):
        stations.append(
            ((big_r, -length + k * length / (2 * nt), 0.0), (1.0, 0.0, 0.0))
        )
    for k in range(2 * nb + 1):
        phi = k * (math.pi / 2) / (2 * nb)
        radial = (math.cos(phi), math.sin(phi), 0.0)
        stations.append(((big_r * radial[0], big_r * radial[1], 0.0), radial))
    for k in range(1, 2 * nt + 1):
        stations.append(((-k * length / (2 * nt), big_r, 0.0), (0.0, 1.0, 0.0)))
    return stations


def elbow_inputs(
    bend_radius, pipe_radius, tangent_length, circumferential, along_bend,
    along_tangent,
) -> tuple[float, float, float, int, int, int]:
    """Check the elbow geometry and division counts as :func:`elbow_mesh` does.

    Returns (bend_radius, pipe_radius, tangent_length, circumferential,
    along_bend, along_tangent) as floats and ints. Shared with callers that
    need the same mesh without building it (#6936 follow-up).
    """
    big_r = positive("bend_radius", bend_radius)
    r = positive("pipe_radius", pipe_radius)
    if r >= big_r:
        raise ValueError("pipe_radius must be below bend_radius")
    length = non_negative("tangent_length", tangent_length)
    nc = _count("circumferential", circumferential, 4)
    nb = _count("along_bend", along_bend, 2)
    nt = _count("along_tangent", along_tangent, 0)
    if nc % 2 or nb % 2:
        raise ValueError("circumferential and along_bend must be even")
    if (length == 0) != (nt == 0):
        raise ValueError("along_tangent must be zero exactly when tangent_length is")
    return big_r, r, length, nc, nb, nt


def elbow_mesh(
    bend_radius: float,
    pipe_radius: float,
    *,
    circumferential: int = 16,
    along_bend: int = 8,
    tangent_length: float = 0.0,
    along_tangent: int = 0,
) -> ElbowMesh:
    """Build shared corner and midside nodes on the elbow mid-surface.

    ``circumferential`` elements per ring (even, at least 4, so the extrados,
    intrados and flanks are nodes); ``along_bend`` element rows over the
    90 degree arc (even, so a ring sits at 45 degrees); ``along_tangent``
    element rows on each tangent, zero exactly when ``tangent_length`` is zero.
    """
    big_r, r, length, nc, nb, nt = elbow_inputs(
        bend_radius, pipe_radius, tangent_length,
        circumferential, along_bend, along_tangent)
    stations = _stations(big_r, length, nb, nt)
    around = 2 * nc
    ids: dict[tuple[int, int], int] = {}
    points = []
    for i, (centre, radial) in enumerate(stations):
        for j in range(0, around, 1 if i % 2 == 0 else 2):
            theta = j * math.pi / nc
            c, s = math.cos(theta), math.sin(theta)
            ids[i, j] = len(points)
            points.append(
                (
                    centre[0] + r * c * radial[0],
                    centre[1] + r * c * radial[1],
                    centre[2] + r * s,
                )
            )

    offsets = ((0, 0), (2, 0), (2, 2), (0, 2), (1, 0), (2, 1), (1, 2), (0, 1))
    elements = [
        [ids[i + di, (j + dj) % around] for di, dj in offsets]
        for i in range(0, len(stations) - 1, 2)
        for j in range(0, around, 2)
    ]
    last = len(stations) - 1
    mid = 2 * nt + nb
    return ElbowMesh(
        np.array(points),
        np.array(elements),
        [ids[0, j] for j in range(around)],
        [ids[last, j] for j in range(around)],
        [ids[mid, j] for j in range(around)],
    )
