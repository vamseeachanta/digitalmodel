"""Quality-improving diagonal flips confined to coplanar triangle pairs."""
from collections import defaultdict
from math import sqrt
from typing import cast

import numpy as np
from numpy.typing import NDArray

Array = NDArray[np.float64]


def cross_rows(a: Array, b: Array) -> Array:
    """Row-wise np.cross for (n, 3) arrays, with the same operations in the same order."""
    out = np.empty(a.shape)
    out[:, 0] = a[:, 1]*b[:, 2]-a[:, 2]*b[:, 1]
    out[:, 1] = a[:, 2]*b[:, 0]-a[:, 0]*b[:, 2]
    out[:, 2] = a[:, 0]*b[:, 1]-a[:, 1]*b[:, 0]
    return out


def triangle_normal(triangle: Array) -> Array:
    """Cross product of the two edges leaving the first corner."""
    (x, y, z), (bx, by, bz), (cx, cy, cz) = triangle.tolist()
    ax, ay, az = bx-x, by-y, bz-z
    bx, by, bz = cx-x, cy-y, cz-z
    return np.array([ay*bz-az*by, az*bx-ax*bz, ax*by-ay*bx])


def triangle_keys(triangles: list[Array] | Array) -> list[list[tuple]]:
    """Corner keys of every triangle: coordinates rounded to 8 decimals."""
    if not len(triangles):
        return []
    return [[tuple(corner) for corner in triangle]
            for triangle in np.round(np.asarray(triangles), 8).tolist()]


def _edge(a: tuple, b: tuple) -> tuple:
    return (a, b) if a <= b else (b, a)


def _score(triangle: Array) -> float:
    """Largest corner cosine; lower means a larger minimum triangle angle."""
    edges = triangle[[1, 2, 0]]-triangle
    lengths = np.sqrt(np.add.reduce(edges*edges, axis=1))
    if lengths.min() < 1e-12:
        return 1.
    cosines = -np.add.reduce(edges*edges[[2, 0, 1]], axis=1)/(lengths*lengths[[2, 0, 1]])
    return float(cosines.max())


def _candidate(first: Array, second: Array, edge: tuple,
               first_keys: list[tuple], second_keys: list[tuple]) -> list[Array] | None:
    """Return positively oriented alternate triangles for a convex plane pair."""
    a, b = [next(v for v, k in zip(first, first_keys) if k == key) for key in edge]
    c = next(v for v, k in zip(first, first_keys) if k not in edge)
    d = next(v for v, k in zip(second, second_keys) if k not in edge)
    n1, n2 = triangle_normal(first), triangle_normal(second)
    # np.linalg.norm of a vector is the square root of the same dot product.
    length1, length2 = sqrt(n1.dot(n1)), sqrt(n2.dot(n2))
    if min(length1, length2) < 1e-12:
        return None
    n1, n2 = n1/length1, n2/length2
    difference = n1-n2
    if sqrt(difference.dot(difference)) > 1e-6 or abs((d-first[0]) @ n1) > 1e-7:
        return None
    proposed = [np.array([c, d, a]), np.array([d, c, b])]
    areas = [triangle_normal(t) @ n1 for t in proposed]
    if areas[0] < 0 and areas[1] < 0:
        proposed = [t[::-1] for t in proposed]
        areas = [-v for v in areas]
    if min(areas) <= 1e-12:
        return None
    old_score = max(_score(first), _score(second))
    if max(_score(t) for t in proposed) >= old_score-1e-10:
        return None
    return proposed


def flip_planar(triangles: list[Array], groups: list[int], *, max_passes: int = 40) -> tuple[list[Array], list[int], set[int]]:
    """Flip unconstrained interior diagonals; retain coordinates and group IDs."""
    triangles = list(triangles)
    changed: set[int] = set()
    keys = triangle_keys(triangles)
    for _ in range(max_passes):
        edges = defaultdict(list)
        for i, (a, b, c) in enumerate(keys):
            edges[_edge(a, b)].append(i)
            edges[_edge(b, c)].append(i)
            edges[_edge(c, a)].append(i)
        scores = triangle_scores(triangles)
        reserved, flipped = set(), False
        for edge, owners in edges.items():
            if len(owners) != 2 or any(i in reserved for i in owners):
                continue
            i, j = owners
            if max(scores[i], scores[j]) < 0.99:
                continue
            proposed = _candidate(triangles[i], triangles[j], edge, keys[i], keys[j])
            if proposed is None:
                continue
            proposed_keys = triangle_keys(proposed)
            if tuple(sorted(set(proposed_keys[0]) & set(proposed_keys[1]))) in edges:
                continue
            triangles[i], triangles[j] = proposed
            keys[i], keys[j] = proposed_keys
            scores[i], scores[j] = [_score(t) for t in proposed]
            changed.update((groups[i], groups[j]))
            reserved.update(owners)
            flipped = True
        if not flipped:
            break
    return triangles, list(groups), changed


def triangle_scores(triangles: list[Array]) -> Array:
    """Largest corner cosine detects flat triangles even with equal edge lengths."""
    coordinates = np.asarray(triangles)
    vectors = np.roll(coordinates, -1, axis=1)-coordinates
    lengths = np.linalg.norm(vectors, axis=2)
    denominator = np.maximum(lengths*np.roll(lengths, 1, axis=1), 1e-30)
    return cast(Array, (-np.sum(vectors*np.roll(vectors, 1, axis=1), axis=2)/denominator).max(axis=1))
