"""Geometry shared by triangle and quad panel operations."""

import numpy as np


def corners(panel):
    """Distinct cyclic indices, excluding both supported padding forms."""
    return list(dict.fromkeys(int(v) for v in panel if v >= 0))


def aspect_ratios(mesh):
    ratios = np.full(mesh.n_panels, np.inf)
    for i, panel in enumerate(mesh.panels):
        points = mesh.vertices[corners(panel)]
        lengths = np.linalg.norm(np.roll(points, -1, axis=0) - points, axis=1)
        edges = lengths[lengths > 1e-12]
        if len(edges) >= 2:
            ratios[i] = edges.max() / edges.min()
    return ratios


def symmetry_reference(centroid, symmetry):
    """Centroid of a component and its reflection(s)."""
    for axis, letter in enumerate("xy"):
        if letter in (symmetry or "").lower():
            centroid[axis] = 0
    return centroid
