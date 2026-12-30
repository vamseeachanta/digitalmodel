# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Rigid-body aggregation using the parallel-axis identity.

Source: pinned IEA-15-240-RWT tabular component properties, cited in basis.yml.
Tower quadrature integrates piecewise-linear density times a quadratic exactly.
"""
from __future__ import annotations

from typing import Any

import numpy as np

from digitalmodel.common.validate import finite, finite_values, positive
from digitalmodel.marine_ops._checks import finite_all, non_negative


def parallel_axis(mass: float, center: Any) -> np.ndarray:
    """Return the inertia shift m[(r dot r)I - r outer r]."""
    non_negative(mass=mass)
    vector = np.asarray(center, dtype=float)
    finite_all("center", vector.ravel())
    return mass * (vector @ vector * np.eye(3) - np.outer(vector, vector))


def aggregate(basis: dict, reading: str) -> dict:
    """Aggregate finite component properties at still water level.

    Use positive masses, three-component centres, 3x3 inertias and a numeric
    tower table with increasing elevations, line mass and section inertia.
    The RNA tensor origin is either at_cg or at_tower_top.
    """
    if not isinstance(reading, str) or reading not in ("at_cg", "at_tower_top"):
        raise ValueError("reading must be at_cg or at_tower_top")
    system = basis["system"]
    tower = finite_values("tower_table", system["tower_table"]["value"])
    if (tower.ndim != 2 or len(tower) < 2 or tower.shape[1] < 5
            or not np.all(np.diff(tower[:, 0]) > 0)):
        raise ValueError("tower_table requires at least two strictly increasing elevations")
    nodes, weights = np.polynomial.legendre.leggauss(3)
    tower_integrals = np.zeros(4)
    for left, right in zip(tower[:-1], tower[1:]):
        z = (right[0] + left[0]) / 2 + (right[0] - left[0]) / 2 * nodes
        density = np.interp(z, [left[0], right[0]], [left[3], right[3]])
        section = np.interp(z, [left[0], right[0]], [left[4], right[4]])
        weight = weights * (right[0] - left[0]) / 2
        tower_integrals += np.array([
            weight @ density, weight @ (density * z),
            weight @ (density * z**2 + section), weight @ (2 * section),
        ])
    tower_mass, tower_first, transverse, polar = tower_integrals
    platform_mass = positive("platform_mass", system["platform_mass"]["value"])
    platform_cg = finite_values("platform_center_of_gravity", system["platform_center_of_gravity"]["value"])
    rna_mass = positive("rna_mass", system["rna_mass"]["value"])
    rna_cg = finite_values("rna_center_of_gravity", system["rna_center_of_gravity"]["value"])
    rna_inertia = finite_values("rna_inertia_cg", system["rna_inertia_cg"]["value"])
    platform_inertia = finite_values("platform_inertia_cg", system["platform_inertia_cg"]["value"])
    if platform_cg.shape != (3,) or rna_cg.shape != (3,):
        raise ValueError("Centres of gravity must have three coordinates")
    if platform_inertia.shape != (3, 3) or rna_inertia.shape != (3, 3):
        raise ValueError("Component inertias must be 3x3 tensors")
    # Retain the same published F:K endpoint for both origin interpretations.
    # The other published tensor remains an independent identity comparator.
    relative = rna_cg - np.array([0, 0, finite("tower_top", system["tower_top"]["value"])])
    readings = {"at_cg": rna_inertia,
                "at_tower_top": rna_inertia - parallel_axis(rna_mass, relative)}
    rna_at_cg = readings[reading]
    inertia = (platform_inertia
               + parallel_axis(platform_mass, platform_cg)
               + np.diag([transverse, transverse, polar])
               + rna_at_cg + parallel_axis(rna_mass, rna_cg))
    mass = platform_mass + tower_mass + rna_mass
    cg = (platform_mass * platform_cg + rna_mass * rna_cg
          + np.array([0, 0, tower_first])) / mass
    return {"mass": float(mass), "cg": cg, "inertia_swl": inertia,
            "inertia_cg": inertia - parallel_axis(mass, cg)}
