"""Scordelis-Lo roof deck for MYSTRAN CQUAD4 shells (#6790).

Public definition: MacNeal and Harder, Finite Elements in Analysis and Design
1 (1985) 3-20. A cylindrical roof of radius 25, length 50, half-angle 40 deg,
thickness 0.25, E = 4.32e8, nu = 0, loaded by self weight 90 per unit area,
with rigid diaphragms at both ends and free straight edges. The published
reference is a vertical displacement of 0.3024 at the middle of a free edge.

The whole roof is modelled on the same layout as the CalculiX S8R deck: x runs
from -25 to 25 between the diaphragms (SPC on T2 and T3) and the angle from
-40 to 40 deg, crown at y = 0. One grid, mid-span on the crown, holds T1
against rigid sliding. Self weight is applied as nodal FORCE cards: each
element carries 90 times its curved surface area (length step times radius
times angle step), shared equally by its four grids. Units are consistent and
unstated, as in the source.

The QUAD4 formulation is chosen with MYSTRAN's PARAM QUAD4TYP and recorded
in the deck; MITC4 is the default here. MYSTRAN 19.0.0 runs on this deck at
16 per quarter edge gave: MITC4 0.30471 (+0.76 %); MIN4, also what a deck
without the PARAM gets, 0.33879 (+12.0 %); MIN4T 0.32632 (+7.9 %). The MIN4
and MIN4T misses are recorded findings, not passes (issue #6790).

Accepted inputs: ``element`` is one of ``QUAD4_TYPES`` (exact text);
``divisions`` is a positive integer (NumPy integers accepted)
up to 32, the number of CQUAD4 elements along each edge of one quarter (the
mesh has 2 x divisions elements each way).
"""

from __future__ import annotations

import math
from numbers import Integral
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import in_range

from .bdf_writer import BDFWriter
from .result_parser import MystranResultParser

RADIUS, HALF_LENGTH, HALF_ANGLE_DEG, THICKNESS = 25.0, 25.0, 40.0, 0.25
YOUNGS_MODULUS, POISSONS_RATIO, LOAD_PER_AREA = 4.32e8, 0.0, 90.0
REFERENCE_DEFLECTION = 0.3024
PASS_BAND = 0.02  # issue #6790 acceptance: within 2 % on the fine mesh
MESH_LADDER = (4, 8, 16)
QUAD4_TYPES = ("MITC4", "MITC4+", "MIN4", "MIN4T")


def _divisions(value) -> int:
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Integral):
        raise TypeError(f"divisions must be an integer, got {value!r}")
    return int(in_range("divisions", value, 1, 32))


def _element(value) -> str:
    if not isinstance(value, str) or value not in QUAD4_TYPES:
        raise ValueError(f"element must be one of {QUAD4_TYPES}, got {value!r}")
    return value


def tip_grid(divisions) -> int:
    """1-based GRID id at mid-span on the free edge (angle +40 deg)."""
    n = 2 * _divisions(divisions)
    return n // 2 * (n + 1) + n + 1  # i = n/2 (mid-span), j = n (free edge)


def write_deck(path, divisions, element="MITC4") -> Path:
    """Write ``path`` (.bdf) for a 2n x 2n CQUAD4 whole-roof mesh and return it."""
    n = 2 * _divisions(divisions)
    element = _element(element)
    side = n + 1
    node = lambda i, j: i * side + j  # noqa: E731  (0-based for BDFWriter)
    half_angle = math.radians(HALF_ANGLE_DEG)
    nodes = np.array([
        (HALF_LENGTH * (2 * i / n - 1.0),
         RADIUS * math.sin(half_angle * (2 * j / n - 1.0)),
         RADIUS * math.cos(half_angle * (2 * j / n - 1.0)))
        for i in range(side) for j in range(side)
    ])
    quads = [(node(i, j), node(i + 1, j), node(i + 1, j + 1), node(i, j + 1))
             for i in range(n) for j in range(n)]
    writer = BDFWriter(nodes, {"Quadrilateral 4": {"connectivity": quads}},
                       title=f"Scordelis-Lo roof, whole model, {n}x{n} CQUAD4 {element}")
    writer.add_param("QUAD4TYP", element)
    writer.add_material("ROOF", YOUNGS_MODULUS, POISSONS_RATIO)
    writer.add_shell_section("Quadrilateral 4", "ROOF", THICKNESS)
    writer.add_spc([node(i, j) for i in (0, n) for j in range(side)], "23")
    writer.add_spc([node(n // 2, n // 2)], "1")
    element_area = (2 * HALF_LENGTH / n) * RADIUS * (2 * half_angle / n)
    by_share: dict[int, list[int]] = {}
    for i in range(side):
        for j in range(side):
            share = (2 - (i in (0, n))) * (2 - (j in (0, n)))  # 1, 2 or 4 elements
            by_share.setdefault(share, []).append(node(i, j))
    for share, ids in sorted(by_share.items()):
        writer.add_force(ids, LOAD_PER_AREA * element_area * share / 4, (0.0, 0.0, -1.0))
    writer.set_outputs(disp=True, stress=False, spcforce=True)
    return writer.write(Path(path))


def read_tip_deflection(f06_path, divisions) -> float:
    """Downward displacement (positive down) of the tip grid from a MYSTRAN F06."""
    parser = MystranResultParser("roof", Path(f06_path).parent)
    summary = parser.parse_f06_text(Path(f06_path).read_text(encoding="utf-8", errors="replace"))
    if summary["errors"]:
        raise ValueError(f"MYSTRAN errors in {f06_path}: {summary['errors'][:3]}")
    try:
        return -parser.get_displacement(tip_grid(divisions))["t3"]
    except KeyError:
        raise ValueError(f"no tip displacement in {f06_path}") from None


def relative_error(value) -> float:
    """Signed error of ``value`` against the published 0.3024."""
    return (value - REFERENCE_DEFLECTION) / REFERENCE_DEFLECTION
