"""Scordelis-Lo roof deck for MAPDL SHELL281 / SHELL181 shells (#6790).

Public definition: MacNeal and Harder, Finite Elements in Analysis and Design
1 (1985) 3-20. A cylindrical roof of radius 25, length 50, half-angle 40 deg,
thickness 0.25, E = 4.32e8, nu = 0, loaded by self weight 90 per unit area,
with rigid diaphragms at both ends and free straight edges. The published
reference is a vertical displacement of 0.3024 at the middle of a free edge.

The layout matches the CalculiX S8R and MYSTRAN CQUAD4 decks: the whole roof,
x from -25 to 25 between the diaphragms (UY = UZ = 0), angle from -40 to
40 deg with the crown at y = 0, and one crown node at mid-span holding UX = 0
against rigid sliding. Self weight is density 90 / 0.25 = 360 under ACEL 1 in
+Z, which MAPDL applies as gravity acting in -Z. After the solve the deck
writes the tip UZ to ``scordelis_tip.txt``. Units are consistent and
unstated, as in the source.

Elements: SHELL281 (8 nodes, default) or SHELL181 written with KEYOPT(3) = 2
(full integration with incompatible modes). The deck has not yet been run on
a licensed MAPDL; ``deck_sha256`` gives the hash to record with that run.

Accepted inputs: ``divisions`` is a positive integer (NumPy integers accepted)
up to 32, the number of elements along each edge of one quarter (the mesh has
2 x divisions elements each way); ``element`` is one of ``ELEMENTS`` (exact
text).
"""

from __future__ import annotations

import hashlib
import math
from numbers import Integral
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import finite, in_range

RADIUS, HALF_LENGTH, HALF_ANGLE_DEG, THICKNESS = 25.0, 25.0, 40.0, 0.25
YOUNGS_MODULUS, POISSONS_RATIO, LOAD_PER_AREA = 4.32e8, 0.0, 90.0
REFERENCE_DEFLECTION = 0.3024
PASS_BAND = 0.02  # issue #6790 acceptance: within 2 % on the fine mesh
MESH_LADDER = (4, 8, 16)
ELEMENTS = ("SHELL281", "SHELL181")
RESULT_FILE = "scordelis_tip.txt"


def _divisions(value) -> int:
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Integral):
        raise TypeError(f"divisions must be an integer, got {value!r}")
    return int(in_range("divisions", value, 1, 32))


def _element(value) -> str:
    if not isinstance(value, str) or value not in ELEMENTS:
        raise ValueError(f"element must be one of {ELEMENTS}, got {value!r}")
    return value


def _order(element) -> int:
    return 2 if element == "SHELL281" else 1  # grid points per element edge


def tip_node(divisions, element="SHELL281") -> int:
    """Node id at mid-span on the free edge (angle +40 deg)."""
    m = 2 * _divisions(divisions) * _order(_element(element))  # grid steps each way
    return m // 2 * (m + 1) + m + 1  # i = m/2 (mid-span), j = m (free edge)


def write_deck(path, divisions, element="SHELL281") -> Path:
    """Write ``path`` (APDL input) for a 2n x 2n whole-roof mesh and return it."""
    n = 2 * _divisions(divisions)
    element = _element(element)
    p = _order(element)
    m = n * p
    node_id = lambda i, j: i * (m + 1) + j + 1  # noqa: E731
    half_angle = math.radians(HALF_ANGLE_DEG)
    lines = [f"/TITLE,Scordelis-Lo roof whole model {n}x{n} {element}", "/PREP7",
             f"ET,1,{element}"]
    if element == "SHELL181":
        lines.append("KEYOPT,1,3,2")
    lines += [f"MP,EX,1,{YOUNGS_MODULUS!r}", f"MP,PRXY,1,{POISSONS_RATIO!r}",
              f"MP,DENS,1,{LOAD_PER_AREA / THICKNESS!r}",
              "SECTYPE,1,SHELL", f"SECDATA,{THICKNESS!r}"]
    for i in range(m + 1):
        x = HALF_LENGTH * (2 * i / m - 1.0)
        for j in range(m + 1):
            if p == 2 and i % 2 and j % 2:
                continue  # SHELL281 has no centre node
            theta = half_angle * (2 * j / m - 1.0)
            lines.append(f"N,{node_id(i, j)},{x!r},{RADIUS * math.sin(theta)!r},"
                         f"{RADIUS * math.cos(theta)!r}")
    for a in range(n):
        for b in range(n):
            i, j = p * a, p * b
            ids = [node_id(i, j), node_id(i + p, j), node_id(i + p, j + p), node_id(i, j + p)]
            if p == 2:  # midside nodes M, N, O, P
                ids += [node_id(i + 1, j), node_id(i + 2, j + 1),
                        node_id(i + 1, j + 2), node_id(i, j + 1)]
            lines.append("E," + ",".join(map(str, ids)))
    for i in (0, m):
        for j in range(m + 1):
            lines += [f"D,{node_id(i, j)},UY,0", f"D,{node_id(i, j)},UZ,0"]
    lines += [f"D,{node_id(m // 2, m // 2)},UX,0", "FINISH",
              "/SOLU", "ANTYPE,STATIC", "ACEL,0,0,1", "SOLVE", "FINISH",
              "/POST1", "SET,LAST", f"*GET,TIPUZ,NODE,{tip_node(divisions, element)},U,Z",
              f"*CFOPEN,{RESULT_FILE[:-4]},txt", "*VWRITE,TIPUZ", "(E24.15)", "*CFCLOS",
              "FINISH", ""]
    path = Path(path)
    path.write_text("\n".join(lines), encoding="utf-8")
    return path


def deck_sha256(path) -> str:
    """SHA-256 of the deck bytes, to record with a licensed run."""
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def read_tip_deflection(result_path) -> float:
    """Downward displacement (positive down) from the deck's ``scordelis_tip.txt``."""
    text = Path(result_path).read_text(encoding="utf-8").split()
    try:
        value = float(text[0])
    except (IndexError, ValueError):
        raise ValueError(f"no tip displacement in {result_path}") from None
    return -finite("tip UZ", value)


def relative_error(value) -> float:
    """Signed error of ``value`` against the published 0.3024."""
    return (value - REFERENCE_DEFLECTION) / REFERENCE_DEFLECTION
