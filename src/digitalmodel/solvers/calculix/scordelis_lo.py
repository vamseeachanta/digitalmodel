"""Scordelis-Lo roof deck for CalculiX S8R shells (#6790).

Public definition: MacNeal and Harder, Finite Elements in Analysis and Design
1 (1985) 3-20. A cylindrical roof of radius 25, length 50, half-angle 40 deg,
thickness 0.25, E = 4.32e8, nu = 0, loaded by self weight 90 per unit area,
with rigid diaphragms at both ends and free straight edges. The published
reference is a vertical displacement of 0.3024 at the middle of a free edge.

The whole roof is modelled, so no rotational symmetry constraint is needed:
x runs from -25 to 25 between the diaphragms (uy = uz = 0) and the angle from
-40 to 40 deg, with the crown at y = 0. One node, mid-span on the crown, holds
ux = 0 against rigid sliding. Units are consistent and unstated, as in the
source.

Accepted input: ``divisions`` is a positive integer (NumPy integers accepted)
up to 32, the number of S8R elements along each edge of one quarter (the
mesh has 2 x divisions elements each way).
"""

from __future__ import annotations

import math
import re
from numbers import Integral
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import in_range

RADIUS, HALF_LENGTH, HALF_ANGLE_DEG, THICKNESS = 25.0, 25.0, 40.0, 0.25
YOUNGS_MODULUS, POISSONS_RATIO, LOAD_PER_AREA = 4.32e8, 0.0, 90.0
REFERENCE_DEFLECTION = 0.3024
PASS_BAND = 0.02  # issue #6790 acceptance: within 2 % on the fine mesh
MESH_LADDER = (4, 8, 16)

_BLOCK = re.compile(r"displacements \(vx,vy,vz\) for set TIP and time\s+\S+\s*\n"
                    r"\s*\n?\s*(\d+)\s+(\S+)\s+(\S+)\s+(\S+)")


def _divisions(value) -> int:
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Integral):
        raise TypeError(f"divisions must be an integer, got {value!r}")
    return int(in_range("divisions", value, 1, 32))


def tip_node(divisions) -> int:
    """Node id at mid-span on the free edge."""
    n = _divisions(divisions)
    return 2 * n * (4 * n + 1) + 4 * n + 1  # i = 2n (mid-span), j = 4n (free edge)


def write_deck(path, divisions) -> Path:
    """Write ``path`` (.inp) for a 2n x 2n S8R whole-roof mesh and return it."""
    q = _divisions(divisions)
    n = 2 * q  # elements each way over the whole roof
    path = Path(path)
    side = 2 * n + 1
    node_id = lambda i, j: i * side + j + 1  # noqa: E731
    lines = ["*HEADING", f"Scordelis-Lo roof, whole model, {n}x{n} S8R", "*NODE"]
    for i in range(side):
        x = HALF_LENGTH * (i / n - 1.0)
        for j in range(side):
            if i % 2 and j % 2:
                continue  # S8R has no centre node
            theta = math.radians(HALF_ANGLE_DEG) * (j / n - 1.0)
            lines.append(f"{node_id(i, j)}, {x!r}, {RADIUS * math.sin(theta)!r}, "
                         f"{RADIUS * math.cos(theta)!r}")
    lines.append("*ELEMENT, TYPE=S8R, ELSET=EALL")
    for a in range(n):
        for b in range(n):
            i, j = 2 * a, 2 * b
            ids = [node_id(i, j), node_id(i + 2, j), node_id(i + 2, j + 2),
                   node_id(i, j + 2), node_id(i + 1, j), node_id(i + 2, j + 1),
                   node_id(i + 1, j + 2), node_id(i, j + 1)]
            lines.append(f"{a * n + b + 1}, " + ", ".join(map(str, ids)))

    def nset(name, members):
        lines.append(f"*NSET, NSET={name}")
        lines.extend(f"{m}," for m in members)

    nset("ANCHOR", [node_id(n, n)])
    nset("DIAPHRAGM", [node_id(i, j) for i in (0, side - 1) for j in range(side)])
    nset("TIP", [tip_node(q)])
    density = LOAD_PER_AREA / THICKNESS  # gravity 1 -> 90 per unit area
    lines += [
        "*MATERIAL, NAME=ROOF", "*ELASTIC", f"{YOUNGS_MODULUS!r}, {POISSONS_RATIO!r}",
        "*DENSITY", f"{density!r}",
        "*SHELL SECTION, ELSET=EALL, MATERIAL=ROOF", f"{THICKNESS!r}",
        "*BOUNDARY", "ANCHOR, 1, 1", "DIAPHRAGM, 2, 3",
        "*STEP", "*STATIC", "*DLOAD", "EALL, GRAV, 1., 0., 0., -1.",
        "*NODE PRINT, NSET=TIP", "U", "*END STEP", "",
    ]
    path.write_text("\n".join(lines), encoding="utf-8")
    return path


def read_tip_deflection(dat_path) -> float:
    """Downward displacement (positive down) of the TIP node from a ccx .dat file."""
    match = _BLOCK.search(Path(dat_path).read_text(encoding="utf-8"))
    if match is None:
        raise ValueError(f"no TIP displacement block in {dat_path}")
    return -float(match.group(4))


def relative_error(value) -> float:
    """Signed error of ``value`` against the published 0.3024."""
    return (value - REFERENCE_DEFLECTION) / REFERENCE_DEFLECTION
