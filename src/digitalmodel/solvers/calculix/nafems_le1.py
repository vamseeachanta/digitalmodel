"""NAFEMS LE1 elliptic membrane deck for CalculiX CPS8 elements (#6790).

Public definition, as recorded in benchmarks/fe10_nafems_le1/expected.md
(axia-fem gen_nafems.py, MIT; FEATool ex_planestress5.m, Precise Simulation
licence; only the published numbers are cited): a quarter elliptic membrane
between the inner ellipse with semi-axes 2000 mm (x) and 1000 mm (y) and the
outer ellipse with semi-axes 3250 mm and 2750 mm;
thickness 100 mm; E = 210000 MPa, nu = 0.3; plane stress; outward normal
pressure 10 MPa on the outer edge; u_x = 0 on x = 0 and u_y = 0 on y = 0.
The published reference is sigma_yy = 92.7 MPa at point D (2000, 0) mm.

Mesh: the same mapping as the MYSTRAN decks (x = a(s) cos t, y = b(s) sin t,
a and b linear in s), here with 8-node quadratic CPS8 elements whose
mid-side nodes lie on the mapping. The outer-edge pressure is an element
face load (face 2), negative because a CalculiX pressure acts into the face.
sigma_yy at D is read from the .frd nodal stress, which CalculiX
extrapolates from the integration points. Units: N, mm, MPa.

Accepted input: ``radial`` is a positive integer (NumPy integers accepted)
up to 32, the number of elements across the membrane; there are three times
as many elements around it, as in the MYSTRAN ladder.
"""

from __future__ import annotations

import math
from numbers import Integral
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import in_range
from digitalmodel.solvers.calculix.result_parser import CalculiXResultParser

INNER_A, INNER_B, OUTER_A, OUTER_B = 2000.0, 1000.0, 3250.0, 2750.0
THICKNESS, YOUNGS_MODULUS, POISSONS_RATIO, PRESSURE = 100.0, 210000.0, 0.3, 10.0
REFERENCE_STRESS = 92.7  # MPa, sigma_yy at point D
PASS_BAND = 0.02  # issue #6790 acceptance: within 2 % on the fine mesh
MESH_LADDER = (2, 4, 8)  # elements across; 3x as many around

POINT_D_NODE = 1  # inner edge on the x axis, (2000, 0) mm


def _radial(value) -> int:
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Integral):
        raise TypeError(f"radial must be an integer, got {value!r}")
    return int(in_range("radial", value, 1, 32))


def _xy(s: float, t: float) -> tuple[float, float]:
    a = INNER_A + s * (OUTER_A - INNER_A)
    b = INNER_B + s * (OUTER_B - INNER_B)
    x = 0.0 if t == 1.0 else a * math.cos(t * math.pi / 2)
    y = 0.0 if t == 0.0 else b * math.sin(t * math.pi / 2)
    return x, y


def write_deck(path, radial) -> Path:
    """Write ``path`` (.inp) for a radial x 3*radial CPS8 mesh and return it."""
    nr = _radial(radial)
    nt = 3 * nr
    path = Path(path)
    side_t = 2 * nt + 1
    node_id = lambda i, j: i * side_t + j + 1  # noqa: E731
    lines = ["*HEADING", f"NAFEMS LE1 elliptic membrane, {nr}x{nt} CPS8", "*NODE"]
    for i in range(2 * nr + 1):
        for j in range(side_t):
            if i % 2 and j % 2:
                continue  # CPS8 has no centre node
            x, y = _xy(i / (2 * nr), j / (2 * nt))
            lines.append(f"{node_id(i, j)}, {x!r}, {y!r}")
    lines.append("*ELEMENT, TYPE=CPS8, ELSET=EALL")
    for a in range(nr):
        for b in range(nt):
            i, j = 2 * a, 2 * b
            ids = [node_id(i, j), node_id(i + 2, j), node_id(i + 2, j + 2),
                   node_id(i, j + 2), node_id(i + 1, j), node_id(i + 2, j + 1),
                   node_id(i + 1, j + 2), node_id(i, j + 1)]
            lines.append(f"{a * nt + b + 1}, " + ", ".join(map(str, ids)))

    def nset(name, members):
        lines.append(f"*NSET, NSET={name}")
        lines.extend(f"{m}," for m in members)

    nset("YSYM", [node_id(i, 0) for i in range(2 * nr + 1)])
    nset("XSYM", [node_id(i, 2 * nt) for i in range(2 * nr + 1)])
    lines.append("*ELSET, ELSET=OUTER")
    lines.extend(f"{(nr - 1) * nt + b + 1}," for b in range(nt))
    lines += [
        "*MATERIAL, NAME=STEEL", "*ELASTIC", f"{YOUNGS_MODULUS!r}, {POISSONS_RATIO!r}",
        "*SOLID SECTION, ELSET=EALL, MATERIAL=STEEL", f"{THICKNESS!r}",
        "*BOUNDARY", "YSYM, 2, 2", "XSYM, 1, 1",
        "*STEP", "*STATIC", "*DLOAD", f"OUTER, P2, {-PRESSURE!r}",
        "*NODE FILE", "S", "*END STEP", "",
    ]
    path.write_text("\n".join(lines), encoding="utf-8")
    return path


def read_point_d_stress(work_dir, job_name) -> float:
    """sigma_yy (MPa) at point D from the ccx .frd file (stress extrapolated to nodes)."""
    return CalculiXResultParser(job_name, Path(work_dir)).get_stress_at_node(POINT_D_NODE)["syy"]


def relative_error(value) -> float:
    """Signed error of ``value`` against the published 92.7 MPa."""
    return (value - REFERENCE_STRESS) / REFERENCE_STRESS
