"""NAFEMS LE1 elliptic membrane deck for MAPDL PLANE183 / PLANE182 (#6790).

Public definition, as recorded in benchmarks/fe10_nafems_le1/expected.md and
used by the CalculiX CPS8 deck: a quarter elliptic membrane between the inner
ellipse with semi-axes 2000 mm (x) and 1000 mm (y) and the outer ellipse with
semi-axes 3250 mm and 2750 mm; thickness 100 mm; E = 210000 MPa, nu = 0.3;
plane stress; outward normal pressure 10 MPa on the outer edge; u_x = 0 on
x = 0 and u_y = 0 on y = 0. The published reference is sigma_yy = 92.7 MPa
at point D (2000, 0) mm.

Mesh: the same mapping and ladder as the CalculiX and MYSTRAN decks
(x = a(s) cos t, y = b(s) sin t, a and b linear in s), ``radial`` elements
across and three times as many around. Elements: PLANE183 (8 nodes, default)
or PLANE182 written with KEYOPT(1) = 2 (enhanced strain); both with
KEYOPT(3) = 3 (plane stress with thickness) and the thickness as a PLANE
section. The outer-edge pressure is an element face load on face 2 (J-K),
negative because a MAPDL pressure acts into the face. After the solve the
deck writes the averaged nodal sigma_yy at D to ``le1_syy_d.txt``.
Units: N, mm, MPa. The deck has not yet been run on a licensed MAPDL;
``deck_sha256`` gives the hash to record with that run.

Accepted inputs: ``radial`` is a positive integer (NumPy integers accepted)
up to 32; ``element`` is one of ``ELEMENTS`` (exact text).
"""

from __future__ import annotations

import hashlib
import math
from numbers import Integral
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import finite, in_range

INNER_A, INNER_B, OUTER_A, OUTER_B = 2000.0, 1000.0, 3250.0, 2750.0
THICKNESS, YOUNGS_MODULUS, POISSONS_RATIO, PRESSURE = 100.0, 210000.0, 0.3, 10.0
REFERENCE_STRESS = 92.7  # MPa, sigma_yy at point D
PASS_BAND = 0.02  # issue #6790 acceptance: within 2 % on the fine mesh
MESH_LADDER = (2, 4, 8)  # elements across; 3x as many around
ELEMENTS = ("PLANE183", "PLANE182")
RESULT_FILE = "le1_syy_d.txt"
POINT_D_NODE = 1  # inner edge on the x axis, (2000, 0) mm


def _radial(value) -> int:
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Integral):
        raise TypeError(f"radial must be an integer, got {value!r}")
    return int(in_range("radial", value, 1, 32))


def _element(value) -> str:
    if not isinstance(value, str) or value not in ELEMENTS:
        raise ValueError(f"element must be one of {ELEMENTS}, got {value!r}")
    return value


def _xy(s: float, t: float) -> tuple[float, float]:
    a = INNER_A + s * (OUTER_A - INNER_A)
    b = INNER_B + s * (OUTER_B - INNER_B)
    x = 0.0 if t == 1.0 else a * math.cos(t * math.pi / 2)
    y = 0.0 if t == 0.0 else b * math.sin(t * math.pi / 2)
    return x, y


def write_deck(path, radial, element="PLANE183") -> Path:
    """Write ``path`` (APDL input) for a radial x 3*radial mesh and return it."""
    nr = _radial(radial)
    element = _element(element)
    nt = 3 * nr
    p = 2 if element == "PLANE183" else 1  # grid points per element edge
    side_t = p * nt + 1
    node_id = lambda i, j: i * side_t + j + 1  # noqa: E731
    lines = [f"/TITLE,NAFEMS LE1 elliptic membrane {nr}x{nt} {element}", "/PREP7",
             f"ET,1,{element}", "KEYOPT,1,3,3"]
    if element == "PLANE182":
        lines.append("KEYOPT,1,1,2")
    lines += [f"MP,EX,1,{YOUNGS_MODULUS!r}", f"MP,PRXY,1,{POISSONS_RATIO!r}",
              "SECTYPE,1,PLANE", f"SECDATA,{THICKNESS!r}"]
    for i in range(p * nr + 1):
        for j in range(side_t):
            if p == 2 and i % 2 and j % 2:
                continue  # PLANE183 has no centre node
            x, y = _xy(i / (p * nr), j / (p * nt))
            lines.append(f"N,{node_id(i, j)},{x!r},{y!r}")
    for a in range(nr):
        for b in range(nt):
            i, j = p * a, p * b
            ids = [node_id(i, j), node_id(i + p, j), node_id(i + p, j + p), node_id(i, j + p)]
            if p == 2:  # midside nodes M, N, O, P
                ids += [node_id(i + 1, j), node_id(i + 2, j + 1),
                        node_id(i + 1, j + 2), node_id(i, j + 1)]
            lines.append("E," + ",".join(map(str, ids)))
    for i in range(p * nr + 1):
        lines += [f"D,{node_id(i, 0)},UY,0", f"D,{node_id(i, p * nt)},UX,0"]
    lines.append("FINISH")
    lines += ["/SOLU", "ANTYPE,STATIC"]
    lines += [f"SFE,{(nr - 1) * nt + b + 1},2,PRES,0,{-PRESSURE!r}" for b in range(nt)]
    lines += ["SOLVE", "FINISH", "/POST1", "SET,LAST",
              f"*GET,SYYD,NODE,{POINT_D_NODE},S,Y",
              f"*CFOPEN,{RESULT_FILE[:-4]},txt", "*VWRITE,SYYD", "(E24.15)", "*CFCLOS",
              "FINISH", ""]
    path = Path(path)
    path.write_text("\n".join(lines), encoding="utf-8")
    return path


def deck_sha256(path) -> str:
    """SHA-256 of the deck bytes, to record with a licensed run."""
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def read_point_d_stress(result_path) -> float:
    """sigma_yy (MPa) at point D from the deck's ``le1_syy_d.txt``."""
    text = Path(result_path).read_text(encoding="utf-8").split()
    try:
        value = float(text[0])
    except (IndexError, ValueError):
        raise ValueError(f"no point D stress in {result_path}") from None
    return finite("sigma_yy at D", value)


def relative_error(value) -> float:
    """Signed error of ``value`` against the published 92.7 MPa."""
    return (finite("sigma_yy", value) - REFERENCE_STRESS) / REFERENCE_STRESS
