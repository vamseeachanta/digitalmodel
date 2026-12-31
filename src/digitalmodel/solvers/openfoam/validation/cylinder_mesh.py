"""ABOUTME: Cylinder body, boundary fields and force output for the Re=100 case.

The block topology is the coarse grid of the VS-01 run record
(docs/domains/cfd/runs/vs-01-cylinder-re100/make_case.py): a four-block O-grid
from the cylinder to a square of half side 2 D, then eight rectangular blocks
(inlet 20 D upstream, outlet 50 D downstream, slip sides 20 D from the axis).
All lengths scale with the diameter D; the mesh is one cell of depth D.
"""

from __future__ import annotations

import math
from typing import Dict, List, Tuple

from digitalmodel.common.validate import positive

__all__ = [
    "render_cylinder_block_mesh", "render_cylinder_fields", "render_force_functions",
    "render_wake_perturbation",
]

_UP, _DOWN, _HALF, _SQUARE = 20.0, 50.0, 20.0, 2.0  # in diameters
# Coarse VS-01 cell counts and radial grading (last/first cell, outward).
_NQ, _NR, _NUP, _NDOWN, _NSIDE = 32, 32, 24, 160, 24
_G_RADIAL = 12.0


def _geometric_ratio(length: float, n: int, h_small: float) -> float:
    """Last/first cell ratio of ``n`` cells over ``length`` with small end ``h_small``."""
    lo, hi = 1.0 + 1e-12, 2.0
    for _ in range(200):
        q = 0.5 * (lo + hi)
        lo, hi = (lo, q) if h_small * (q**n - 1) / (q - 1) > length else (q, hi)
    return q ** (n - 1)


def render_cylinder_block_mesh(diameter: float) -> str:
    """blockMeshDict body for a cylinder of ``diameter`` (m, finite, > 0)."""
    d = positive("diameter", diameter)
    h = 2 * _SQUARE / _NQ  # O-grid spacing on the square, in diameters
    g_up = _geometric_ratio(_UP - _SQUARE, _NUP, h)
    g_down = _geometric_ratio(_DOWN - _SQUARE, _NDOWN, h)
    g_side = _geometric_ratio(_HALF - _SQUARE, _NSIDE, h)
    ang = [math.radians(t) for t in (-135, -45, 45, 135)]
    verts: List[Tuple[float, float]] = [(0.5 * math.cos(t), 0.5 * math.sin(t)) for t in ang]
    xs, ys = (-_UP, -_SQUARE, _SQUARE, _DOWN), (-_HALF, -_SQUARE, _SQUARE, _HALF)
    lat: Dict[Tuple[int, int], int] = {}
    for j, y in enumerate(ys):
        for i, x in enumerate(xs):
            lat[i, j] = len(verts)
            verts.append((x, y))
    sq = [lat[1, 1], lat[2, 1], lat[2, 2], lat[1, 2]]
    blocks, arcs = [], []
    for k in range(4):
        a, b = k, (k + 1) % 4
        blocks.append(((a, sq[a], sq[b], b), _NR, _NQ, _G_RADIAL, 1.0))
        t = ang[a] + math.pi / 4
        arcs.append((a, b, 0.5 * math.cos(t), 0.5 * math.sin(t)))
    nx, ny = (_NUP, _NQ, _NDOWN), (_NSIDE, _NQ, _NSIDE)
    gx, gy = (1 / g_up, 1.0, g_down), (1 / g_side, 1.0, g_side)
    for j in range(3):
        for i in range(3):
            if (i, j) != (1, 1):
                quad = (lat[i, j], lat[i + 1, j], lat[i + 1, j + 1], lat[i, j + 1])
                blocks.append((quad, nx[i], ny[j], gx[i], gy[j]))
    nv = len(verts)
    patches = {
        "inlet": ("patch", [(lat[0, j + 1], lat[0, j]) for j in range(3)]),
        "outlet": ("patch", [(lat[3, j], lat[3, j + 1]) for j in range(3)]),
        "sides": ("patch", [(lat[i, 0], lat[i + 1, 0]) for i in range(3)]
                  + [(lat[i + 1, 3], lat[i, 3]) for i in range(3)]),
        "cylinder": ("wall", [((k + 1) % 4, k) for k in range(4)]),
    }
    v = "\n".join(f"    ({x:.10g} {y:.10g} {z})" for z in (0, 1) for x, y in verts)
    b = "\n".join(
        f"    hex ({' '.join(map(str, q))} {' '.join(str(i + nv) for i in q)}) "
        f"({n1} {n2} 1) simpleGrading ({g1:.10g} {g2:.10g} 1)"
        for q, n1, n2, g1, g2 in blocks)
    e = "\n".join(f"    arc {p + o} {c + o} ({x:.10g} {y:.10g} {z})"
                  for p, c, x, y in arcs for o, z in ((0, 0), (nv, 1)))
    out = []
    for name, (typ, segs) in patches.items():
        faces = " ".join(f"({p} {c} {c + nv} {p + nv})" for p, c in segs)
        out.append(f"    {name}\n    {{\n        type {typ};\n        faces ({faces});\n    }}")
    ends = " ".join(f"({' '.join(map(str, q[::-1]))})" for q, *_ in blocks) + " " + \
        " ".join(f"({' '.join(str(i + nv) for i in q)})" for q, *_ in blocks)
    out.append(f"    frontAndBack\n    {{\n        type empty;\n        faces ({ends});\n    }}")
    return (f"scale {d:.12g};\nvertices\n(\n{v}\n);\nblocks\n(\n{b}\n);\nedges\n(\n{e}\n);\n"
            "boundary\n(\n" + "\n".join(out) + "\n);\n")


def render_cylinder_fields(velocity: float) -> Dict[str, Tuple[str, str]]:
    """(class, body) of 0/U and 0/p for free stream ``velocity`` (m/s, finite, > 0)."""
    u = positive("velocity", velocity)
    uniform = f"uniform ({u:.12g} 0 0)"
    u_bc = {"inlet": f"type fixedValue; value {uniform};",
            "outlet": f"type inletOutlet; inletValue uniform (0 0 0); value {uniform};",
            "sides": "type slip;", "cylinder": "type noSlip;", "frontAndBack": "type empty;"}
    p_bc = {"inlet": "type zeroGradient;", "outlet": "type fixedValue; value uniform 0;",
            "sides": "type slip;", "cylinder": "type zeroGradient;", "frontAndBack": "type empty;"}

    def body(dims: str, internal: str, bcs: Dict[str, str]) -> str:
        rows = "\n".join(f"    {k} {{ {v} }}" for k, v in bcs.items())
        return f"dimensions {dims};\ninternalField {internal};\nboundaryField\n{{\n{rows}\n}}\n"

    return {"U": ("volVectorField", body("[0 1 -1 0 0 0 0]", uniform, u_bc)),
            "p": ("volScalarField", body("[0 2 -2 0 0 0 0]", "uniform 0", p_bc))}


def render_force_functions(diameter: float, velocity: float, rho: float) -> str:
    """controlDict ``functions`` writing forces and coefficients of the cylinder each step."""
    d = positive("diameter", diameter)
    u = positive("velocity", velocity)
    r = positive("rho", rho)
    common = (f"libs (forces); writeControl timeStep; writeInterval 1; patches (cylinder); "
              f"rho rhoInf; rhoInf {r:.12g}; CofR (0 0 0);")
    return ("functions\n{\n"
            f"    forces1 {{ type forces; {common} }}\n"
            f"    forceCoeffs1 {{ type forceCoeffs; {common} liftDir (0 1 0); dragDir (1 0 0); "
            f"pitchAxis (0 0 1); magUInf {u:.12g}; lRef {d:.12g}; Aref {d * d:.12g}; }}\n}}\n")


def render_wake_perturbation(diameter: float, velocity: float) -> str:
    """setFieldsDict body that breaks the wake symmetry at the start.

    A symmetric start sheds only once round-off grows, which can take most
    of the record (#4274 item 44). VS-01 seeds a weak vortex instead. Here
    ``setFields`` gives the cells in the box 0.5 D < x < 3 D, 0 < y < D
    (upper half of the near wake only) a transverse velocity of half the
    free stream, with ``diameter`` (m) and ``velocity`` (m/s) finite and > 0.
    """
    d = positive("diameter", diameter)
    u = positive("velocity", velocity)
    return (f"defaultFieldValues ( volVectorFieldValue U ({u:.12g} 0 0) );\n"
            f"regions\n(\n    boxToCell\n    {{\n"
            f"        box ({0.5 * d:.12g} 0 {-d:.12g}) ({3 * d:.12g} {d:.12g} {2 * d:.12g});\n"
            f"        fieldValues ( volVectorFieldValue U ({u:.12g} {0.5 * u:.12g} 0) );\n"
            f"    }}\n);\n")
