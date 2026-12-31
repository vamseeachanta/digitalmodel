"""Plane-stress CalculiX deck for the Gmsh quarter tensile coupon (#3874).

``write_coupon_deck`` takes the (nodes, quads) mesh that
``gmsh_meshing.tensile_coupon.mesh_quarter_coupon`` returns and writes a
CPS4 plane-stress deck with ``*PLASTIC`` and NLGEOM: symmetry on x = 0
(set XZERO, u_x = 0) and y = 0 (set YZERO, u_y = 0), and the grip end
x = x_max (set XEND) pulled by a prescribed u_x. A node lies on a plane
when it is within 1e-9 of the mesh extent of it. Reaction totals print
each increment for XZERO, so ``tensile_bar.read_force_history`` reads the
force. The test curve the coupon is checked against is not yet chosen.

Accepted inputs: nodes a finite real (n, 2) array; quads an (m, 4) array
of integers (NumPy integers accepted, booleans refused) indexing the
nodes 0-based, each quad counter-clockwise with positive area; every node
used by a quad; thickness, Young's modulus and end displacement finite
and positive; Poisson's ratio in [0, 0.5); increment in (0, 1]; plastic
rows as ``tensile_bar.write_strip_deck`` takes them.
"""

from __future__ import annotations

from pathlib import Path

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, positive
from digitalmodel.solvers.calculix.inp_writer import plastic_curve
from digitalmodel.solvers.calculix.tensile_bar import _rows


def _mesh(nodes, quads):
    if isinstance(nodes, (str, bytes)) or isinstance(quads, (str, bytes)):
        raise TypeError("nodes and quads must be arrays")
    if np.ma.isMaskedArray(nodes) or np.ma.isMaskedArray(quads):
        raise TypeError("masked arrays are not accepted")
    xy = finite_values("nodes", nodes)
    if xy.ndim != 2 or xy.shape[1] != 2 or len(xy) < 4:
        raise ValueError("nodes must be an (n, 2) array with n >= 4")
    cells = np.asarray(quads)
    if cells.dtype.kind not in "iu":
        raise TypeError("quads must hold integers")
    if cells.ndim != 2 or cells.shape[1] != 4 or len(cells) == 0:
        raise ValueError("quads must be a non-empty (m, 4) array")
    if cells.min() < 0 or cells.max() >= len(xy):
        raise ValueError("quads index a node that does not exist")
    if len(np.unique(cells)) != len(xy):
        raise ValueError("every node must belong to a quad")
    x, y = xy[cells, 0], xy[cells, 1]
    area = 0.5 * np.sum(x * np.roll(y, -1, axis=1) - np.roll(x, -1, axis=1) * y, axis=1)
    if np.any(area <= 0):
        raise ValueError("each quad must be counter-clockwise with positive area")
    return xy, cells.astype(np.int64)


def write_coupon_deck(path, nodes, quads, *, thickness, youngs_modulus,
                      poissons_ratio, plastic_rows, end_displacement,
                      increment=0.01) -> Path:
    """Write the deck; node i of ``nodes`` is id i + 1, quad k is element k + 1."""
    xy, cells = _mesh(nodes, quads)
    thickness = positive("thickness", thickness)
    modulus = positive("youngs_modulus", youngs_modulus)
    nu = in_range("poissons_ratio", poissons_ratio, 0.0, 0.5, high_inclusive=False)
    displacement = positive("end_displacement", end_displacement)
    step = in_range("increment", increment, 0.0, 1.0, low_inclusive=False)
    curve = plastic_curve(_rows(plastic_rows).tolist())

    tol = 1e-9 * float(np.ptp(xy, axis=0).max())
    x_end = float(xy[:, 0].max())
    sets = {"XZERO": np.abs(xy[:, 0]) <= tol, "XEND": np.abs(xy[:, 0] - x_end) <= tol,
            "YZERO": np.abs(xy[:, 1]) <= tol}
    for name, mask in sets.items():
        if not mask.any():
            raise ValueError(f"no node lies on the {name} plane")
    lines = ["*HEADING", f"Quarter tensile coupon {len(cells)} CPS4 (#3874)", "*NODE"]
    lines += [f"{i + 1}, {float(px)!r}, {float(py)!r}" for i, (px, py) in enumerate(xy)]
    lines.append("*ELEMENT, TYPE=CPS4, ELSET=EALL")
    lines += [f"{k + 1}, " + ", ".join(str(int(n) + 1) for n in quad)
              for k, quad in enumerate(cells)]
    for name, mask in sets.items():
        lines += [f"*NSET, NSET={name}", *(f"{i + 1}," for i in np.flatnonzero(mask))]
    lines += ["*MATERIAL, NAME=COUPON", "*ELASTIC", f"{modulus!r}, {nu!r}", "*PLASTIC",
              *(f"{s!r}, {e!r}" for s, e in curve),
              "*SOLID SECTION, ELSET=EALL, MATERIAL=COUPON", f"{thickness!r}",
              f"*STEP, NLGEOM, INC={int(10 / step) + 100}", "*STATIC",
              f"{step!r}, 1.0, {step / 100!r}, {step!r}",
              "*BOUNDARY", "XZERO, 1, 1, 0.0", "YZERO, 2, 2, 0.0",
              f"XEND, 1, 1, {displacement!r}",
              "*NODE PRINT, NSET=XZERO, TOTALS=ONLY", "RF", "*NODE FILE", "U",
              "*EL FILE", "S, E, PEEQ", "*END STEP", ""]
    path = Path(path)
    path.write_text("\n".join(lines), encoding="utf-8")
    return path
