"""Plane-stress CalculiX deck for the Gmsh quarter tensile coupon (#3874).

``write_coupon_deck`` takes the (nodes, quads) mesh that
``gmsh_meshing.tensile_coupon.mesh_quarter_coupon`` returns and writes a
CPS4 plane-stress deck with ``*PLASTIC`` and NLGEOM: symmetry on x = 0
(set XZERO, u_x = 0) and y = 0 (set YZERO, u_y = 0), and the grip end
x = x_max (set XEND) pulled by a prescribed u_x. A node lies on a plane
when it is within 1e-9 of the mesh extent of it. Reaction totals print
each increment for XZERO, so ``tensile_bar.read_force_history`` reads the
force. The test uses synthetic material data. A measured curve remains
to be chosen.

CalculiX reads real fields in 20 characters (nodes.f, plastics.f and
statics.f). Longer values use scientific notation with a complete exponent.
"""

from __future__ import annotations

from pathlib import Path

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, positive
from digitalmodel.solvers.calculix.inp_writer import _ccx_field, plastic_curve
from digitalmodel.solvers.calculix.tensile_bar import _rows


def _mesh(nodes, quads):
    """Accept at least four finite real (x, y) nodes and nonempty integer
    (m, 4) zero-based connectivity. Every node must be used and each quad
    must have positive counter-clockwise area. NumPy integers are valid.
    """
    if isinstance(nodes, (str, bytes)) or isinstance(quads, (str, bytes)):
        raise TypeError("nodes and quads must be arrays")
    if np.ma.isMaskedArray(nodes) or np.ma.isMaskedArray(quads):
        raise TypeError("masked arrays are not accepted")
    xy = finite_values("nodes", nodes)
    if xy.ndim != 2 or xy.shape[1] != 2 or len(xy) < 4:
        raise ValueError("nodes must be an (n, 2) array with n >= 4")
    # Check the original rows before NumPy can promote mixed booleans to IDs.
    finite_values("quads", quads)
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
    """Write a one-based deck to a filesystem path from a zero-based mesh.

    Supply finite real (n, 2) coordinates and integer (m, 4) quads as in
    ``_mesh``, with nodes on both symmetry planes. Use consistent length and
    stress units. Thickness, Young's modulus and displacement must be finite
    and positive, Poisson's ratio in [0, 0.5) and increment in (0, 1] with
    ``int(10 / increment) + 100`` fitting a signed 32-bit INC field.
    Supply one or more finite (true stress, plastic strain) pairs. Stress
    stays positive and nondecreasing. Strain starts at zero and increases
    strictly. Both conditions must survive rounding to CalculiX fields.
    """
    xy, cells = _mesh(nodes, quads)
    thickness = positive("thickness", thickness)
    modulus = positive("youngs_modulus", youngs_modulus)
    nu = in_range("poissons_ratio", poissons_ratio, 0.0, 0.5, high_inclusive=False)
    displacement = positive("end_displacement", end_displacement)
    step = in_range("increment", increment, 0.0, 1.0, low_inclusive=False)
    # steps.f reads INC as an integer (I10), unlike the real *STATIC fields.
    max_inc = int(in_range("increment count", 10 / step, 0, 2**31 - 100,
                           high_inclusive=False)) + 100
    curve = plastic_curve(_rows(plastic_rows).tolist())
    curve_fields = [(_ccx_field(s), _ccx_field(e)) for s, e in curve]
    plastic_curve(curve_fields)  # Rounding can collapse adjacent strains.

    tol = 1e-9 * float(np.ptp(xy, axis=0).max())
    x_end = float(xy[:, 0].max())
    sets = {"XZERO": np.abs(xy[:, 0]) <= tol, "XEND": np.abs(xy[:, 0] - x_end) <= tol,
            "YZERO": np.abs(xy[:, 1]) <= tol}
    for name, mask in sets.items():
        if not mask.any():
            raise ValueError(f"no node lies on the {name} plane")
    lines = ["*HEADING", f"Quarter tensile coupon {len(cells)} CPS4 (#3874)", "*NODE"]
    lines += [f"{i + 1}, {_ccx_field(px)}, {_ccx_field(py)}" for i, (px, py) in enumerate(xy)]
    lines.append("*ELEMENT, TYPE=CPS4, ELSET=EALL")
    lines += [f"{k + 1}, " + ", ".join(str(int(n) + 1) for n in quad)
              for k, quad in enumerate(cells)]
    for name, mask in sets.items():
        lines += [f"*NSET, NSET={name}", *(f"{i + 1}," for i in np.flatnonzero(mask))]
    step_field = _ccx_field(step)
    lines += ["*MATERIAL, NAME=COUPON", "*ELASTIC", f"{_ccx_field(modulus)}, {_ccx_field(nu)}",
              "*PLASTIC", *(f"{s}, {e}" for s, e in curve_fields),
              "*SOLID SECTION, ELSET=EALL, MATERIAL=COUPON", _ccx_field(thickness),
              f"*STEP, NLGEOM, INC={max_inc}", "*STATIC",
              f"{step_field}, 1.0, {_ccx_field(step / 100)}, {step_field}",
              "*BOUNDARY", "XZERO, 1, 1, 0.0", "YZERO, 2, 2, 0.0",
              f"XEND, 1, 1, {_ccx_field(displacement)}",
              "*NODE PRINT, NSET=XZERO, TOTALS=ONLY", "RF", "*NODE FILE", "U",
              "*EL FILE", "S, E, PEEQ", "*END STEP", ""]
    path = Path(path)
    path.write_text("\n".join(lines), encoding="utf-8")
    return path
