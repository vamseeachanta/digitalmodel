"""Displacement-controlled prismatic bar with ``*PLASTIC`` and NLGEOM (#3874).

The first CalculiX step toward the tensile-coupon verification: a bar of
C3D8 bricks along x, one brick through width and thickness, with symmetry
planes at x = 0, y = 0 and z = 0 and the end x = L pulled by a prescribed
displacement. The bar deforms homogeneously, so the force peaks at the
Considere point of the flow curve and does not neck. An optional width
imperfection w (1 - a cos(pi x / 2L)) narrows the section at x = 0, the
coupon mid-length, by the fraction a; past the peak the strain localizes
there. ``element_strains`` reads that localization from the final
displacements. A gauge-section coupon meshed in gmsh_meshing is not modelled.

Accepted inputs: length, width, thickness, Young's modulus and end
displacement finite and positive; Poisson's ratio and imperfection in
[0, 0.5); plastic rows
finite pairs of (true stress, plastic strain) as ``add_plasticity`` takes
them; elements along a positive integer (NumPy integers accepted).
"""

from __future__ import annotations

import re
from numbers import Integral
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, positive
from digitalmodel.solvers.calculix.inp_writer import INPWriter

_TOTAL = re.compile(
    r"total force \(fx,fy,fz\) for set (\S+) and time\s+(\S+)\s*\n\s*\n?"
    r"\s*(\S+)\s+\S+\s+\S+")


def write_bar_deck(path, *, length, width, thickness, youngs_modulus,
                   poissons_ratio, plastic_rows, end_displacement,
                   elements_along=4, increment=0.01, imperfection=0.0) -> Path:
    """Write the bar deck; reactions print each increment for set XZERO."""
    length = positive("length", length)
    width = positive("width", width)
    thickness = positive("thickness", thickness)
    modulus = positive("youngs_modulus", youngs_modulus)
    nu = in_range("poissons_ratio", poissons_ratio, 0.0, 0.5, high_inclusive=False)
    displacement = positive("end_displacement", end_displacement)
    step = in_range("increment", increment, 0.0, 1.0, low_inclusive=False)
    reduction = in_range("imperfection", imperfection, 0.0, 0.5, high_inclusive=False)
    if isinstance(plastic_rows, (str, bytes)):
        raise TypeError("plastic_rows must be (true stress, plastic strain) pairs")
    rows = finite_values("plastic_rows", plastic_rows)
    if rows.ndim != 2 or rows.shape[1] != 2:
        raise ValueError("plastic_rows must be (true stress, plastic strain) pairs")
    count = _count(elements_along)

    xs = np.linspace(0.0, length, count + 1)
    # Node (i, j, k): x index i, y index j in {0, 1}, z index k in {0, 1}.
    nodes = np.array([(x, y, z) for x in xs
                      for y in (0.0, width * (1.0 - reduction * np.cos(np.pi * x / (2 * length))))
                      for z in (0.0, thickness)])
    ids = np.arange(len(nodes)).reshape(count + 1, 2, 2)
    cells = np.array([[ids[i, 0, 0], ids[i + 1, 0, 0], ids[i + 1, 1, 0], ids[i, 1, 0],
                       ids[i, 0, 1], ids[i + 1, 0, 1], ids[i + 1, 1, 1], ids[i, 1, 1]]
                      for i in range(count)])
    writer = INPWriter(nodes, {"Hexahedron 8": {"connectivity": cells}})
    writer.add_material("BAR", modulus, nu)
    writer.add_plasticity("BAR", rows.tolist())
    writer.add_node_set("XZERO", ids[0].ravel().tolist())
    writer.add_node_set("XEND", ids[-1].ravel().tolist())
    writer.add_node_set("YZERO", ids[:, 0].ravel().tolist())
    writer.add_node_set("ZZERO", ids[:, :, 0].ravel().tolist())
    writer.add_step(nlgeom=True, increments=(step, 1.0, step / 100, step),
                    max_increments=int(10 / step) + 100, dat_force_sets=("XZERO",))
    writer.add_boundary_condition("XZERO", 1)
    writer.add_boundary_condition("YZERO", 2)
    writer.add_boundary_condition("ZZERO", 3)
    writer.add_boundary_condition("XEND", 1, displacement)
    return writer.write(Path(path))


def read_force_history(dat_path, set_name: str = "XZERO") -> list[tuple[float, float]]:
    """Return (step time, tensile force) for each printed increment of the set.

    The force is minus the x reaction on the fixed end, so tension is positive.
    """
    text = Path(dat_path).read_text(encoding="utf-8")
    history = [(float(time), -float(fx)) for name, time, fx in _TOTAL.findall(text)
               if name.upper() == set_name.upper()]
    if not history:
        raise ValueError(f"No reaction totals for set {set_name} in {dat_path}")
    return history


def _count(elements_along) -> int:
    if isinstance(elements_along, (bool, np.bool_)) or not isinstance(elements_along, Integral):
        raise TypeError("elements_along must be an integer")
    count = int(elements_along)
    if count < 1:
        raise ValueError("elements_along must be at least 1")
    return count


def element_strains(displacements, *, length, elements_along):
    """Return (original element centres, engineering axial strains) along x.

    ``displacements`` maps 1-based node ids to dicts with ``dx``, as
    ``CalculiXResultParser.parse_frd_file()["displacements"]`` gives them.
    The edge y = 0, z = 0 carries node ids 4 i + 1 in the deck written above.
    The neck is the element with the largest strain.
    """
    length = positive("length", length)
    count = _count(elements_along)
    try:
        dx = [displacements[4 * i + 1]["dx"] for i in range(count + 1)]
    except KeyError as exc:
        raise KeyError(f"displacement missing for node {exc}") from exc
    dx = finite_values("displacement dx", dx)
    xs = np.linspace(0.0, length, count + 1)
    return (xs[:-1] + xs[1:]) / 2, np.diff(dx) / np.diff(xs)
