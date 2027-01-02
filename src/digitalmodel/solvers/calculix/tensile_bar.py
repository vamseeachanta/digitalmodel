"""Displacement-controlled prismatic bar with ``*PLASTIC`` and NLGEOM (#3874).

The first CalculiX step toward the tensile-coupon verification: a bar of
C3D8 bricks along x, by default one brick through width and thickness
(``elements_across`` and ``elements_through`` refine the section), with symmetry
planes at x = 0, y = 0 and z = 0 and the end x = L pulled by a prescribed
displacement. The bar deforms homogeneously, so the force peaks at the
Considere point of the flow curve and does not neck. An optional width
imperfection w (1 - a cos(pi x / 2L)) narrows the section at x = 0, the
coupon mid-length, by the fraction a; past the peak the strain localizes
there. ``element_strains`` reads that localization from the final
displacements. ``write_strip_deck`` writes the same quarter bar as a 2D
plane-stress strip of CPS4 elements with several elements across the half
width, so the neck can narrow within the section; the refined solid and
the strip give the 3D and the 2D plane-stress answer for the same bar.
``width`` is the modelled half width for ``write_bar_deck`` but the full
width for ``write_strip_deck``, so the same inputs give the strip half the
brick's section.
The gauge-section coupon outline is meshed by
``gmsh_meshing.tensile_coupon`` and its deck written by ``coupon_deck``.

Accepted inputs: length, width, thickness, Young's modulus and end
displacement finite and positive; Poisson's ratio and imperfection in
[0, 0.5); plastic rows
finite pairs of (true stress, plastic strain) that ``inp_writer.plastic_curve``
accepts, as ``add_plasticity`` does (non-empty, first strain zero, stress
above zero, strain rising, stress not falling); elements along, across and through positive integers (NumPy
integers accepted).
"""

from __future__ import annotations

import re
from numbers import Integral
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, positive
from digitalmodel.solvers.calculix.inp_writer import INPWriter, plastic_curve

_TOTAL = re.compile(
    r"total force \(fx,fy,fz\) for set (\S+) and time\s+(\S+)\s*\n\s*\n?"
    r"\s*(\S+)\s+\S+\s+\S+")


def write_bar_deck(path, *, length, width, thickness, youngs_modulus,
                   poissons_ratio, plastic_rows, end_displacement,
                   elements_along=4, increment=0.01, imperfection=0.0,
                   elements_across=1, elements_through=1) -> Path:
    """Write the bar deck; reactions print each increment for set XZERO.

    Node (i, j, k), x index i, y index j and z index k, has id
    i (ny + 1)(nz + 1) + j (nz + 1) + k + 1 with ny ``elements_across`` and
    nz ``elements_through``, so ``element_strains(...,
    nodes_per_section=(ny + 1) * (nz + 1))`` reads the edge y = 0, z = 0.
    """
    length = positive("length", length)
    width = positive("width", width)
    thickness = positive("thickness", thickness)
    modulus = positive("youngs_modulus", youngs_modulus)
    nu = in_range("poissons_ratio", poissons_ratio, 0.0, 0.5, high_inclusive=False)
    displacement = positive("end_displacement", end_displacement)
    step = in_range("increment", increment, 0.0, 1.0, low_inclusive=False)
    reduction = in_range("imperfection", imperfection, 0.0, 0.5, high_inclusive=False)
    rows = _rows(plastic_rows)
    count = _count(elements_along)
    ny = _count(elements_across, "elements_across")
    nz = _count(elements_through, "elements_through")

    xs = np.linspace(0.0, length, count + 1)
    nodes = np.array([(x, y, z) for x in xs
                      for y in np.linspace(0.0, width * (1.0 - reduction * np.cos(
                          np.pi * x / (2 * length))), ny + 1)
                      for z in np.linspace(0.0, thickness, nz + 1)])
    ids = np.arange(len(nodes)).reshape(count + 1, ny + 1, nz + 1)
    cells = np.array([[ids[i, j, k], ids[i + 1, j, k], ids[i + 1, j + 1, k], ids[i, j + 1, k],
                       ids[i, j, k + 1], ids[i + 1, j, k + 1], ids[i + 1, j + 1, k + 1],
                       ids[i, j + 1, k + 1]]
                      for i in range(count) for j in range(ny) for k in range(nz)])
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


def write_strip_deck(path, *, length, width, thickness, youngs_modulus,
                     poissons_ratio, plastic_rows, end_displacement,
                     elements_along=20, elements_across=4, increment=0.01,
                     imperfection=0.0) -> Path:
    """Write the quarter bar as a plane-stress CPS4 strip; ``width`` is the full width.

    The strip spans x in [0, L] and y in [0, w/2 (1 - a cos(pi x / 2L))]
    with symmetry on x = 0 and y = 0 and thickness t in the section. Node
    (i, j), x index i and y index j, has id i (elements_across + 1) + j + 1,
    so ``element_strains(..., nodes_per_section=elements_across + 1)`` reads
    the strains along y = 0. Inputs are checked as in ``write_bar_deck``.
    """
    length = positive("length", length)
    half = positive("width", width) / 2
    thickness = positive("thickness", thickness)
    modulus = positive("youngs_modulus", youngs_modulus)
    nu = in_range("poissons_ratio", poissons_ratio, 0.0, 0.5, high_inclusive=False)
    displacement = positive("end_displacement", end_displacement)
    step = in_range("increment", increment, 0.0, 1.0, low_inclusive=False)
    reduction = in_range("imperfection", imperfection, 0.0, 0.5, high_inclusive=False)
    curve = plastic_curve(_rows(plastic_rows).tolist())
    nx = _count(elements_along)
    ny = _count(elements_across, "elements_across")

    node = lambda i, j: i * (ny + 1) + j + 1  # noqa: E731
    lines = ["*HEADING", f"Plane-stress strip {nx}x{ny} CPS4 (#3874)", "*NODE"]
    for i, x in enumerate(np.linspace(0.0, length, nx + 1)):
        top = half * (1.0 - reduction * np.cos(np.pi * x / (2 * length)))
        lines += [f"{node(i, j)}, {x!r}, {float(y)!r}"
                  for j, y in enumerate(np.linspace(0.0, top, ny + 1))]
    lines.append("*ELEMENT, TYPE=CPS4, ELSET=EALL")
    lines += [f"{i * ny + j + 1}, {node(i, j)}, {node(i + 1, j)}, "
              f"{node(i + 1, j + 1)}, {node(i, j + 1)}"
              for i in range(nx) for j in range(ny)]
    for name, ids in (("XZERO", [node(0, j) for j in range(ny + 1)]),
                      ("XEND", [node(nx, j) for j in range(ny + 1)]),
                      ("YZERO", [node(i, 0) for i in range(nx + 1)])):
        lines += [f"*NSET, NSET={name}", *(f"{n}," for n in ids)]
    lines += ["*MATERIAL, NAME=BAR", "*ELASTIC", f"{modulus!r}, {nu!r}", "*PLASTIC",
              *(f"{s!r}, {e!r}" for s, e in curve),
              "*SOLID SECTION, ELSET=EALL, MATERIAL=BAR", f"{thickness!r}",
              f"*STEP, NLGEOM, INC={int(10 / step) + 100}", "*STATIC",
              f"{step!r}, 1.0, {step / 100!r}, {step!r}",
              "*BOUNDARY", "XZERO, 1, 1, 0.0", "YZERO, 2, 2, 0.0",
              f"XEND, 1, 1, {displacement!r}",
              "*NODE PRINT, NSET=XZERO, TOTALS=ONLY", "RF", "*NODE FILE", "U",
              "*EL FILE", "S, E, PEEQ", "*END STEP", ""]
    path = Path(path)
    path.write_text("\n".join(lines), encoding="utf-8")
    return path


def _rows(plastic_rows):
    if isinstance(plastic_rows, (str, bytes)):
        raise TypeError("plastic_rows must be (true stress, plastic strain) pairs")
    rows = finite_values("plastic_rows", plastic_rows)
    if rows.ndim != 2 or rows.shape[1] != 2:
        raise ValueError("plastic_rows must be (true stress, plastic strain) pairs")
    return rows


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


def _count(value, name="elements_along") -> int:
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Integral):
        raise TypeError(f"{name} must be an integer")
    count = int(value)
    if count < 1:
        raise ValueError(f"{name} must be at least 1")
    return count


def element_strains(displacements, *, length, elements_along, nodes_per_section=4):
    """Return (original element centres, engineering axial strains) along x.

    ``displacements`` maps 1-based node ids to dicts with ``dx``, as
    ``CalculiXResultParser.parse_frd_file()["displacements"]`` gives them.
    The edge y = 0, z = 0 carries node ids n i + 1, with n
    ``nodes_per_section``: 4 for the one-brick ``write_bar_deck``,
    (elements_across + 1)(elements_through + 1) when refined, elements_across + 1 for
    ``write_strip_deck``. The neck is the element with the largest strain.
    """
    length = positive("length", length)
    count = _count(elements_along)
    stride = _count(nodes_per_section, "nodes_per_section")
    try:
        dx = [displacements[stride * i + 1]["dx"] for i in range(count + 1)]
    except KeyError as exc:
        raise KeyError(f"displacement missing for node {exc}") from exc
    dx = finite_values("displacement dx", dx)
    xs = np.linspace(0.0, length, count + 1)
    return (xs[:-1] + xs[1:]) / 2, np.diff(dx) / np.diff(xs)
