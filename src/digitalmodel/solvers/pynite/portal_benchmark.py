"""Portal frame benchmark solved by PyNite and CalculiX (#4180).

A fixed-base steel portal in the XY plane, N and m: columns 4 m, beam 6 m, one
square 0.2 m section, E = 210e9 Pa, nu = 0.3. Loads: 10 kN in +X at the left
knee and 20 kN in -Y at midspan. Both codes report DX and DY at the left knee
K1, midspan M and right knee K2.

PyNite (``solve_frame``) is Euler-Bernoulli. CalculiX models each member with
B32R beams, which it expands to C3D20R solids joined by a rigid knot at each
knee, so its answer includes shear deformation and the knots. A hand estimate of
the beam shear part of the midspan deflection is P L / (4 kappa G A) = 1.11e-5 m
(kappa = 5/6), 0.79 % of the PyNite value. ``TOLERANCE`` is the stated agreement for every quantity.

Frame3DD 20140514+ is the third reference, one element per member. With
shear deformation off it is Euler-Bernoulli and matches PyNite to its 1e-9 m
print step; with shear on (Asy = Asz = 5/6 A) it is within ``TOLERANCE`` of
CalculiX, the largest gap 0.72 % (DX at K2).
"""

from __future__ import annotations

import re
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import finite, in_range

COLUMN, SPAN, SIDE = 4.0, 6.0, 0.2  # m
YOUNG, POISSON = 210e9, 0.3  # Pa, dimensionless
SWAY_LOAD, MID_LOAD = 10e3, -20e3  # N, X direction at K1 and Y direction at M (so -Y)
KEY_NODES = {"B1": (0.0, 0.0), "K1": (0.0, COLUMN), "M": (SPAN / 2, COLUMN),
             "K2": (SPAN, COLUMN), "B2": (SPAN, 0.0)}
REPORTED = ("K1", "M", "K2")
TOLERANCE = 0.01  # relative, each reported DX and DY
ELEMENTS_PER_MEMBER = 64  # CalculiX B32R per member (4 members, K1-M-K2 split)
MAX_PER_MEMBER = 1024  # bounds the deck size (8193 nodes)
# CalculiX 2.21, ELEMENTS_PER_MEMBER B32R per member, node print U (m).
CALCULIX_2_21 = {
    "K1": (1.525794e-03, -3.491949e-06),
    "M": (1.522503e-03, -1.418128e-03),
    "K2": (1.519210e-03, -6.031177e-06),
}
# One printed field: a Fortran F or E/D number in ASCII. Python float() also reads
# "1_0", "nan", "inf" and non-ASCII digits, so each field is matched first.
_FIELD = re.compile(r"[+-]?(?:\d+\.?\d*|\.\d+)(?:[EeDd][+-]?\d+)?\Z", re.ASCII)


def solve_pynite() -> dict:
    """Return {node: (DX, DY)} for K1, M and K2 from the PyNite frame chain."""
    from .frame_chain import solve_frame

    names = list(KEY_NODES)
    result = solve_frame(
        {k: (x, y, 0.0) for k, (x, y) in KEY_NODES.items()},
        {f"E{i}": (a, b) for i, (a, b) in enumerate(zip(names, names[1:]))},
        {"B1": (True,) * 6, "B2": (True,) * 6},
        [("K1", "FX", SWAY_LOAD), ("M", "FY", MID_LOAD)],
        E=YOUNG, G=YOUNG / (2 * (1 + POISSON)), A=SIDE**2,
        Iy=SIDE**4 / 12, Iz=SIDE**4 / 12,
        J=0.1406 * SIDE**4,  # square torsion constant; in-plane results do not use it
    )
    disp = result["displacements"]
    return {k: (disp[k]["DX"], disp[k]["DY"]) for k in REPORTED}


def write_calculix(directory, per_member=ELEMENTS_PER_MEMBER) -> Path:
    """Write ``portal.inp`` with ``per_member`` B32R elements per member.

    ``per_member`` is a whole number from 1 to ``MAX_PER_MEMBER`` (NumPy integers
    accepted); bools, NaN, fractions, text and larger counts are refused.
    """
    count = in_range("per_member", per_member, 1, MAX_PER_MEMBER)
    if count != int(count):
        raise ValueError(f"per_member must be a whole number, got {per_member!r}")
    from digitalmodel.solvers.calculix.inp_writer import INPWriter

    count = int(count)
    corners = np.array(list(KEY_NODES.values()))
    steps = np.arange(1, 2 * count + 1) / (2 * count)
    points = [corners[:1]] + [a + np.outer(steps, b - a) for a, b in zip(corners, corners[1:])]
    nodes = np.c_[np.vstack(points), np.zeros(8 * count + 1)]
    rows = np.array([[2 * i, 2 * i + 1, 2 * i + 2] for i in range(4 * count)])
    writer = INPWriter(nodes, {"Line 3": {"connectivity": rows}}, quadratic_beam_type="B32R")
    writer.add_material("MAT", YOUNG, POISSON)
    writer.add_beam_section("EBEAM_B32R", "MAT", "RECT", (SIDE, SIDE), direction=(0.0, 0.0, 1.0))
    for i, name in enumerate(KEY_NODES):
        writer.add_node_set(name, [2 * count * i])
    writer.add_node_set("BASES", [0, 8 * count])
    for dof in range(1, 7):
        writer.add_boundary_condition("BASES", dof, 0.0)
    writer.add_load("K1", "cload", SWAY_LOAD, direction=(1, 0, 0))
    writer.add_load("M", "cload", MID_LOAD, direction=(0, 1, 0))
    writer.add_step()
    path = writer.write(Path(directory) / "portal.inp")
    prints = "".join(f"*NODE PRINT, NSET={k}\nU\n" for k in REPORTED)
    text = path.read_text(encoding="utf-8").replace("*END STEP", prints + "*END STEP")
    path.write_text(text, encoding="utf-8", newline="\n")
    return path


def read_calculix(dat_text: str) -> dict:
    """Return {node: (DX, DY)} from the CalculiX ``.dat`` node prints.

    Accepted input: a str in which each of K1, M and K2 has exactly one
    one-row displacement table, the row a node number and three finite
    numbers (vx, vy, vz) in Fortran F or E/D form. Anything else, including a
    non-str input and NaN or inf in any of the three values, raises ValueError.
    """
    if not isinstance(dat_text, str):
        raise ValueError(f"dat_text must be text, got {type(dat_text).__name__}")
    out = {}
    for name in REPORTED:
        heads = list(re.finditer(rf"^ *displacements \(vx,vy,vz\) for set {name} and time[^\n]*\n",
                                 dat_text, re.MULTILINE | re.IGNORECASE))
        if len(heads) != 1:
            raise ValueError(f"Expected one displacement table for {name}, found {len(heads)}")
        block = dat_text[heads[0].end():].lstrip("\r\n")
        lines = re.split(r"\n[ \t\r]*\n", block, maxsplit=1)[0].strip().splitlines()
        fields = lines[0].split() if len(lines) == 1 else []
        if len(fields) != 4:
            raise ValueError(f"Expected one row of node and three values for {name}")
        if not fields[0].isascii() or not fields[0].isdigit():
            raise ValueError(f"Expected a node number for {name}, got {fields[0]!r}")
        if not all(_FIELD.match(v) for v in fields[1:]):
            raise ValueError(f"Expected three printed numbers for {name}, got {fields[1:]}")
        values = [finite(f"{name} {axis}", float(v.upper().replace("D", "E")))
                  for axis, v in zip(("vx", "vy", "vz"), fields[1:])]
        out[name] = (values[0], values[1])
    return out


def relative_gaps(trial: dict, reference: dict) -> dict:
    """Return {(node, axis): (trial - reference) / |reference|} for DX and DY."""
    return {(k, axis): (trial[k][i] - reference[k][i]) / abs(reference[k][i])
            for k in REPORTED for i, axis in enumerate(("DX", "DY"))}


# Frame3DD 20140514+ (frame3dd.sf.net), built from its source release. The deck is
# in N and mm because the .out table prints displacements to six decimals.
DEFORMATIONS = {"bending": 0, "shear": 1}  # Frame3DD shear-deformation flag
SHEAR_FACTOR = 5 / 6  # rectangle, for Asy and Asz
FRAME3DD_NODES = {name: i + 1 for i, name in enumerate(KEY_NODES)}
# Frame3DD 20140514+, aarch64 gcc -fsigned-char build, node table U (mm) in m.
FRAME3DD_20140514 = {
    "bending": {"K1": (1.527776e-03, -3.492e-06), "M": (1.524487e-03, -1.4124e-03),
                "K2": (1.521197e-03, -6.031e-06)},
    "shear": {"K1": (1.536782e-03, -3.493e-06), "M": (1.533498e-03, -1.426171e-03),
              "K2": (1.530213e-03, -6.03e-06)},
}


def write_frame3dd(directory, deformation="bending") -> Path:
    """Write ``portal.3dd``, one Frame3DD element per member and N, mm units.

    ``deformation`` is "bending" (Euler-Bernoulli, as PyNite) or "shear"
    (adds shear deformation on Asy = Asz = 5/6 A); anything else is refused.
    """
    if not isinstance(deformation, str) or deformation not in DEFORMATIONS:
        raise ValueError(f"deformation must be one of {sorted(DEFORMATIONS)}, got {deformation!r}")
    mm = 1e3
    side, young = SIDE * mm, YOUNG / mm**2  # mm, N/mm2
    area = side**2
    inertia = side**4 / 12
    names = list(KEY_NODES)
    lines = ["Portal frame benchmark (#4180), N and mm", str(len(names))]
    lines += [f"{i} {x * mm:g} {y * mm:g} 0 0" for i, (x, y) in enumerate(KEY_NODES.values(), 1)]
    lines += ["2", *(f"{FRAME3DD_NODES[k]} 1 1 1 1 1 1" for k in ("B1", "B2")), str(len(names) - 1)]
    lines += [f"{i} {i} {i + 1} {area:g} {SHEAR_FACTOR * area:.12g} {SHEAR_FACTOR * area:.12g} "
              f"{0.1406 * side**4:g} {inertia:.12g} {inertia:.12g} {young:g} "
              f"{young / (2 * (1 + POISSON)):.12g} 0 7.85e-9" for i in range(1, len(names))]
    lines += [str(DEFORMATIONS[deformation]), "0", "1.0", "1.0", "-1.0", "1", "0 0 0", "2",
              f"  {FRAME3DD_NODES['K1']} {SWAY_LOAD} 0 0 0 0 0",
              f"  {FRAME3DD_NODES['M']} 0 {MID_LOAD} 0 0 0 0",
              "0", "0", "0", "0", "0", "0"]
    path = Path(directory) / "portal.3dd"
    path.write_text("\n".join(lines) + "\n", encoding="utf-8", newline="\n")
    return path


def read_frame3dd(out_text: str) -> dict:
    """Return {node: (DX, DY)} in m from a one-load-case Frame3DD ``.out`` file.

    Accepted input: a str with exactly one displacement table holding exactly
    one row for each of K1, M and K2, the row a node number and six finite
    numbers (three displacements, three rotations). Anything else, including
    NaN or inf in any of the six values, raises ValueError.
    """
    if not isinstance(out_text, str):
        raise ValueError(f"out_text must be text, got {type(out_text).__name__}")
    tables = out_text.split("N O D E   D I S P L A C E M E N T S")
    if len(tables) != 2:
        raise ValueError(f"Expected one node displacement table, found {len(tables) - 1}")
    body = tables[1].split("F R A M E   E L E M E N T", 1)[0].splitlines()[2:]
    rows = [r.split() for r in body if r.strip()]
    out = {}
    for name in REPORTED:
        found = [r for r in rows if r[0] == str(FRAME3DD_NODES[name])]
        if len(found) != 1 or len(found[0]) != 7:
            raise ValueError(f"Expected one row of node and six values for {name}")
        axes = ("DX", "DY", "DZ", "RX", "RY", "RZ")
        if not all(_FIELD.match(v) for v in found[0][1:]):
            raise ValueError(f"Expected six printed numbers for {name}, got {found[0][1:]}")
        values = [finite(f"{name} {axis}", float(v.upper().replace("D", "E")))
                  for axis, v in zip(axes, found[0][1:])]
        out[name] = (values[0] / 1e3, values[1] / 1e3)
    return out
