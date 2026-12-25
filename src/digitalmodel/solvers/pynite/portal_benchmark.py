"""Portal frame benchmark solved by PyNite and CalculiX (#4180).

A fixed-base steel portal in the XY plane, N and m: columns 4 m, beam 6 m, one
square 0.2 m section, E = 210e9 Pa, nu = 0.3. Loads: 10 kN in +X at the left
knee and 20 kN in -Y at midspan. Both codes report DX and DY at the left knee
K1, midspan M and right knee K2.

PyNite (``solve_frame``) is Euler-Bernoulli. CalculiX models each member with
B32R beams, which it expands to C3D20R solids, so its answer includes shear
deformation and solid knee zones. A hand estimate of the beam shear part of
the midspan deflection is P L / (4 kappa G A) = 1.11e-5 m (kappa = 5/6), 0.79 %
of the PyNite value. ``TOLERANCE`` is the stated agreement for every quantity.
"""

from __future__ import annotations

import math
import re
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import in_range

COLUMN, SPAN, SIDE = 4.0, 6.0, 0.2  # m
YOUNG, POISSON = 210e9, 0.3  # Pa, dimensionless
SWAY_LOAD, MID_LOAD = 10e3, -20e3  # N, +X at K1 and +Y at M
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

    Each of K1, M and K2 needs exactly one one-row displacement table with
    finite values; anything else raises ValueError.
    """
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
        dx, dy = (float(v.replace("D", "E")) for v in fields[1:3])
        if not (math.isfinite(dx) and math.isfinite(dy)):
            raise ValueError(f"Non-finite displacement for {name}")
        out[name] = (dx, dy)
    return out


def relative_gaps(trial: dict, reference: dict) -> dict:
    """Return {(node, axis): (trial - reference) / |reference|} for DX and DY."""
    return {(k, axis): (trial[k][i] - reference[k][i]) / abs(reference[k][i])
            for k in REPORTED for i, axis in enumerate(("DX", "DY"))}
