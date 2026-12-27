"""CalculiX deck for in-plane bending of a 90 degree elbow (#6444).

Takes an :class:`~digitalmodel.fea.mesh_machine.components.elbow.ElbowMesh`
(S8R mid-surface shell) and writes a two-step nonlinear (NLGEOM) deck:

1. Internal pressure on the wall, outward along the element normal (shell
   ``P``, CalculiX 2.22 section 7.43), with an optional closed-end thrust
   p * pi * (r - t/2)**2 on the free end. That thrust is a fixed global
   force along the end's initial axis, so it does not follow the end as it
   rotates (state this when the end rotation is large). Skipped at p = 0.
2. End rotation about z, applied in ``increments`` equal steps of time.

The start ring is held in all three translations. The free end ring turns
rigidly about z by ``end_rotation`` (radians; positive turns the end axis
from -x towards -y and closes the bend) while its centre moves freely: each
ring node is tied by a linear ``*EQUATION`` to a free centre
node plus a gauge node that carries the rigid-rotation offset through a
tabular ``*AMPLITUDE``. ``*RIGID BODY`` is not used, because CalculiX 2.24
warns that shell nodes in a rigid MPC "may work or not", and such a run of
this deck failed to converge. The deck prints the gauge displacements and the
forces RF at the end-ring nodes; :func:`moment_rotation` reads them back.
The gauge RF is not used: CalculiX 2.21 prints it as zero, because a gauge
node has no element and the tie force is not passed to it.

Accepted input: an ElbowMesh; thickness and modulus finite and positive, thickness
below the mesh pipe radius; Poisson ratio in [0, 0.5); pressure finite and
non-negative; end rotation finite and non-zero; increments a plain or NumPy
integer of at least 1 (not a boolean); plastic rows (true stress, plastic
strain) finite, stress positive, plastic strain starting at 0 and
increasing. Units are the caller's, consistent (for example N, mm, MPa).
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import (
    finite,
    finite_values,
    in_range,
    non_negative,
    positive,
)
from digitalmodel.fea.mesh_machine.components.elbow import ElbowMesh, _count

from .plasticity import PlasticTable


def _plastic_rows(rows) -> np.ndarray:
    table = rows.rows if isinstance(rows, PlasticTable) else rows
    values = finite_values("plastic_rows", table)
    if values.ndim != 2 or values.shape[1] != 2 or len(values) < 1:
        raise ValueError("plastic_rows must be rows of (true stress, plastic strain)")
    if (values[:, 0] <= 0).any():
        raise ValueError("plastic_rows stress must be positive")
    if values[0, 1] != 0 or (np.diff(values[:, 1]) <= 0).any():
        raise ValueError("plastic_rows strain must start at 0 and increase")
    return values


def elbow_bending_deck(
    mesh: ElbowMesh,
    *,
    thickness: float,
    youngs_modulus: float,
    poisson_ratio: float,
    end_rotation: float,
    pressure: float = 0.0,
    closed_ends: bool = True,
    plastic_rows=None,
    increments: int = 50,
) -> str:
    """Return the deck text; nodes are mesh index + 1, then the centre and gauges."""
    if not isinstance(mesh, ElbowMesh):
        raise TypeError("mesh must be an ElbowMesh")
    if not isinstance(closed_ends, (bool, np.bool_)):
        raise TypeError("closed_ends must be a boolean")
    t = positive("thickness", thickness)
    e = positive("youngs_modulus", youngs_modulus)
    nu = in_range("poisson_ratio", poisson_ratio, 0.0, 0.5, high_inclusive=False)
    p = non_negative("pressure", pressure)
    turn = finite("end_rotation", end_rotation)
    if turn == 0:
        raise ValueError("end_rotation must be non-zero")
    steps = _count("increments", increments, 1)
    rows = None if plastic_rows is None else _plastic_rows(plastic_rows)
    start, end = mesh.nodes[mesh.start_ring], mesh.nodes[mesh.end_ring]
    radius = float(np.linalg.norm(start[0] - start.mean(axis=0)))
    if t >= radius * (1 - 1e-9):  # the ring mean carries rounding
        raise ValueError("thickness must be below the pipe radius")

    count = len(mesh.nodes)
    centre = count + 1
    ring = mesh.nodes[mesh.end_ring]
    offsets = ring - end.mean(axis=0)
    dummies = range(count + 2, count + 2 + len(ring))
    out = [
        "*HEADING\n90 degree elbow, in-plane bending (#6444)",
        "*NODE,NSET=NALL",
    ]
    out += [f"{i},{x:.12g},{y:.12g},{z:.12g}" for i, (x, y, z) in enumerate(mesh.nodes, 1)]
    out.append("{},{:.12g},{:.12g},{:.12g}".format(centre, *end.mean(axis=0)))
    out += ["{},{:.12g},{:.12g},{:.12g}".format(d, *xyz) for d, xyz in zip(dummies, ring)]
    out.append("*ELEMENT,TYPE=S8R,ELSET=EALL")
    out += [f"{k}," + ",".join(str(n + 1) for n in el) for k, el in enumerate(mesh.elements, 1)]
    out.append("*NSET,NSET=START")
    out += [str(n + 1) for n in mesh.start_ring]
    out.append("*NSET,NSET=ENDRING")
    out += [str(n + 1) for n in mesh.end_ring]
    out.append("*NSET,NSET=GAUGE")
    out += [str(d) for d in dummies]
    # Ring node = free centre + prescribed rigid-rotation offset (dummy node).
    out.append("*EQUATION")
    for n, d in zip(mesh.end_ring, dummies):
        out += [f"3\n{n + 1},{k},1.,{centre},{k},-1.,{d},{k},-1." for k in (1, 2, 3)]
    times = np.linspace(0.0, 1.0, steps + 1)
    angle = turn * times
    for d, (a, b, _) in zip(dummies, offsets):
        for k, path in ((1, a * (np.cos(angle) - 1) - b * np.sin(angle)),
                        (2, a * np.sin(angle) + b * (np.cos(angle) - 1))):
            out.append(f"*AMPLITUDE,NAME=A{d}_{k}")
            out += [f"{s:.12g},{v:.12g}" for s, v in zip(times, path)]
    out.append(f"*MATERIAL,NAME=STEEL\n*ELASTIC\n{e:.12g},{nu:.12g}")
    if rows is not None:
        out.append("*PLASTIC")
        out += [f"{s:.12g},{q:.12g}" for s, q in rows]
    out += [
        f"*SHELL SECTION,ELSET=EALL,MATERIAL=STEEL\n{t:.12g}",
        "*BOUNDARY\nSTART,1,3\nGAUGE,1,3",
    ]
    if p > 0:
        out += ["*STEP,NLGEOM,INC=1000", "*STATIC\n0.25,1.0,1e-05,0.25",
                f"*DLOAD\nEALL,P,{p:.12g}"]
        if closed_ends:
            # The free end's axis points along -x (elbow mesh convention).
            thrust = p * math.pi * (radius - t / 2) ** 2
            out.append(f"*CLOAD\n{centre},1,{-thrust:.12g}")
        out.append("*END STEP")
    step = 1.0 / steps
    out += [f"*STEP,NLGEOM,INC={max(1000, 2 * steps)}",
            f"*STATIC\n{step:.12g},1.0,{step * 1e-4:.12g},{step:.12g}"]
    for d in dummies:
        out += [f"*BOUNDARY,AMPLITUDE=A{d}_{k}\n{d},{k},{k},1." for k in (1, 2)]
    out += [
        "*NODE PRINT,NSET=GAUGE\nU",
        "*NODE PRINT,NSET=ENDRING\nRF",
        "*NODE FILE\nU",
        "*EL FILE\nS" + (",PEEQ" if rows is not None else ""),
        "*END STEP",
    ]
    return "\n".join(out) + "\n"


def _blocks(lines: list[str], kind: str, name: str) -> list[tuple[float, np.ndarray]]:
    """Return each printed time and its table of node, x, y, z rows."""
    tables = []
    for k, line in enumerate(lines):
        words = line.split()
        if not words or words[0] != kind or "set" not in words:
            continue
        at = words.index("set")
        if words[at + 1 : at + 2] != [name]:
            continue
        if words[-2] != "time":
            raise ValueError("Missing time in printed table")
        time = float(words[-1].replace("D", "E"))
        if not math.isfinite(time) or (tables and time <= tables[-1][0]):
            raise ValueError("Printed times must be finite and increasing")
        rows = []
        for row in lines[k + 1 :]:
            if not row.strip():
                if rows:
                    break
                continue
            rows.append([float(v.replace("D", "E")) for v in row.split()])
        tables.append((time, np.array(rows)))
    return tables


def _by_node(table: np.ndarray, ids: list[int]) -> np.ndarray:
    """Return the x, y, z columns of ``table`` in the order of node ``ids``."""
    if table.ndim != 2 or table.shape != (len(ids), 4):
        raise ValueError("A printed table does not match the mesh end ring")
    if not np.isfinite(table).all():
        raise ValueError("A printed table holds a value that is not finite")
    found = table[:, 0]
    if sorted(found.tolist()) != sorted(float(n) for n in ids):
        raise ValueError("A printed table holds nodes of another mesh")
    row = {int(n): i for i, n in enumerate(found)}
    return table[[row[n] for n in ids], 1:]


def moment_rotation(dat_path, mesh: ElbowMesh) -> tuple[np.ndarray, np.ndarray]:
    """Return (end rotation in radians, end moment about z) per printed increment.

    Reads the tables written by :func:`elbow_bending_deck` from the ``.dat``
    file of that run on ``mesh``: U for set GAUGE and RF for set ENDRING. The
    gauge nodes carry the rigid rotation, so the rotation is the turn of the
    first gauge offset, and the gauge offset is the deformed lever arm of its
    ring node about the moving centre. The moment is the sum of (lever arm x
    ring-node force). The ring forces balance the start-ring reactions; their
    net force is the load on the free centre node, which acts at the centre
    and so adds no moment. Positive moment goes with positive rotation.
    """
    if not isinstance(mesh, ElbowMesh):
        raise TypeError("mesh must be an ElbowMesh")
    ring = mesh.nodes[mesh.end_ring]
    offsets = (ring - ring.mean(axis=0))[:, :2]
    ring_ids = [n + 1 for n in mesh.end_ring]
    gauge_ids = list(range(len(mesh.nodes) + 2, len(mesh.nodes) + 2 + len(ring)))
    lines = Path(dat_path).read_text(encoding="utf-8").splitlines()
    moves = _blocks(lines, "displacements", "GAUGE")
    forces = _blocks(lines, "forces", "ENDRING")
    if not moves or len(moves) != len(forces):
        raise ValueError("No matching GAUGE U and ENDRING RF tables")
    rotation, moment = [], []
    for (tu, u), (tf, f) in zip(moves, forces):
        if tu != tf:
            raise ValueError("GAUGE and ENDRING times differ")
        u, f = _by_node(u, gauge_ids), _by_node(f, ring_ids)
        bent = offsets + u[:, :2]
        a, b = offsets[0], bent[0]
        rotation.append(math.atan2(a[0] * b[1] - a[1] * b[0], a @ b))
        moment.append(float(np.sum(bent[:, 0] * f[:, 1] - bent[:, 1] * f[:, 0])))
    return np.array(rotation), np.array(moment)
