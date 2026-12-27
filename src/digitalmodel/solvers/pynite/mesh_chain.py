"""PyNite frame chain fed with the CalculiX chain's mesh input (#4180).

``solve_frame_mesh`` takes the mesh that ``FEMChain.set_mesh`` and
``INPWriter`` take (dense zero-based ``(n, 3)`` nodes, gmsh-named line element
groups, zero-based node sets) and returns nodal results in the layout of
``CalculiXResultParser``: displacements keyed by the 1-based node number that
the INP deck and FRD file use, ``{"dx", "dy", "dz", "magnitude"}``, and
reaction totals per support set as ``{"set", "fx", "fy", "fz"}``.
"""

from __future__ import annotations

import math

import numpy as np

from digitalmodel.common.validate import finite, finite_values
from digitalmodel.solvers.calculix.beam_connectivity import (
    beam_connectivity,
    validate_beam_node_order,
)

from .frame_chain import solve_frame

# gmsh line groups and their nodes per row; "Line 3" is split at its midpoint.
LINE_WIDTHS = {"Line 2": 2, "Line 3": 3}


def _rows(name, data, count, order):
    if name not in LINE_WIDTHS:
        raise ValueError(f"Element group {name!r} is not a line group {tuple(LINE_WIDTHS)}")
    conn = data["connectivity"] if isinstance(data, dict) else None
    if np.ma.is_masked(conn) or any(
        isinstance(cell, (bool, np.bool_)) for cell in np.asarray(conn, dtype=object).flat
    ):
        raise ValueError(f"{name} needs unmasked integer connectivity")
    conn = np.asarray(conn) if conn is not None else None
    width = LINE_WIDTHS[name]
    if (conn is None or conn.ndim != 2 or conn.shape[1] != width or not len(conn)
            or conn.dtype.kind not in "iu" or (conn < 0).any() or (conn >= count).any()):
        raise ValueError(f"{name} needs a nonempty ({width}-column) zero-based integer connectivity")
    if width == 3:  # calculix order is (start, midpoint, end)
        if any(len(set(row)) != 3 for row in conn):
            raise ValueError("Line 3 needs three distinct nodes")
        conn = np.asarray(beam_connectivity(conn, "B32", order, count)).astype(int)
        return [pair for a, m, b in conn for pair in ((a, m), (m, b))]
    return [tuple(row) for row in conn]


def _members(node_sets, count):
    sets = {}
    for key, ids in node_sets.items():
        if not isinstance(key, str) or not key:
            raise TypeError(f"Node set name must be a nonempty string, got {key!r}")
        ids = list(ids)
        if not ids or any(not isinstance(i, (int, np.integer)) or isinstance(i, bool)
                          or not 0 <= i < count for i in ids):
            raise ValueError(f"Node set {key!r} needs zero-based node indices inside the mesh")
        sets[key] = list(dict.fromkeys(map(int, ids)))
    return sets


def solve_frame_mesh(nodes, elements, node_sets, supports, nodal_loads, *,
                     beam_node_order="calculix", E, G, A, Iy, Iz, J) -> dict:
    """Solve the frame given as a CalculiX-chain mesh with PyNite.

    Accepted input: ``nodes`` is a nonempty ``(n, 3)`` array of finite reals
    (``finite_values``, and ``finite`` for each cell: bool,
    NaN, None, complex, masked, time and text refused);
    ``elements`` maps "Line 2" and/or "Line 3" to ``{"connectivity": rows}``
    of in-range zero-based integer indices, "Line 3" rows in
    ``beam_node_order`` ("calculix": start, midpoint, end; "gmsh": start,
    end, midpoint), each split into two members at its midpoint node; other
    groups are refused. ``node_sets`` maps a name to nonempty zero-based
    indices (bools refused). ``supports`` maps a set name to six flags (DX..RZ)
    applied at each of its nodes; a node may be in one support set only.
    ``nodal_loads`` is a list of (set name, direction, value): like a CalculiX
    ``*CLOAD`` on a set, the value acts at each node of the set. Section
    values and the restraint and balance checks are those of ``solve_frame``.

    Returns ``{"solver", "version", "fields", "reactions",
    "max_displacement"}``: ``fields["displacements"]`` and
    ``fields["rotations"]`` map the 1-based node number to ``dx, dy, dz,
    magnitude`` and ``rx, ry, rz``; ``reactions`` lists the force total of
    each support set.
    """
    validate_beam_node_order(beam_node_order)
    xyz = finite_values("mesh nodes", nodes)
    for cell in np.asarray(nodes, dtype=object).flat:  # finite_values casts an object "1.0"
        finite("mesh node coordinate", cell)
    if xyz.ndim != 2 or xyz.shape[1] != 3 or not len(xyz):
        raise ValueError("Mesh nodes need a nonempty (n, 3) array")
    count = len(xyz)
    if not elements:
        raise ValueError("At least one line element group is required")
    pairs = [p for name, data in elements.items() for p in _rows(name, data, count, beam_node_order)]
    sets = _members(node_sets, count)
    label = {i: str(i + 1) for i in range(count)}

    fixity, owner = {}, {}
    for key, flags in supports.items():
        if key not in sets:
            raise ValueError(f"Support on absent node set {key!r}")
        for i in sets[key]:
            if i in owner and owner[i] != key:
                raise ValueError(f"Node {i + 1} is in support sets {owner[i]!r} and {key!r}")
            owner[i] = key
            fixity[label[i]] = flags
    loads = []
    for key, direction, value in nodal_loads:
        if key not in sets:
            raise ValueError(f"Load on absent node set {key!r}")
        loads += [(label[i], direction, value) for i in sets[key]]

    result = solve_frame(
        {label[i]: tuple(xyz[i]) for i in range(count)},
        {f"E{k + 1}": (label[a], label[b]) for k, (a, b) in enumerate(pairs)},
        fixity, loads, E=E, G=G, A=A, Iy=Iy, Iz=Iz, J=J,
    )
    disp, rxn = result["displacements"], result["reactions"]
    displacements, rotations = {}, {}
    for i in range(count):
        d = disp[label[i]]
        displacements[i + 1] = {"dx": d["DX"], "dy": d["DY"], "dz": d["DZ"],
                                "magnitude": math.sqrt(d["DX"] ** 2 + d["DY"] ** 2 + d["DZ"] ** 2)}
        rotations[i + 1] = {"rx": d["RX"], "ry": d["RY"], "rz": d["RZ"]}
    reactions = [{"set": key, **{f.lower(): sum(rxn[label[i]][f] for i in set(sets[key]))
                                 for f in ("FX", "FY", "FZ")}} for key in supports]
    return {
        "solver": result["solver"],
        "version": result["version"],
        "fields": {"displacements": displacements, "rotations": rotations},
        "reactions": reactions,
        "max_displacement": max(v["magnitude"] for v in displacements.values()),
    }
