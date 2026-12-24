"""Linear-static 3D frame chain on PyNite (#4180), beside the CalculiX and MYSTRAN chains.

Optional dependency: ``pip install digitalmodel[pynite]`` (PyNiteFEA 2.0.2, the
last release whose metadata allows numpy<2, which digitalmodel pins). The model
is checked and every number cast to ``float`` before PyNite is imported: PyNite
3.3.0 forms E*Iz in the caller's NumPy int32 and wraps silently (PR #5981).

Units are the caller's consistent set (for example N and mm). One prismatic
section and one material apply to all members.
"""

from __future__ import annotations

from importlib import metadata

import numpy as np

from digitalmodel.common.validate import finite, positive

DIRECTIONS = ("FX", "FY", "FZ", "MX", "MY", "MZ")
_DOFS = ("DX", "DY", "DZ", "RX", "RY", "RZ")
_COMBO = "Combo 1"


def is_pynite_available() -> bool:
    """Return True when the PyNite package (PyNiteFEA) is importable."""
    try:
        import Pynite  # noqa: F401
    except ImportError:
        return False
    return True


def _name(kind: str, value: object) -> str:
    if not isinstance(value, str) or not value:
        raise TypeError(f"{kind} name must be a nonempty string, got {value!r}")
    return value


def _check(nodes, members, supports, nodal_loads, props):
    """Return float copies of the model; refuse anything malformed."""
    if not nodes:
        raise ValueError("At least one node is required")
    xyz = {}
    for key, coords in nodes.items():
        if isinstance(coords, (str, bytes)) or len(coords) != 3:
            raise ValueError(f"Node {key!r} needs three coordinates")
        xyz[_name("Node", key)] = tuple(finite(f"node {key} coordinate", c) for c in coords)
    if not members:
        raise ValueError("At least one member is required")
    bars = {}
    for key, ends in members.items():
        i, j = ends
        if i not in xyz or j not in xyz:
            raise ValueError(f"Member {key!r} references an absent node")
        if np.allclose(xyz[i], xyz[j], rtol=0.0, atol=0.0):
            raise ValueError(f"Member {key!r} has zero length")
        bars[_name("Member", key)] = (i, j)
    if not supports:
        raise ValueError("At least one support is required")
    fixity = {}
    for key, flags in supports.items():
        if key not in xyz:
            raise ValueError(f"Support at absent node {key!r}")
        flags = tuple(flags)
        if len(flags) != 6 or not all(isinstance(f, (bool, np.bool_)) for f in flags):
            raise TypeError(f"Support {key!r} needs six booleans (DX, DY, DZ, RX, RY, RZ)")
        fixity[key] = tuple(bool(f) for f in flags)
    loads = []
    for node, direction, value in nodal_loads:
        if node not in xyz:
            raise ValueError(f"Load at absent node {node!r}")
        if direction not in DIRECTIONS:
            raise ValueError(f"Load direction must be one of {DIRECTIONS}, got {direction!r}")
        loads.append((node, direction, finite(f"load at {node} {direction}", value)))
    section = {k: positive(k, v) for k, v in props.items()}
    return xyz, bars, fixity, loads, section


def solve_frame(nodes, members, supports, nodal_loads, *, E, G, A, Iy, Iz, J) -> dict:
    """Solve a linear-static 3D frame and return nodal displacements and reactions.

    Accepted input: ``nodes`` maps a name to three finite real coordinates;
    ``members`` maps a name to two distinct node names; ``supports`` maps a node
    to six bool or NumPy bool flags (DX, DY, DZ, RX, RY, RZ); ``nodal_loads`` is
    a list of (node, direction in ``DIRECTIONS``, finite real value). E, G, A,
    Iy, Iz and J are finite and positive. Real scalars include NumPy integer
    and float types; bools, NaN, None, complex, masked, timedelta and text are
    refused.

    Returns ``{"solver", "version", "displacements", "reactions"}``; the last
    two map each node to its six components (DX..RZ and FX..MZ).
    """
    xyz, bars, fixity, loads, sec = _check(
        nodes, members, supports, nodal_loads,
        {"E": E, "G": G, "A": A, "Iy": Iy, "Iz": Iz, "J": J},
    )
    from Pynite import FEModel3D

    model = FEModel3D()
    for key, (x, y, z) in xyz.items():
        model.add_node(key, x, y, z)
    # nu and rho do not enter a linear-static frame solve without self-weight.
    model.add_material("mat", sec["E"], sec["G"], sec["E"] / (2.0 * sec["G"]) - 1.0, 0.0)
    model.add_section("sec", sec["A"], sec["Iy"], sec["Iz"], sec["J"])
    for key, (i, j) in bars.items():
        model.add_member(key, i, j, "mat", "sec")
    for key, flags in fixity.items():
        model.def_support(key, *flags)
    for node, direction, value in loads:
        model.add_node_load(node, direction, value)
    model.analyze(check_statics=False)

    displacements, reactions = {}, {}
    for key in xyz:
        node = model.nodes[key]
        displacements[key] = {d: float(getattr(node, d)[_COMBO]) for d in _DOFS}
        reactions[key] = {f: float(getattr(node, "Rxn" + f)[_COMBO]) for f in DIRECTIONS}
    return {
        "solver": "PyNiteFEA",
        "version": metadata.version("PyNiteFEA"),
        "displacements": displacements,
        "reactions": reactions,
    }
