"""Linear-static 3D frame chain on PyNite (#4180), beside the CalculiX and MYSTRAN chains.

Optional dependency: ``pip install digitalmodel[pynite]`` (PyNiteFEA 2.0.2, the
last release whose metadata allows numpy<2, which digitalmodel pins). The model
is checked and every number cast to ``float`` before PyNite is imported: given
NumPy int32 E, G and J, PyNite 2.0.2 forms their products in int32, which wraps
with no error (twist 1e-3 rad comes back as -5.249).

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
# Relative tolerance of the global balance check in _check_equilibrium.
BALANCE_RTOL = 1e-6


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


def _check_equilibrium(xyz, loads, displacements, reactions) -> None:
    """Refuse a solve that is not finite or not in global static balance.

    PyNite's own stability check flags only an exactly zero stiffness
    diagonal; a mechanism (supports that leave a rigid-body motion free, such
    as a pinned skew member) goes on to the sparse solve and comes back as NaN
    or as finite numbers near 1e15 out of balance with the loads. Loads plus
    reactions must sum to zero: |sum F| <= BALANCE_RTOL * S and
    |sum M| <= BALANCE_RTOL * S * R, moments taken about the node centroid, where
    R is the largest node distance from it and S = sum |load force| +
    sum |load moment| / R.
    """
    for kind, table in (("displacement", displacements), ("reaction", reactions)):
        for key, values in table.items():
            if not all(np.isfinite(v) for v in values.values()):
                raise ValueError(
                    f"PyNite returned a non-finite {kind} at node {key!r}: the supports do"
                    " not stop rigid-body motion (mechanism), or the inputs overflow"
                )
    pts = np.array(list(xyz.values()))
    centre = pts.mean(axis=0)
    radius = float(np.max(np.linalg.norm(pts - centre, axis=1)))
    force, moment, f_scale, m_scale = np.zeros(3), np.zeros(3), 0.0, 0.0
    for node, direction, value in loads:
        axis = DIRECTIONS.index(direction)
        vec = np.zeros(6)
        vec[axis] = value
        lever = np.array(xyz[node]) - centre
        force += vec[:3]
        moment += vec[3:] + np.cross(lever, vec[:3])
        if axis < 3:
            f_scale += abs(value)
        else:
            m_scale += abs(value)
    for node, rxn in reactions.items():
        vec = np.array([rxn[d] for d in DIRECTIONS])
        lever = np.array(xyz[node]) - centre
        force += vec[:3]
        moment += vec[3:] + np.cross(lever, vec[:3])
    scale = f_scale + m_scale / radius
    if (np.linalg.norm(force) > BALANCE_RTOL * scale
            or np.linalg.norm(moment) > BALANCE_RTOL * scale * radius):
        raise ValueError(
            "PyNite result is out of static balance (|sum F| = "
            f"{np.linalg.norm(force):.3g}, |sum M| = {np.linalg.norm(moment):.3g}, load"
            f" scale {scale:.3g}): the supports do not stop rigid-body motion (mechanism)"
        )


def solve_frame(nodes, members, supports, nodal_loads, *, E, G, A, Iy, Iz, J) -> dict:
    """Solve a linear-static 3D frame and return nodal displacements and reactions.

    Accepted input: ``nodes`` maps a name to three finite real coordinates;
    ``members`` maps a name to two distinct node names; ``supports`` maps a node
    to six bool or NumPy bool flags (DX, DY, DZ, RX, RY, RZ); ``nodal_loads`` is
    a list of (node, direction in ``DIRECTIONS``, finite real value). E, G, A,
    Iy, Iz and J are finite and positive. Real scalars include NumPy integer
    and float types; bools, NaN, None, complex, masked, timedelta and text are
    refused.

    Iy and Iz follow PyNite's default member axes: a member along X bends
    under FY with Iz and under FZ with Iy; along Y, FX uses Iz and FZ uses Iy;
    along Z, FX uses Iy and FY uses Iz.

    The supports must stop every rigid-body motion of the loaded model. A
    mechanism (for example a skew member on a pinned support) is refused with
    ValueError: the result must be finite and loads plus reactions must balance
    to ``BALANCE_RTOL`` of the load scale (see ``_check_equilibrium``).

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
    _check_equilibrium(xyz, loads, displacements, reactions)
    return {
        "solver": "PyNiteFEA",
        "version": metadata.version("PyNiteFEA"),
        "displacements": displacements,
        "reactions": reactions,
    }
