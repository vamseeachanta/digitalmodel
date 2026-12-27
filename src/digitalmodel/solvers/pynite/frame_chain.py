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


# Absolute singular-value tolerance of the dimensionless 6-column restraint matrix.
# A smallest singular value below it means the supports barely stop some rigid
# motion (for example a middle pin set off a straight line of pins by less than
# about 1e-5 of the part radius), and the solve is then too ill-conditioned for
# double precision while still passing the balance check. At 1e-9 a three-pin
# skew beam 8000 mm long with the middle pin 1e-4 mm off line (smallest singular
# value 2.0e-8) was accepted and its deflection came back 16 % wrong; at 1e-5 the
# 0.1 mm offset (2.0e-5) is still accepted, with error 1.2e-7.
RESTRAINT_TOL = 1e-5


def _check_restraint(xyz, bars, fixity) -> None:
    """Refuse supports that leave any connected part free to move as a rigid body.

    Members have no end releases and positive E, G, A, Iy, Iz and J, so each
    connected part (a node with no member is a part of its own) deforms only
    against stiffness, and its stiffness has exactly the six rigid-body modes as
    its null space: translations e_k, and rotations about the part's centroid c
    with node displacement e_k x (p - c) / r and rotation e_k / r, where r is the
    largest node distance from c (r = 1 for a single node). Row k of the
    rotational DOFs is scaled by r, so every entry is O(1). The supported DOFs of
    the part must give a matrix of rank 6, otherwise some rigid motion is free
    whatever the load: the solve would return NaN, numbers out of balance, or
    (load orthogonal to the free motion) finite, balanced numbers with an
    arbitrary amount of that motion added. Supports that stop a rigid motion
    only by a small lever (smallest singular value at or below RESTRAINT_TOL)
    are refused too. A node on a member's span with no member of its own is a
    free part here and is refused, although PyNite would join it to the span.
    """
    parent = {key: key for key in xyz}

    def root(key):
        while parent[key] != key:
            parent[key] = parent[parent[key]]
            key = parent[key]
        return key

    for i, j in bars.values():
        parent[root(i)] = root(j)
    parts = {}
    for key in xyz:
        parts.setdefault(root(key), []).append(key)
    for keys in parts.values():
        pts = np.array([xyz[k] for k in keys])
        centre = pts.mean(axis=0)
        radius = float(np.max(np.linalg.norm(pts - centre, axis=1))) or 1.0
        rows = []
        for key, p in zip(keys, pts):
            flags = fixity.get(key, (False,) * 6)
            lever = (p - centre) / radius
            for k in range(3):
                if flags[k]:  # translation DOF k at p: e_k . (t + w x lever)
                    rows.append(np.concatenate([np.eye(3)[k], np.cross(lever, np.eye(3)[k])]))
                if flags[3 + k]:  # rotation DOF k, times r: w_k
                    rows.append(np.concatenate([np.zeros(3), np.eye(3)[k]]))
        if not rows or np.linalg.matrix_rank(np.array(rows), tol=RESTRAINT_TOL) < 6:
            raise ValueError(
                f"Supports leave a rigid-body motion free for the part with nodes {keys}"
                " (mechanism): hold at least six independent DOFs of each connected part"
            )


def _check_equilibrium(xyz, loads, displacements, reactions) -> None:
    """Refuse a solve that is not finite or not in global static balance.

    It runs after ``_check_restraint`` has refused every mechanism, so what it
    catches is overflow or a stiffness too ill-conditioned for the sparse solve
    (for example A about 1e14 beside I = 2e9 in a portal, or a 0.01 mm member
    beside an 8000 mm one). Loads plus
    reactions must sum to zero: |sum F| <= BALANCE_RTOL * S and
    |sum M| <= BALANCE_RTOL * S * R, moments taken about the node centroid, where
    R is the largest node distance from it and S = sum |load force| +
    sum |load moment| / R.
    """
    for kind, table in (("displacement", displacements), ("reaction", reactions)):
        for key, values in table.items():
            if not all(np.isfinite(v) for v in values.values()):
                raise ValueError(
                    f"PyNite returned a non-finite {kind} at node {key!r}: the inputs"
                    " overflow or the stiffness is too ill-conditioned to solve"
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
            f" scale {scale:.3g}, limit {BALANCE_RTOL:g} of it): the stiffness is too"
            " ill-conditioned to solve (section or length ratios too extreme)"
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

    The supports must stop every rigid-body motion of each connected part,
    whatever the load, by a margin: a mechanism (for example a pinned skew
    strut, even under a load along it, or two pins on a portal) or a near
    mechanism (three pins on a line whose middle pin is off it by less than
    about 1e-5 of the part radius) is refused with ValueError before the solve
    (``_check_restraint``, ``RESTRAINT_TOL``). Give each node a member or a
    support: a node lying on a member's span alone is refused. After it, the result must be finite and
    loads plus reactions must balance to ``BALANCE_RTOL`` of the load scale
    (``_check_equilibrium``); a stable but very ill-conditioned model is refused
    there with ValueError.

    Returns ``{"solver", "version", "displacements", "reactions"}``; the last
    two map each node to its six components (DX..RZ and FX..MZ).
    """
    xyz, bars, fixity, loads, sec = _check(
        nodes, members, supports, nodal_loads,
        {"E": E, "G": G, "A": A, "Iy": Iy, "Iz": Iz, "J": J},
    )
    _check_restraint(xyz, bars, fixity)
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
