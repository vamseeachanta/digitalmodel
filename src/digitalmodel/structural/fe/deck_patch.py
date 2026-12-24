"""Stiffened deck patch written to APDL and CalculiX from one definition (#6788).

One typed definition (mm, N, MPa) gives one 8-node shell mesh; both writers
use the same node ids, coordinates, connectivity and element order. Plate in
z = 0, x along the stiffeners, flat-bar stiffener webs hanging to z = -web_h
at y = bay_spacing, 2*bay_spacing, ... Node order is corners counter-clockwise
then mid-sides 1-2, 2-3, 3-4, 4-1, taken as the CalculiX S8R and SHELL281
(I..P) order; assumed, not re-checked against either manual here. The footprint load is a uniform downward pressure written
as consistent nodal forces of the serendipity element (corner -1/12, mid-side
+1/3 of the element load), so the nodal total equals load_n exactly.

Buckling (assumed solver semantics): CalculiX repeats the loads in a *BUCKLE
step; APDL solves the static step with PSTRES,ON, then ANTYPE,BUCKLE.
Girders (#6808): webs in the planes x = girder_x, hanging to z = -girder_h
(girder_h >= web_h), cut the plate and the stiffener webs at element edges, so
plate, stiffener and girder webs share the nodes on every intersection line.
Not in this module (follow-ups of #6788): the pedestal shell and any solver
run. Decks are text only; no result is evaluated here.
"""

from __future__ import annotations

import math
from collections import defaultdict
from dataclasses import dataclass, field
from numbers import Integral, Real
from pathlib import Path

import numpy as np

from digitalmodel.common import validate
from digitalmodel.solvers.calculix.inp_writer import INPWriter

_EDGES = ("x0", "x1", "y0", "y1")
_APDL_DOF = {1: "UX", 2: "UY", 3: "UZ", 4: "ROTX", 5: "ROTY", 6: "ROTZ"}


def _real(name, value, positive=True):
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number")
    value = float(value)
    if not math.isfinite(value) or (positive and value <= 0):
        raise ValueError(f"{name} must be finite{' and positive' if positive else ''}")
    return value


def _count(name, value):
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Integral) or value < 1:
        raise ValueError(f"{name} must be a positive integer")
    return int(value)


@dataclass(frozen=True)
class DeckPatch:
    length: float           # along stiffeners, between primary supports, mm
    bay_spacing: float      # stiffener spacing, mm
    n_bays: int             # width = n_bays * bay_spacing
    plate_t: float          # mm
    web_h: float            # mm
    web_t: float            # mm
    e_mpa: float
    nu: float
    footprint: tuple        # (x_min, x_max, y_min, y_max), mm
    load_n: float           # total downward (-z) load, N
    supports: dict = field(default_factory=dict)   # edge -> constrained DOFs 1..6
    buckling_modes: int | None = None
    girder_x: tuple = ()    # girder web planes, 0 < x < length, increasing, mm
    girder_h: float | None = None   # girder web depth >= web_h, mm
    girder_t: float | None = None   # girder web thickness, mm

    def __post_init__(self):
        for name in ("length", "bay_spacing", "plate_t", "web_h", "web_t", "e_mpa", "load_n"):
            object.__setattr__(self, name, _real(name, getattr(self, name)))
        object.__setattr__(self, "nu", _real("nu", self.nu))
        if not self.nu < 0.5:
            raise ValueError("nu must be below 0.5")
        object.__setattr__(self, "n_bays", _count("n_bays", self.n_bays))
        if self.buckling_modes is not None:
            object.__setattr__(self, "buckling_modes", _count("buckling_modes", self.buckling_modes))
        fp = tuple(_real("footprint", v, positive=False) for v in self.footprint)
        width = self.n_bays * self.bay_spacing
        if len(fp) != 4 or not (0 <= fp[0] < fp[1] <= self.length and 0 <= fp[2] < fp[3] <= width):
            raise ValueError("footprint must be (x_min, x_max, y_min, y_max) inside the patch")
        object.__setattr__(self, "footprint", fp)
        if not isinstance(self.supports, dict) or not self.supports:
            raise ValueError("supports must name at least one constrained edge")
        for edge, dofs in self.supports.items():
            if edge not in _EDGES or not dofs or any(
                    isinstance(d, (bool, np.bool_)) or d not in _APDL_DOF for d in dofs):
                raise ValueError(f"support {edge!r} needs DOFs from 1 to 6 on x0, x1, y0 or y1")
        self._check_girders()

    def _check_girders(self):
        try:
            gx = validate.finite_values("girder_x", self.girder_x)
            if gx.ndim != 1:
                raise ValueError("girder_x must be a sequence of x positions")
            if gx.size == 0:
                if self.girder_h is not None or self.girder_t is not None:
                    raise ValueError("girder_h and girder_t need girder_x")
                object.__setattr__(self, "girder_x", ())
                return
            for v in gx:
                validate.in_range("girder_x", v, 0.0, self.length,
                                  low_inclusive=False, high_inclusive=False)
            if np.any(np.diff(gx) <= 0):
                raise ValueError("girder_x must be strictly increasing")
            h = validate.positive("girder_h", self.girder_h)
            t = validate.positive("girder_t", self.girder_t)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if h < self.web_h:
            raise ValueError("girder_h must be at least web_h")
        object.__setattr__(self, "girder_x", tuple(float(v) for v in gx))
        object.__setattr__(self, "girder_h", h)
        object.__setattr__(self, "girder_t", t)


@dataclass(frozen=True)
class Mesh:
    nodes: np.ndarray                 # (n, 3) mm; row i is node id i + 1
    elements: list                    # 8-tuples of 0-based node indices
    n_plate: int                      # elements [0, n_plate) are plate, rest webs
    edge_nodes: dict                  # edge -> 0-based node indices
    nodal_fz: dict                    # 0-based node -> force, N
    n_girder: int = 0                 # the last n_girder elements are girder webs


def mesh_ladder(patch: DeckPatch, refinements=(2, 4, 8)) -> tuple:
    """Elements per stiffener spacing (element size = bay_spacing / n), coarse to fine."""
    if not isinstance(patch, DeckPatch):
        raise ValueError("mesh_ladder needs a DeckPatch")
    return tuple(_count("refinement", n) for n in refinements)


def build_mesh(patch: DeckPatch, per_bay: int) -> Mesh:
    per_bay = _count("per_bay", per_bay)
    size = patch.bay_spacing / per_bay

    def half_steps(breaks):  # corner and mid-side coordinates, about `size` apart
        out = [breaks[0]]
        for a, b in zip(breaks[:-1], breaks[1:]):
            n = max(1, math.ceil((b - a) / size - 1e-9))
            out += [a + (b - a) * h / (2 * n) for h in range(1, 2 * n)] + [b]  # b exact
        return out

    xh = half_steps([0.0, *patch.girder_x, patch.length])
    zh = half_steps([0.0, patch.web_h] + ([patch.girder_h] if patch.girder_x and
                                           patch.girder_h > patch.web_h else []))
    nx, ny, dy = (len(xh) - 1) // 2, patch.n_bays * per_bay, patch.bay_spacing / per_bay
    nz = max(1, math.ceil(patch.web_h / size - 1e-9))
    ids, coords = {}, []

    def node(i, j, k):  # half-step grid indices; plate k = 0, webs z = -zh[k]
        if (i, j, k) not in ids:
            ids[(i, j, k)] = len(coords)
            coords.append((xh[i], j * dy / 2, 0.0 - zh[k]))  # plate z = +0.0
        return ids[(i, j, k)]

    def quad(a, b, c, d):  # corners counter-clockwise; mid-sides from neighbours
        mid = lambda p, q: node(*((u + v) // 2 for u, v in zip(p, q)))  # noqa: E731
        return tuple(node(*p) for p in (a, b, c, d)) + (mid(a, b), mid(b, c), mid(c, d), mid(d, a))

    elements = [quad((2 * i, 2 * j, 0), (2 * i + 2, 2 * j, 0), (2 * i + 2, 2 * j + 2, 0),
                     (2 * i, 2 * j + 2, 0)) for j in range(ny) for i in range(nx)]
    n_plate = len(elements)
    x0, x1, y0, y1 = patch.footprint
    loaded = [e for e, (i, j) in enumerate((i, j) for j in range(ny) for i in range(nx))
              if x0 < xh[2 * i + 1] < x1 and y0 < (j + 0.5) * dy < y1]
    if not loaded:
        raise ValueError("footprint covers no element centroid at this mesh")
    for s in range(1, patch.n_bays):
        jw = 2 * s * per_bay
        elements += [quad((2 * i, jw, 2 * k + 2), (2 * i + 2, jw, 2 * k + 2),
                          (2 * i + 2, jw, 2 * k), (2 * i, jw, 2 * k))
                     for k in range(nz) for i in range(nx)]
    n_webs = len(elements)
    for g in patch.girder_x:
        ig = xh.index(g)
        elements += [quad((ig, 2 * j, 2 * k + 2), (ig, 2 * j + 2, 2 * k + 2),
                          (ig, 2 * j + 2, 2 * k), (ig, 2 * j, 2 * k))
                     for k in range((len(zh) - 1) // 2) for j in range(ny)]
    twelfths = defaultdict(int)       # consistent load in units of element load / 12
    for e in loaded:
        for pos, n in enumerate(elements[e]):
            twelfths[n] += -1 if pos < 4 else 4
    per = -patch.load_n / (12 * len(loaded))
    nodes = np.array(coords, dtype=float)
    edge = {"x0": nodes[:, 0] == 0.0, "x1": np.isclose(nodes[:, 0], patch.length),
            "y0": nodes[:, 1] == 0.0, "y1": np.isclose(nodes[:, 1], patch.n_bays * patch.bay_spacing)}
    return Mesh(nodes, elements, n_plate,
                {k: np.flatnonzero(v).tolist() for k, v in edge.items()},
                {n: c * per for n, c in sorted(twelfths.items()) if c},
                len(elements) - n_webs)


def write_apdl(patch: DeckPatch, mesh: Mesh) -> str:
    """APDL text: SHELL281, one section per thickness, D/F loads, static (+ buckle)."""
    lines = ["/BATCH", "/PREP7", "ET,1,SHELL281", f"MP,EX,1,{patch.e_mpa!r}",
             f"MP,PRXY,1,{patch.nu!r}", "SECTYPE,1,SHELL", f"SECDATA,{patch.plate_t!r}",
             "SECTYPE,2,SHELL", f"SECDATA,{patch.web_t!r}"]
    if mesh.n_girder:
        lines += ["SECTYPE,3,SHELL", f"SECDATA,{patch.girder_t!r}"]
    lines += ["TYPE,1", "MAT,1"]
    n_girder_start = len(mesh.elements) - mesh.n_girder
    lines += [f"N,{i + 1},{x:.8E},{y:.8E},{z:.8E}" for i, (x, y, z) in enumerate(mesh.nodes)]
    for e, conn in enumerate(mesh.elements):
        if e in (0, mesh.n_plate, n_girder_start):
            lines.append(f"SECNUM,{3 if e == n_girder_start else 1 if e == 0 else 2}")
        lines.append("EN," + ",".join(str(v) for v in (e + 1, *(n + 1 for n in conn))))
    lines += ["FINISH", "/SOLU", "ANTYPE,STATIC"]
    for edge, dofs in patch.supports.items():
        lines += [f"D,{n + 1},{_APDL_DOF[d]},0" for n in mesh.edge_nodes[edge] for d in dofs]
    lines += [f"F,{n + 1},FZ,{f!r}" for n, f in mesh.nodal_fz.items()]
    if patch.buckling_modes:
        lines += ["PSTRES,ON", "SOLVE", "FINISH", "/SOLU", "ANTYPE,BUCKLE",
                  f"BUCOPT,LANB,{patch.buckling_modes}", f"MXPAND,{patch.buckling_modes}"]
    return "\n".join(lines + ["SOLVE", "FINISH"]) + "\n"


def write_calculix(patch: DeckPatch, mesh: Mesh, path) -> Path:
    """CalculiX S8R deck through the existing INPWriter; same ids as write_apdl."""
    w = INPWriter(mesh.nodes, {"Quadrilateral 8": {"connectivity": np.array(mesh.elements)}})
    w.add_material("STEEL", patch.e_mpa, patch.nu)
    w.add_element_set("PLATE", list(range(mesh.n_plate)))
    w.add_shell_section("PLATE", "STEEL", patch.plate_t)
    n_girder_start = len(mesh.elements) - mesh.n_girder
    if n_girder_start > mesh.n_plate:
        w.add_element_set("WEBS", list(range(mesh.n_plate, n_girder_start)))
        w.add_shell_section("WEBS", "STEEL", patch.web_t)
    if mesh.n_girder:
        w.add_element_set("GIRDERS", list(range(n_girder_start, len(mesh.elements))))
        w.add_shell_section("GIRDERS", "STEEL", patch.girder_t)
    for edge in patch.supports:
        w.add_node_set(f"SUP_{edge.upper()}", mesh.edge_nodes[edge])
    groups = defaultdict(list)        # nodes with the same force share one set
    for n, f in mesh.nodal_fz.items():
        groups[f].append(n)
    for k, n in enumerate(groups.values()):
        w.add_node_set(f"LOAD{k}", n)
    for step in (["static"] + (["buckle"] if patch.buckling_modes else [])):
        w.add_step(step, modes=patch.buckling_modes if step == "buckle" else None)
        for edge, dofs in patch.supports.items():
            for d in dofs:
                w.add_boundary_condition(f"SUP_{edge.upper()}", d)
        for k, f in enumerate(groups):
            w.add_load(f"LOAD{k}", "cload", f, (0.0, 0.0, 1.0))
    return w.write(path)
