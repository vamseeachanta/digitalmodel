"""Stiffened deck patch written to APDL and CalculiX from one definition (#6788).

One typed definition (mm, N, MPa) gives one 8-node shell mesh; both writers
use the same node ids, coordinates, connectivity and element order. Plate in
z = 0, x along the stiffeners, flat-bar stiffener webs hanging to z = -web_h
at y = bay_spacing, 2*bay_spacing, ... Node order is corners counter-clockwise
then mid-sides 1-2, 2-3, 3-4, 4-1: the CalculiX S8R and SHELL281 (I..P)
order (confirmed by the second reader against the ccx 2.24 manual and the
MAPDL 18.1 element reference). The footprint load is a uniform downward pressure written
as consistent nodal forces of the serendipity element (corner -1/12, mid-side
+1/3 of the element load), so the nodal total equals load_n exactly. The
footprint edges are grid lines, so the loaded elements cover the footprint,
and each carries the pressure times its own area (#6809 follow-up). An edge
within 1e-3 of the element size of a structural grid line is moved onto it,
so no sliver elements form from such an edge; the loaded area then matches
the footprint to that tolerance per edge, and the total load is still load_n.
Inside the pedestal's radial-move zone the plate elements are moved after the
load is set; their load uses the area before the move, and there the loaded
area differs from the footprint (edges inside the zone are bent with it).

Buckling (assumed solver semantics): CalculiX repeats the loads in a *BUCKLE
step; APDL solves the static step with PSTRES,ON, then ANTYPE,BUCKLE.
Girders (#6808): webs in the planes x = girder_x, hanging to z = -girder_h
(girder_h >= web_h), cut the plate and the stiffener webs at element edges, so
plate, stiffener and girder webs share the nodes on every intersection line.
Each edge support set holds every node on its plane: x0/x1 include the
stiffener web ends and y0/y1 the girder web ends, down to the web depth.
Pedestal (#6808): a cylindrical shell (cx, cy, radius, height, wall_t) on
z >= 0. Grid lines at cx +- a and cy +- a (a = radius / 1.2) bound a square
whose plate nodes are moved radially onto the circle; the move fades to zero
at 1.5 a, which must stay clear of the patch edges and every web plane. The
pedestal base ring is those plate nodes. pedestal_load (Fx, Fy, Fz, Mx, My,
Mz; N, N*mm, about the top centre) goes to the top ring as the weighted
least-norm nodal forces, so its totals are exact.
Not in this module: a pedestal crossing a web, and any solver run. Decks are
text only; no result is evaluated here.
"""

from __future__ import annotations

import math
from collections import defaultdict
from dataclasses import dataclass, field
from numbers import Integral, Real
from pathlib import Path

import numpy as np

from digitalmodel.common import validate
from digitalmodel.solvers.calculix.inp_writer import INPWriter, _ccx_field

_EDGES = ("x0", "x1", "y0", "y1")
_APDL_DOF = {1: "UX", 2: "UY", 3: "UZ", 4: "ROTX", 5: "ROTY", 6: "ROTZ"}


_SNAP = 1e-3   # footprint edge snap tolerance, as a fraction of the element size
_NOT_NUMBERS = (bool, np.bool_, np.timedelta64, np.datetime64)   # timedelta64 is Integral in NumPy


def _real(name, value, positive=True):
    if isinstance(value, _NOT_NUMBERS) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number")
    try:
        value = float(value)
    except OverflowError as exc:
        raise ValueError(f"{name} must be finite") from exc
    if not math.isfinite(value) or (positive and value <= 0):
        raise ValueError(f"{name} must be finite{' and positive' if positive else ''}")
    return value


def _count(name, value):
    if isinstance(value, _NOT_NUMBERS) or not isinstance(value, Integral) or value < 1:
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
    pedestal: tuple | None = None   # (cx, cy, radius, height, wall_t), mm
    pedestal_load: tuple | None = None  # (Fx, Fy, Fz, Mx, My, Mz) at top centre

    def __post_init__(self):
        for name in ("length", "bay_spacing", "plate_t", "web_h", "web_t", "e_mpa", "load_n"):
            object.__setattr__(self, name, _real(name, getattr(self, name)))
        object.__setattr__(self, "nu", _real("nu", self.nu))
        if not self.nu < 0.5:
            raise ValueError("nu must be below 0.5")
        object.__setattr__(self, "n_bays", _count("n_bays", self.n_bays))
        if self.buckling_modes is not None:
            object.__setattr__(self, "buckling_modes", _count("buckling_modes", self.buckling_modes))
        try:
            fp = tuple(_real("footprint", v, positive=False) for v in self.footprint)
        except TypeError as exc:      # None or a bare number
            raise ValueError("footprint must be (x_min, x_max, y_min, y_max)") from exc
        width = self.n_bays * self.bay_spacing
        if len(fp) != 4 or not (0 <= fp[0] < fp[1] <= self.length and 0 <= fp[2] < fp[3] <= width):
            raise ValueError("footprint must be (x_min, x_max, y_min, y_max) inside the patch")
        object.__setattr__(self, "footprint", fp)
        if not isinstance(self.supports, dict) or not self.supports:
            raise ValueError("supports must name at least one constrained edge")
        supports = {}
        for edge, dofs in self.supports.items():
            msg = f"support {edge!r} needs integer DOFs from 1 to 6 on x0, x1, y0 or y1"
            try:
                supports[edge] = tuple(_count("support DOF", d) for d in dofs)
            except (TypeError, ValueError) as exc:
                raise ValueError(msg) from exc
            if edge not in _EDGES or not supports[edge] or any(d not in _APDL_DOF for d in supports[edge]):
                raise ValueError(msg)
        object.__setattr__(self, "supports", supports)
        self._check_girders()
        self._check_pedestal()

    def _check_pedestal(self):
        if self.pedestal is None:
            if self.pedestal_load is not None:
                raise ValueError("pedestal_load needs pedestal")
            return
        try:
            ped = validate.finite_values("pedestal", self.pedestal)
            load = validate.finite_values("pedestal_load", (0.0,) * 6 if
                                          self.pedestal_load is None else self.pedestal_load)
            if ped.shape != (5,) or load.shape != (6,):
                raise ValueError("pedestal needs 5 values and pedestal_load 6")
            for name, v in zip(("radius", "height", "wall_t"), ped[2:]):
                validate.positive(f"pedestal {name}", v)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        cx, cy, r = ped[:3]
        b = 1.25 * r
        webs_x = (0.0, *self.girder_x, self.length)
        webs_y = [s * self.bay_spacing for s in range(self.n_bays + 1)]
        if any(abs(cx - g) <= b for g in webs_x) or any(abs(cy - w) <= b for w in webs_y):
            raise ValueError("pedestal (to 1.25 radius) must clear the edges and web planes")
        object.__setattr__(self, "pedestal", tuple(float(v) for v in ped))
        object.__setattr__(self, "pedestal_load", tuple(float(v) for v in load))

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
    n_girder: int = 0                 # girder webs, just before the pedestal
    n_pedestal: int = 0               # the last n_pedestal elements are pedestal
    nodal_f: dict = field(default_factory=dict)  # 0-based node -> (fx, fy, fz), N


def mesh_ladder(patch: DeckPatch, refinements=(2, 4, 8)) -> tuple:
    """Elements per stiffener spacing (element size = bay_spacing / n), coarse to fine."""
    if not isinstance(patch, DeckPatch):
        raise ValueError("mesh_ladder needs a DeckPatch")
    return tuple(_count("refinement", n) for n in refinements)


def build_mesh(patch: DeckPatch, per_bay: int) -> Mesh:
    """Mesh of `patch` at element size bay_spacing / per_bay.

    Accepted inputs: `patch` a DeckPatch (validated on construction) and
    `per_bay` a positive integer (int or NumPy integer; bool, float, NaN, None,
    text and time values are refused with ValueError). A footprint edge within
    _SNAP (1e-3) of the element size of a patch edge, bay line, girder plane or
    pedestal line is moved onto that line (#7182 fix round 2), so a rounding
    error such as (0.1 + 0.2) * 1000 against a line at 300 adds no sliver
    element. The loaded area then equals the footprint with each edge within
    that tolerance (except inside a pedestal's radial-move zone, where plate
    nodes are moved after the load is set), and the total load stays load_n
    exactly. A footprint that
    snaps to zero width is refused.
    """
    if not isinstance(patch, DeckPatch):
        raise ValueError("build_mesh needs a DeckPatch")
    per_bay = _count("per_bay", per_bay)
    size = patch.bay_spacing / per_bay

    def half_steps(breaks):  # corner and mid-side coordinates, about `size` apart
        out = [breaks[0]]
        for a, b in zip(breaks[:-1], breaks[1:]):
            n = max(1, math.ceil((b - a) / size - 1e-9))
            out += [a + (b - a) * h / (2 * n) for h in range(1, 2 * n)] + [b]  # b exact
        if not all(p < q for p, q in zip(out[:-1], out[1:])):
            raise ValueError("web planes too close: mesh nodes would coincide")
        return out

    cx, cy, r, ped_h, _ = patch.pedestal or (0.0, 0.0, 0.0, 0.0, 0.0)
    a = r / 1.2
    ped_x, ped_y = ([cx - a, cx + a], [cy - a, cy + a]) if patch.pedestal else ([], [])
    bx = sorted({0.0, *patch.girder_x, *ped_x, patch.length})
    by = sorted({*(s * patch.bay_spacing for s in range(patch.n_bays + 1)), *ped_y})
    tol = _SNAP * size

    def snap(v, breaks):  # footprint edge onto the nearest break within tol
        near = min(breaks, key=lambda b: abs(b - v))
        return near if abs(near - v) <= tol else v

    x0, x1 = snap(patch.footprint[0], bx), snap(patch.footprint[1], bx)
    y0, y1 = snap(patch.footprint[2], by), snap(patch.footprint[3], by)
    if not (x0 < x1 and y0 < y1):
        raise ValueError(f"footprint narrower than the snap tolerance {tol!r} mm at this mesh")
    xh = half_steps(sorted({*bx, x0, x1}))   # footprint edges are grid lines too
    yh = half_steps(sorted({*by, y0, y1}))
    zh = half_steps([0.0, patch.web_h] + ([patch.girder_h] if patch.girder_x and
                                           patch.girder_h > patch.web_h else []))
    nx, ny = (len(xh) - 1) // 2, (len(yh) - 1) // 2
    nz = max(1, math.ceil(patch.web_h / size - 1e-9))
    ids, coords = {}, []

    def node(i, j, k):  # half-step grid indices; plate k = 0, webs z = -zh[k]
        if (i, j, k) not in ids:
            ids[(i, j, k)] = len(coords)
            coords.append((xh[i], yh[j], 0.0 - zh[k]))  # plate z = +0.0
        return ids[(i, j, k)]

    def quad(a, b, c, d):  # corners counter-clockwise; mid-sides from neighbours
        mid = lambda p, q: node(*((u + v) // 2 for u, v in zip(p, q)))  # noqa: E731
        return tuple(node(*p) for p in (a, b, c, d)) + (mid(a, b), mid(b, c), mid(c, d), mid(d, a))

    elements = [quad((2 * i, 2 * j, 0), (2 * i + 2, 2 * j, 0), (2 * i + 2, 2 * j + 2, 0),
                     (2 * i, 2 * j + 2, 0)) for j in range(ny) for i in range(nx)]
    n_plate = len(elements)
    loaded = [e for e, (i, j) in enumerate((i, j) for j in range(ny) for i in range(nx))
              if x0 < xh[2 * i + 1] < x1 and y0 < yh[2 * j + 1] < y1]
    if not loaded:
        raise ValueError("footprint covers no element centroid at this mesh")
    for s in range(1, patch.n_bays):
        jw = yh.index(s * patch.bay_spacing)
        elements += [quad((2 * i, jw, 2 * k + 2), (2 * i + 2, jw, 2 * k + 2),
                          (2 * i + 2, jw, 2 * k), (2 * i, jw, 2 * k))
                     for k in range(nz) for i in range(nx)]
    n_webs = len(elements)
    for g in patch.girder_x:
        ig = xh.index(g)
        elements += [quad((ig, 2 * j, 2 * k + 2), (ig, 2 * j + 2, 2 * k + 2),
                          (ig, 2 * j + 2, 2 * k), (ig, 2 * j, 2 * k))
                     for k in range((len(zh) - 1) // 2) for j in range(ny)]
    cells = [(i, j) for j in range(ny) for i in range(nx)]
    el_area = {e: (xh[2 * cells[e][0] + 2] - xh[2 * cells[e][0]])
               * (yh[2 * cells[e][1] + 2] - yh[2 * cells[e][1]]) for e in loaded}
    total = sum(el_area.values())        # = footprint area, as its edges are grid lines
    twelfths = defaultdict(float)     # consistent load in units of (pressure * mm2) / 12
    for e in loaded:
        for pos, n in enumerate(elements[e]):
            twelfths[n] += (-1 if pos < 4 else 4) * el_area[e]
    per = -patch.load_n / (12 * total)
    n_girder = len(elements) - n_webs
    nodal_f = {}
    if patch.pedestal:
        nodes = np.array(coords, dtype=float)
        v = nodes[:, :2] - (cx, cy)
        rho = np.max(np.abs(v), axis=1) / a        # 1 on the square through the grid lines
        t = np.clip((1.5 - rho) / 0.5, 0.0, 1.0)
        d = np.hypot(v[:, 0], v[:, 1])
        scale = np.divide(r * rho, d, out=np.ones_like(d), where=d > 0)
        moved = t > 0                              # nodes outside keep exact coordinates
        nodes[moved, :2] = (cx, cy) + v[moved] * (t * scale + 1 - t)[moved, None]
        coords = [tuple(p) for p in nodes]
        quads = np.array([[nodes[n, :2] for n in (e[0], e[4], e[1], e[5], e[2], e[6], e[3], e[7])]
                          for e in elements[:n_plate]])
        area = np.sum(quads[..., 0] * np.roll(quads[..., 1], -1, 1)
                      - np.roll(quads[..., 0], -1, 1) * quads[..., 1], axis=1)
        if np.any(area <= 0):
            raise ValueError("pedestal mapping folds a plate element; change the mesh")
        i0, i1, j0, j1 = xh.index(cx - a), xh.index(cx + a), yh.index(cy - a), yh.index(cy + a)
        ring = ([(i, j0) for i in range(i0, i1)] + [(i1, j) for j in range(j0, j1)]
                + [(i, j1) for i in range(i1, i0, -1)] + [(i0, j) for j in range(j1, j0, -1)])
        base = [ids[(i, j, 0)] for i, j in ring]
        theta = np.arctan2(nodes[base, 1] - cy, nodes[base, 0] - cx)
        zp, n_ring = half_steps([0.0, ped_h]), len(base)
        cols = [base] + [[len(coords) + k * n_ring + p for p in range(n_ring)]
                         for k in range(len(zp) - 1)]
        coords += [(cx + r * math.cos(q), cy + r * math.sin(q), z) for z in zp[1:] for q in theta]
        pn = lambda p, k: cols[k][p % n_ring]  # noqa: E731
        elements += [(pn(p, k), pn(p + 2, k), pn(p + 2, k + 2), pn(p, k + 2), pn(p + 1, k),
                      pn(p + 2, k + 1), pn(p + 1, k + 2), pn(p, k + 1))
                     for k in range(0, len(zp) - 1, 2) for p in range(0, n_ring, 2)]
        arc = r * np.mod(np.roll(theta, -2) - theta, 2 * math.pi)[::2]
        w = np.zeros(n_ring)                  # quadratic-edge weights: L/6, 2L/3, L/6
        w[::2] += arc / 6 + np.roll(arc, 1) / 6
        w[1::2] += 2 * arc / 3
        x, y, one, zero = r * np.cos(theta), r * np.sin(theta), np.ones(n_ring), np.zeros(n_ring)
        rows = np.array([[one, zero, zero], [zero, one, zero], [zero, zero, one],
                         [zero, zero, y], [zero, zero, -x], [-y, x, zero]])  # (6, 3, n)
        amat = rows.transpose(0, 2, 1).reshape(6, -1)      # node-major (fx, fy, fz)
        dw = np.repeat(w, 3)
        f = dw * (amat.T @ np.linalg.solve((amat * dw) @ amat.T, patch.pedestal_load))
        nodal_f = {cols[-1][p]: tuple(f[3 * p:3 * p + 3]) for p in range(n_ring)}
    nodes = np.array(coords, dtype=float)
    # Exact planes: half_steps ends every span on its break, and the pedestal
    # map leaves edge nodes in place, so a node near an edge stays off the set.
    edge = {"x0": nodes[:, 0] == 0.0, "x1": nodes[:, 0] == patch.length,
            "y0": nodes[:, 1] == 0.0, "y1": nodes[:, 1] == yh[-1]}
    return Mesh(nodes, elements, n_plate,
                {k: np.flatnonzero(v).tolist() for k, v in edge.items()},
                {n: c * per for n, c in sorted(twelfths.items()) if c},
                n_girder, len(elements) - n_webs - n_girder, nodal_f)


def write_apdl(patch: DeckPatch, mesh: Mesh) -> str:
    """APDL text: SHELL281, one section per thickness, D/F loads, static (+ buckle)."""
    lines = ["/BATCH", "/PREP7", "ET,1,SHELL281", f"MP,EX,1,{patch.e_mpa!r}",
             f"MP,PRXY,1,{patch.nu!r}", "SECTYPE,1,SHELL", f"SECDATA,{patch.plate_t!r}",
             "SECTYPE,2,SHELL", f"SECDATA,{patch.web_t!r}"]
    if mesh.n_girder:
        lines += ["SECTYPE,3,SHELL", f"SECDATA,{patch.girder_t!r}"]
    if mesh.n_pedestal:
        lines += ["SECTYPE,4,SHELL", f"SECDATA,{patch.pedestal[4]!r}"]
    lines += ["TYPE,1", "MAT,1"]
    n_ped_start = len(mesh.elements) - mesh.n_pedestal
    n_girder_start = n_ped_start - mesh.n_girder
    starts = {0: 1, mesh.n_plate: 2, n_girder_start: 3, n_ped_start: 4}
    # Match the coordinate precision of the paired CalculiX deck.
    lines += [f"N,{i + 1},{_ccx_field(x)},{_ccx_field(y)},{_ccx_field(z)}"
              for i, (x, y, z) in enumerate(mesh.nodes)]
    for e, conn in enumerate(mesh.elements):
        if e in starts:
            lines.append(f"SECNUM,{starts[e]}")
        lines.append("EN," + ",".join(str(v) for v in (e + 1, *(n + 1 for n in conn))))
    lines += ["FINISH", "/SOLU", "ANTYPE,STATIC"]
    for edge, dofs in patch.supports.items():
        lines += [f"D,{n + 1},{_APDL_DOF[d]},0" for n in mesh.edge_nodes[edge] for d in dofs]
    lines += [f"F,{n + 1},FZ,{f!r}" for n, f in mesh.nodal_fz.items()]
    lines += [f"F,{n + 1},{c},{v!r}" for n, fv in mesh.nodal_f.items()
              for c, v in zip(("FX", "FY", "FZ"), fv) if v]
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
    n_ped_start = len(mesh.elements) - mesh.n_pedestal
    n_girder_start = n_ped_start - mesh.n_girder
    if n_girder_start > mesh.n_plate:
        w.add_element_set("WEBS", list(range(mesh.n_plate, n_girder_start)))
        w.add_shell_section("WEBS", "STEEL", patch.web_t)
    if mesh.n_girder:
        w.add_element_set("GIRDERS", list(range(n_girder_start, n_ped_start)))
        w.add_shell_section("GIRDERS", "STEEL", patch.girder_t)
    if mesh.n_pedestal:
        w.add_element_set("PEDESTAL", list(range(n_ped_start, len(mesh.elements))))
        w.add_shell_section("PEDESTAL", "STEEL", patch.pedestal[4])
    for k, n in enumerate(mesh.nodal_f):
        w.add_node_set(f"PED{k}", [n])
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
        for k, fv in enumerate(mesh.nodal_f.values()):
            w.add_load(f"PED{k}", "cload", 1.0, fv)
    return w.write(path)
