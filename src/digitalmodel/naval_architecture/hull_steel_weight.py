"""Structural steel take-off from supplied scantlings on a closed TriMesh.

Mesh coordinates and cut positions in metres, x forward, y port, z above
baseline. All reported centres use the weight register convention (LCG from
AP, TCG positive starboard). No strength check, outfit, machinery or houses.
"""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass
from math import fsum

import numpy as np
import shapely

from digitalmodel.common import validate

from .mesh_clipping import _clip_keep_below
from .mesh_geometry import _SNAP_REL, _face_area_vectors
from .mesh_validation import TriMesh
from .weight_control import RegisterItem, WeightRegister


@dataclass(frozen=True)
class Scantling:
    """One plate and one framing specification. Enter zero smear for plate only."""

    plate_mm: float
    smeared_mm: float | None = None
    stiffener_area_mm2: float | None = None

    def thicknesses(self, spacing_m: float) -> tuple[float, float]:
        plate = validate.positive("plate_mm", self.plate_mm)
        if (self.smeared_mm is None) == (self.stiffener_area_mm2 is None):
            raise ValueError("supply exactly one of smeared_mm and stiffener_area_mm2")
        if self.smeared_mm is not None:
            smear = validate.non_negative("smeared_mm", self.smeared_mm)
        else:
            area = validate.positive("stiffener_area_mm2", self.stiffener_area_mm2)
            smear = area / (1000 * spacing_m)
        return plate, smear


@dataclass(frozen=True)
class Allowances:
    """Uniform fractions. Openings remove plate only. Both additions use net steel."""

    openings: float
    brackets: float
    welds: float

    def __post_init__(self):
        for name in ("openings", "brackets", "welds"):
            value = validate.in_range(
                name, getattr(self, name), 0, 1, high_inclusive=False
            )
            object.__setattr__(self, name, value)


@dataclass(frozen=True)
class SteelWeight:
    """Gross surface area, net plate and framing weights, additions and centre."""

    area_m2: float
    plate_t: float
    stiffeners_t: float
    brackets_t: float
    welds_t: float
    lcg_m: float
    tcg_m: float
    vcg_m: float

    @property
    def weight_t(self) -> float:
        return self.plate_t + self.stiffeners_t + self.brackets_t + self.welds_t


def _sum(rows: Sequence[SteelWeight]) -> SteelWeight:
    mass = fsum(r.weight_t for r in rows)
    return SteelWeight(
        fsum(r.area_m2 for r in rows),
        fsum(r.plate_t for r in rows),
        fsum(r.stiffeners_t for r in rows),
        fsum(r.brackets_t for r in rows),
        fsum(r.welds_t for r in rows),
        fsum(r.weight_t * r.lcg_m for r in rows) / mass,
        fsum(r.weight_t * r.tcg_m for r in rows) / mass,
        fsum(r.weight_t * r.vcg_m for r in rows) / mass,
    )


@dataclass(frozen=True)
class HullSteel:
    elements: dict[str, tuple[SteelWeight, ...]]
    by_type: dict[str, SteelWeight]
    total: SteelWeight
    allowances: Allowances
    svg: str

    def to_register(self, revision: str = "A") -> WeightRegister:
        """One estimated point mass per type in the SWBS hull group."""
        return WeightRegister(
            "SWBS",
            tuple(
                RegisterItem(
                    f"hull-{kind}",
                    kind.replace("_", " "),
                    "100",
                    row.weight_t,
                    row.vcg_m,
                    row.lcg_m,
                    row.tcg_m,
                    revision=revision,
                )
                for kind, row in self.by_type.items()
            ),
        )


def _components(mesh: TriMesh) -> list[np.ndarray]:
    """Face index arrays of the vertex-connected shells of the mesh."""
    from scipy.sparse import coo_matrix
    from scipy.sparse.csgraph import connected_components

    faces = mesh.faces
    n = len(mesh.vertices)
    rows = np.repeat(faces[:, 0], 2)
    cols = faces[:, 1:].ravel()
    graph = coo_matrix((np.ones(len(rows)), (rows, cols)), shape=(n, n))
    _, labels = connected_components(graph, directed=False)
    face_labels = labels[faces[:, 0]]
    return [np.flatnonzero(face_labels == k) for k in np.unique(face_labels)]


def _section(
    mesh: TriMesh, axis: int, position: float, *, internal: bool = True
):
    """Cut every shell separately and union the regions, retaining holes and islands.

    Each closed component is assembled on its own, so shells that touch along
    a coincident face neither drop a component nor fill an opening between
    them. Returns None when the plane misses every shell interior and
    ``internal`` is False; an internal plate raises instead.
    """
    eps = _SNAP_REL * mesh.scale_diag
    if internal:
        near = np.abs(mesh.vertices[:, axis] - position) <= eps
        if near[mesh.faces].all(axis=1).any():
            raise ValueError("internal plate coincides with a hull face")
    regions = []
    for faces in _components(mesh):
        v, _, _, edges, _ = _clip_keep_below(
            mesh.vertices,
            mesh.faces[faces],
            np.zeros(len(faces), bool),
            np.eye(3)[axis],
            position,
            eps,
        )
        if len(edges):
            segments = np.delete(v[edges], axis, axis=2)
            region = shapely.build_area(shapely.multilinestrings(segments))
            if region.area > 0 and region.is_valid:
                regions.append(region)
    if regions:
        return shapely.union_all(regions)
    if internal:
        raise ValueError(f"no interior hull section at {'xyz'[axis]}={position} m")
    return None


Cut = tuple[float, Scantling]


def hull_steel_weight(
    mesh: TriMesh,
    *,
    x_ap_m: float,
    density_t_m3: float,
    bottom: Scantling,
    side: Scantling,
    deck: Scantling,
    frame_spacing_m: float,
    allowances: Allowances,
    decks: Sequence[Cut] = (),
    inner_bottom: Cut | None = None,
    transverse_bulkheads: Sequence[Cut] = (),
    longitudinal_bulkheads: Sequence[Cut] = (),
    face_zones: Sequence[str] | None = None,
) -> HullSteel:
    """Weigh the outer skin and full plane cuts (height, station or port offset / scantling).

    Supply a closed, outward TriMesh, centreline y=0. By default upward and
    downward faces closer to horizontal than vertical are deck and bottom,
    respectively. All others (including ends) are side. Override with one
    bottom/side/deck label per triangle for a known strake layout.

    Framing lies at the plate centroid. Its equivalent thickness is the
    supplied smear or the section area divided by the frame spacing. Plate
    intersections are lines of zero area. No automatic deductions or margins.
    """
    if not isinstance(mesh, TriMesh):
        raise TypeError("supply a closed, outward-oriented TriMesh")
    ap = validate.finite("x_ap_m", x_ap_m)
    rho = validate.positive("density_t_m3", density_t_m3)
    spacing = validate.positive("frame_spacing_m", frame_spacing_m)
    groups: dict[str, list[SteelWeight]] = {}

    def add(kind, thicknesses, area, centre):
        plate, smear = thicknesses
        unit = area * rho / 1000
        net, frames = unit * plate * (1 - allowances.openings), unit * smear
        base = validate.positive("net steel weight", net + frames)
        x, y, z = map(float, centre)
        groups.setdefault(kind, []).append(
            SteelWeight(
                area,
                net,
                frames,
                base * allowances.brackets,
                base * allowances.welds,
                x - ap,
                -y,
                z,
            )
        )

    vectors = _face_area_vectors(mesh.vertices, mesh.faces)
    areas = np.linalg.norm(vectors, axis=1)
    centres = mesh.vertices[mesh.faces].mean(axis=1)
    shell = {"bottom": bottom, "side": side, "deck": deck}
    if face_zones is None:
        horizontal = np.hypot(vectors[:, 0], vectors[:, 1])
        nz = vectors[:, 2]
        zones = np.select(
            [nz > horizontal, nz < -horizontal], ["deck", "bottom"], "side"
        )
    else:
        zones = np.asarray(face_zones)
        if zones.shape != areas.shape or not np.isin(zones, list(shell)).all():
            raise ValueError(
                "face_zones needs one bottom, side or deck label per triangle"
            )
    for kind, spec in shell.items():
        thicknesses = spec.thicknesses(spacing)
        selected = zones == kind
        if selected.any():
            a = areas[selected]
            add(
                kind,
                thicknesses,
                float(a.sum()),
                np.average(centres[selected], axis=0, weights=a),
            )

    positions: list[list[float]] = [[], [], []]
    for kind, axis, cuts in (
        ("inner_bottom", 2, () if inner_bottom is None else (inner_bottom,)),
        ("internal_deck", 2, decks),
        ("transverse_bulkhead", 0, transverse_bulkheads),
        ("longitudinal_bulkhead", 1, longitudinal_bulkheads),
    ):
        for value, spec in cuts:
            pos = validate.finite(kind, value)
            if any(
                abs(p - pos) <= _SNAP_REL * mesh.scale_diag for p in positions[axis]
            ):
                raise ValueError(f"duplicate plate plane for {kind}")
            positions[axis].append(pos)
            region = _section(mesh, axis, pos)
            centre = np.insert(region.centroid.coords[0], axis, pos)
            add(kind, spec.thicknesses(spacing), region.area, centre)

    elements = {kind: tuple(rows) for kind, rows in groups.items()}
    totals = {kind: _sum(rows) for kind, rows in elements.items()}
    drawing = _drawing(mesh, zones, positions)
    return HullSteel(
        elements, totals, _sum(tuple(totals.values())), allowances, drawing
    )


def _drawing(mesh: TriMesh, zones: np.ndarray, positions: list[list[float]]) -> str:
    """Project deck triangles and clip the layout lines to each view."""
    lo, hi = mesh.bounds
    mid = float((lo[0] + hi[0]) / 2)
    section = _section(mesh, 0, mid, internal=False)
    section_title = f"Midship section · x = {mid:g} m · port right"
    if section is None:
        section_title = f"Midship section · x = {mid:g} m · no hull section"
    deck_faces = mesh.faces[zones == "deck"]
    if not len(deck_faces):
        raise ValueError(
            "no deck faces for plan view, specify deck triangles in face_zones"
        )
    projected = shapely.polygons(mesh.vertices[deck_faces, :2])
    plan = shapely.union_all(projected[shapely.area(projected) > 0])
    if plan.area <= 0:
        raise ValueError("deck projection has zero area")
    xs, ys, zs = positions
    svg = [
        '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 600">',
        '<rect width="900" height="600" fill="white"/>',
        '<g font-family="sans-serif" font-size="17" fill="#17354a">',
    ]
    for top, title, region, vertical, horizontal in (
        (0, section_title, section, ys, zs),
        (300, "Deck plan · forward right · port up", plan, xs, ys),
    ):
        svg.append(f'<text x="36" y="{top + 30}">{title}</text>')
        if region is None:
            continue
        left, low, right, high = region.bounds
        scale = min(820 / (right - left), 220 / (high - low))

        cx, cy = (left + right) / 2, (low + high) / 2

        def path(geometry):
            commands = []
            for part in shapely.get_parts(geometry):
                if part.geom_type != "LineString" or part.is_empty:
                    continue
                points = [
                    f"{450 + (x - cx) * scale:.3f},{top + 165 - (y - cy) * scale:.3f}"
                    for x, y in part.coords
                ]
                commands.append("M" + " L".join(points))
            return " ".join(commands)

        lines = [((x, low), (x, high)) for x in vertical]
        lines.extend(((left, y), (right, y)) for y in horizontal)
        outline = path(region.boundary)
        svg.append(
            f'<path d="{outline}" stroke="#17354a" stroke-width="2" '
            'fill="#e6f2f5" fill-rule="evenodd"/>'
        )
        for line in lines:
            d = path(region.intersection(shapely.LineString(line)))
            if d:
                svg.append(f'<path d="{d}" stroke="#b54d17" stroke-width="2"/>')
    return "\n".join([*svg, "</g></svg>"])
