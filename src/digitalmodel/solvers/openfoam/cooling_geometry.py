# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Parametric cooling geometry with named faces and regions (issue #4829).

Builders for a straight-fin cold plate, a plate-fin heat sink in a duct, a rack
row and a data hall with a raised floor and optional cold-aisle containment.
Every region is a union of axis-aligned boxes in metres, painted onto the
rectilinear grid formed by all box edges. Each region's surface is made of
the cell faces between that region and anything else, so the surface is
closed and the normals point outward by construction. :func:`check_assembly`
verifies this independently: every edge is used once in each direction, and
the divergence-theorem volume equals the cell volume.

Face names: ``inlet``, ``outlet``, ``heated``, ``symmetry``, ``wall`` and
``<region>_to_<other>`` for interfaces. Racks are black boxes, so the room
air has ``rackNN_outlet`` on each rack front (air leaves the room into the
rack) and ``rackNN_inlet`` on each rack back.

Output: :func:`write_stl` writes one ASCII STL per region with one ``solid``
per face name, which is what snappyHexMesh and ``surfaceFeatureExtract`` read.

Dimensions of the two presets come from the run records:
``docs/domains/cfd/runs/ht-03-micro-channel`` (Qu and Mudawar 2002, Table 1)
and ``docs/domains/cfd/runs/ht-04-plate-fin`` (Ventola et al. 2016).
"""

from __future__ import annotations

from bisect import bisect_left
from collections import Counter, defaultdict
from collections.abc import Callable, Iterable, Sequence
from dataclasses import dataclass, field
import math
from pathlib import Path

Vec = tuple[float, float, float]
_ROUND = 12  # metres rounded to 1e-12 m when merging grid coordinates


class GeometryError(ValueError):
    """Inputs are inconsistent or a geometry check failed."""


@dataclass(frozen=True)
class Box:
    lo: Vec
    hi: Vec

    def __post_init__(self) -> None:
        if not all(a < b for a, b in zip(self.lo, self.hi)):
            raise GeometryError(f"box needs lo < hi on every axis: {self}")

    def contains(self, p: Vec) -> bool:
        return all(a < x < b for a, x, b in zip(self.lo, p, self.hi))


# (region of the face, axis 0..2, side +1/-1, face centre) -> name or None
FaceRule = Callable[[str, int, int, Vec], "str | None"]


@dataclass
class Assembly:
    """Regions painted in order; a later layer overrides an earlier one, and ``None`` cuts a void."""

    name: str
    layers: list[tuple[str | None, list[Box]]]
    rules: list[FaceRule] = field(default_factory=list)
    extra_coords: tuple[Sequence[float], Sequence[float], Sequence[float]] = (
        (),
        (),
        (),
    )
    max_extent_m: float = 1.0e3

    def grid(self) -> tuple[list[float], list[float], list[float]]:
        axes: list[set[float]] = [set(), set(), set()]
        for _, boxes in self.layers:
            for b in boxes:
                for a in range(3):
                    axes[a].update((round(b.lo[a], _ROUND), round(b.hi[a], _ROUND)))
        for a in range(3):
            axes[a].update(round(c, _ROUND) for c in self.extra_coords[a])
        return tuple(sorted(s) for s in axes)  # type: ignore[return-value]

    def cells(
        self,
    ) -> tuple[
        tuple[list[float], list[float], list[float]], dict[tuple[int, int, int], str]
    ]:
        xs, ys, zs = self.grid()
        out: dict[tuple[int, int, int], str] = {}
        for region, boxes in self.layers:
            for b in boxes:
                for i in range(
                    bisect_left(xs, round(b.lo[0], _ROUND)),
                    bisect_left(xs, round(b.hi[0], _ROUND)),
                ):
                    for j in range(
                        bisect_left(ys, round(b.lo[1], _ROUND)),
                        bisect_left(ys, round(b.hi[1], _ROUND)),
                    ):
                        for k in range(
                            bisect_left(zs, round(b.lo[2], _ROUND)),
                            bisect_left(zs, round(b.hi[2], _ROUND)),
                        ):
                            if region is None:
                                out.pop((i, j, k), None)
                            else:
                                out[(i, j, k)] = region
        return (xs, ys, zs), out


@dataclass(frozen=True)
class Quad:
    region: str
    patch: str
    corners: tuple[
        tuple[int, int, int], ...
    ]  # grid indices, counter-clockwise seen from outside
    area: float


@dataclass(frozen=True)
class RegionSurface:
    region: str
    quads: tuple[Quad, ...]
    coords: tuple[list[float], list[float], list[float]]

    def point(self, idx: tuple[int, int, int]) -> Vec:
        return (self.coords[0][idx[0]], self.coords[1][idx[1]], self.coords[2][idx[2]])

    def patch_areas(self) -> dict[str, float]:
        areas: dict[str, float] = defaultdict(float)
        for q in self.quads:
            areas[q.patch] += q.area
        return dict(areas)

    def triangles(self) -> Iterable[tuple[str, Vec, Vec, Vec]]:
        for q in self.quads:
            p = [self.point(c) for c in q.corners]
            yield q.patch, p[0], p[1], p[2]
            yield q.patch, p[0], p[2], p[3]


def surfaces(asm: Assembly) -> dict[str, RegionSurface]:
    coords, cells = asm.cells()
    quads: dict[str, list[Quad]] = defaultdict(list)
    for (i, j, k), region in cells.items():
        idx = (i, j, k)
        for axis in range(3):
            for side in (1, -1):
                nb = list(idx)
                nb[axis] += side
                other = cells.get(tuple(nb))  # type: ignore[arg-type]
                if other == region:
                    continue
                b, c = (axis + 1) % 3, (axis + 2) % 3
                plane = idx[axis] + (1 if side > 0 else 0)
                corners = []
                for db, dc in ((0, 0), (1, 0), (1, 1), (0, 1)):
                    v = [0, 0, 0]
                    v[axis], v[b], v[c] = plane, idx[b] + db, idx[c] + dc
                    corners.append(tuple(v))
                if side < 0:
                    corners.reverse()
                centre = [0.0, 0.0, 0.0]
                centre[axis] = coords[axis][plane]
                for ax in (b, c):
                    centre[ax] = 0.5 * (coords[ax][idx[ax]] + coords[ax][idx[ax] + 1])
                area = (coords[b][idx[b] + 1] - coords[b][idx[b]]) * (
                    coords[c][idx[c] + 1] - coords[c][idx[c]]
                )
                patch = _name(asm, region, other, axis, side, tuple(centre))  # type: ignore[arg-type]
                quads[region].append(Quad(region, patch, tuple(corners), area))
    return {r: RegionSurface(r, tuple(q), coords) for r, q in quads.items()}


def _name(
    asm: Assembly, region: str, other: str | None, axis: int, side: int, centre: Vec
) -> str:
    if other is not None:
        return f"{region}_to_{other}"
    for rule in asm.rules:
        name = rule(region, axis, side, centre)
        if name:
            return name
    return "wall"


def cell_volumes(asm: Assembly) -> dict[str, float]:
    (xs, ys, zs), cells = asm.cells()
    vol: dict[str, float] = defaultdict(float)
    for (i, j, k), region in cells.items():
        vol[region] += (xs[i + 1] - xs[i]) * (ys[j + 1] - ys[j]) * (zs[k + 1] - zs[k])
    return dict(vol)


def enclosed_volume(surface: RegionSurface) -> float:
    """Divergence-theorem volume; positive only when the normals point outward."""
    total = 0.0
    for _, a, b, c in surface.triangles():
        total += (
            a[0] * (b[1] * c[2] - b[2] * c[1])
            - a[1] * (b[0] * c[2] - b[2] * c[0])
            + a[2] * (b[0] * c[1] - b[1] * c[0])
        )
    return total / 6.0


def is_closed(surface: RegionSurface) -> bool:
    """Every edge is used exactly once in each direction (closed, consistently oriented, manifold)."""
    edges: Counter[tuple] = Counter()
    for q in surface.quads:
        for n in range(4):
            edges[(q.corners[n], q.corners[(n + 1) % 4])] += 1
    return all(count == 1 and edges.get((v, u)) == 1 for (u, v), count in edges.items())


def thinnest(asm: Assembly, region: str) -> tuple[float, float]:
    """Smallest wall thickness of a region, and smallest gap between two parts of it, along any axis."""
    coords, cells = asm.cells()
    t_min = g_min = math.inf
    for axis in range(3):
        b, c = (axis + 1) % 3, (axis + 2) % 3
        lines: dict[tuple[int, int], list[int]] = defaultdict(list)
        for idx, r in cells.items():
            if r == region:
                lines[(idx[b], idx[c])].append(idx[axis])
        x = coords[axis]
        for members in lines.values():
            members.sort()
            runs = [[members[0], members[0]]]
            for m in members[1:]:
                if m == runs[-1][1] + 1:
                    runs[-1][1] = m
                else:
                    runs.append([m, m])
            for lo, hi in runs:
                t_min = min(t_min, x[hi + 1] - x[lo])
            for (_, hi), (lo, _) in zip(runs, runs[1:]):
                g_min = min(g_min, x[lo] - x[hi + 1])
    return t_min, g_min


@dataclass(frozen=True)
class RegionReport:
    region: str
    closed: bool
    cell_volume_m3: float
    enclosed_volume_m3: float
    thickness_min_m: float
    gap_min_m: float
    patch_areas_m2: dict[str, float]


def check_assembly(
    asm: Assembly,
    expected_volume_m3: dict[str, float] | None = None,
    rel_tol: float = 1e-9,
) -> dict[str, RegionReport]:
    """Closed surface, outward normals, units, thinnest wall and gap, and volume against a closed form."""
    xs, ys, zs = asm.grid()
    extent = max(xs[-1] - xs[0], ys[-1] - ys[0], zs[-1] - zs[0])
    if not 0 < extent <= asm.max_extent_m:
        raise GeometryError(
            f"{asm.name}: extent {extent:g} m is outside 0 to {asm.max_extent_m:g} m; inputs must be in metres"
        )
    vols = cell_volumes(asm)
    reports = {}
    for region, surf in surfaces(asm).items():
        closed = is_closed(surf)
        enclosed = enclosed_volume(surf)
        if not closed:
            raise GeometryError(
                f"{asm.name}/{region}: surface is not closed and manifold"
            )
        if not math.isclose(enclosed, vols[region], rel_tol=1e-9):
            raise GeometryError(
                f"{asm.name}/{region}: normals not outward (volume {enclosed:g} vs {vols[region]:g})"
            )
        t, g = thinnest(asm, region)
        reports[region] = RegionReport(
            region, closed, vols[region], enclosed, t, g, surf.patch_areas()
        )
    for region, expected in (expected_volume_m3 or {}).items():
        if not math.isclose(vols.get(region, 0.0), expected, rel_tol=rel_tol):
            raise GeometryError(
                f"{asm.name}/{region}: volume {vols.get(region, 0.0):g} m3 differs from {expected:g} m3"
            )
    return reports


def write_stl(asm: Assembly, directory: Path | str) -> list[Path]:
    """One ASCII STL per region, one ``solid`` per face name, coordinates in metres."""
    out_dir = Path(directory)
    out_dir.mkdir(parents=True, exist_ok=True)
    paths = []
    for region, surf in sorted(surfaces(asm).items()):
        by_patch: dict[str, list[tuple[Vec, Vec, Vec]]] = defaultdict(list)
        for patch, a, b, c in surf.triangles():
            by_patch[patch].append((a, b, c))
        lines = []
        for patch in sorted(by_patch):
            lines.append(f"solid {patch}")
            for a, b, c in by_patch[patch]:
                u = [b[i] - a[i] for i in range(3)]
                v = [c[i] - a[i] for i in range(3)]
                n = (
                    u[1] * v[2] - u[2] * v[1],
                    u[2] * v[0] - u[0] * v[2],
                    u[0] * v[1] - u[1] * v[0],
                )
                norm = math.sqrt(sum(x * x for x in n)) or 1.0
                lines.append(
                    f"  facet normal {n[0] / norm:.6g} {n[1] / norm:.6g} {n[2] / norm:.6g}"
                )
                lines.append("    outer loop")
                lines += [
                    f"      vertex {p[0]:.9g} {p[1]:.9g} {p[2]:.9g}" for p in (a, b, c)
                ]
                lines.append("    endloop")
                lines.append("  endfacet")
            lines.append(f"endsolid {patch}")
        path = out_dir / f"{asm.name}-{region}.stl"
        path.write_text("\n".join(lines) + "\n", encoding="ascii")
        paths.append(path)
    return paths


def _plane(
    region: str, axis: int, side: int, value: float, name: str, tol: float = 1e-12
) -> FaceRule:
    def rule(r: str, a: int, s: int, centre: Vec) -> str | None:
        return (
            name
            if r == region and a == axis and s == side and abs(centre[a] - value) <= tol
            else None
        )

    return rule


def _positive(*values: float) -> None:
    if not all(math.isfinite(v) and v > 0 for v in values):
        raise GeometryError(f"dimensions must be positive and finite: {values}")


# --------------------------------------------------------------------------- builders


def straight_fin_cold_plate(
    *,
    n_channels: int,
    channel_width: float,
    wall_width: float,
    channel_height: float,
    base_height: float,
    length: float,
    cover_height: float = 0.0,
    slots: Sequence[tuple[float, float, float]] = (),
    heater: tuple[float, float, float, float] | None = None,
    solid: str = "copper",
    fluid: str = "water",
    cover: str = "cover",
    name: str = "cold-plate",
) -> Assembly:
    """Block with ``n_channels`` open-top channels (end walls on both sides) closed by a cover.

    Flow is along x from 0 (``inlet``) to ``length`` (``outlet``). ``slots`` are
    full-width voids cut up from the bottom: (x centre, width along x, height).
    ``heater`` (x0, x1, y0, y1) limits ``heated`` on the bottom face; default:
    the whole bottom. Without a cover the channel tops are ``wall``.
    """
    _positive(channel_width, wall_width, channel_height, base_height, length)
    if n_channels < 1:
        raise GeometryError("need at least one channel")
    width = n_channels * channel_width + (n_channels + 1) * wall_width
    top = base_height + channel_height
    channels = [
        Box(
            (0.0, wall_width + i * (channel_width + wall_width), base_height),
            (length, (i + 1) * (channel_width + wall_width), top),
        )
        for i in range(n_channels)
    ]
    layers: list[tuple[str | None, list[Box]]] = [
        (solid, [Box((0.0, 0.0, 0.0), (length, width, top))])
    ]
    voids = []
    for xc, w, h in slots:
        _positive(w, h)
        if not (0 < xc - w / 2 and xc + w / 2 < length and h < base_height):
            raise GeometryError(f"slot at x={xc} does not fit inside the base")
        voids.append(Box((xc - w / 2, 0.0, 0.0), (xc + w / 2, width, h)))
    if voids:
        layers.append((None, voids))
    layers.append((fluid, channels))
    if cover_height > 0:
        layers.append(
            (cover, [Box((0.0, 0.0, top), (length, width, top + cover_height))])
        )
    x0, x1, y0, y1 = heater if heater else (0.0, length, 0.0, width)

    def heated(r: str, a: int, s: int, c: Vec) -> str | None:
        on_bottom = r == solid and a == 2 and s < 0 and abs(c[2]) < 1e-12
        return "heated" if on_bottom and x0 < c[0] < x1 and y0 < c[1] < y1 else None

    rules = [
        _plane(fluid, 0, -1, 0.0, "inlet"),
        _plane(fluid, 0, 1, length, "outlet"),
        heated,
    ]
    extra = ((x0, x1), (y0, y1), ())
    return Assembly(name, layers, rules, extra, max_extent_m=1.0)


def qu_mudawar_2002() -> Assembly:
    """21-channel copper micro-channel block of Qu and Mudawar (2002), Table 1, as in HT-03.

    Channels 231 um x 713 um, walls 236 um (HT-03 models half of one, 118 um),
    44.764 mm long, 5.637 mm of copper under the channels, 12.7 mm polycarbonate
    cover, three 1.6 mm slots 3.175 mm high at 11.588 mm pitch from x = 5 mm.
    """
    return straight_fin_cold_plate(
        n_channels=21,
        channel_width=231e-6,
        wall_width=236e-6,
        channel_height=713e-6,
        base_height=5.637e-3,
        length=44.764e-3,
        cover_height=12.7e-3,
        slots=[(5e-3 + 11.588e-3 * (i + 0.5), 1.6e-3, 3.175e-3) for i in range(3)],
        name="qu-mudawar-2002",
    )


def plate_fin_heat_sink(
    *,
    length: float,
    width: float,
    base_thickness: float,
    n_fins: int,
    fin_height: float,
    fin_thickness: float,
    duct_width: float,
    duct_height: float,
    upstream: float,
    downstream: float,
    heater: tuple[float, float] | None = None,
    half: bool = False,
    solid: str = "sink",
    fluid: str = "air",
    name: str = "plate-fin",
) -> Assembly:
    """Heat sink let into the floor of a duct: base below the floor, fins in the air.

    Flow along x; the sink spans 0..length and is centred on y = 0. The duct
    floor is at z = base_thickness. ``heater`` (size along x, size along y) is a
    centred ``heated`` patch on the base bottom. ``half`` keeps y >= 0 and names
    the cut ``symmetry``.
    """
    _positive(
        length,
        width,
        base_thickness,
        fin_height,
        fin_thickness,
        duct_width,
        duct_height,
    )
    if n_fins < 2:
        raise GeometryError("need at least two fins")
    gap = (width - n_fins * fin_thickness) / (n_fins - 1)
    if gap <= 0 or duct_width <= width or upstream < 0 or downstream < 0:
        raise GeometryError(
            "fins do not fit the base, or the sink does not fit the duct"
        )
    tb = base_thickness
    y0 = -width / 2
    sink = [Box((0.0, y0, 0.0), (length, -y0, tb))]
    sink += [
        Box(
            (0.0, y0 + i * (fin_thickness + gap), tb),
            (length, y0 + i * (fin_thickness + gap) + fin_thickness, tb + fin_height),
        )
        for i in range(n_fins)
    ]
    air = Box(
        (-upstream, -duct_width / 2, tb),
        (length + downstream, duct_width / 2, tb + duct_height),
    )

    def clip(b: Box) -> Box | None:
        if not half:
            return b
        if b.hi[1] <= 0:
            return None
        return Box((b.lo[0], max(b.lo[1], 0.0), b.lo[2]), b.hi)

    sink_boxes = [c for c in map(clip, sink) if c]
    layers: list[tuple[str | None, list[Box]]] = [
        (fluid, [clip(air)]),
        (solid, sink_boxes),
    ]  # type: ignore[list-item]
    hx, hy = heater if heater else (length, width)
    hx0, hx1, hy0, hy1 = (length - hx) / 2, (length + hx) / 2, -hy / 2, hy / 2

    def heated(r: str, a: int, s: int, c: Vec) -> str | None:
        on_bottom = r == solid and a == 2 and s < 0 and abs(c[2]) < 1e-12
        return "heated" if on_bottom and hx0 < c[0] < hx1 and hy0 < c[1] < hy1 else None

    rules = [
        _plane(fluid, 0, -1, -upstream, "inlet"),
        _plane(fluid, 0, 1, length + downstream, "outlet"),
        heated,
    ]
    if half:
        rules.append(
            lambda r, a, s, c: (
                "symmetry" if a == 1 and s < 0 and abs(c[1]) < 1e-12 else None
            )
        )
    extra = ((hx0, hx1), tuple(v for v in (hy0, hy1) if not half or v > 0) or (), ())
    return Assembly(name, layers, rules, extra, max_extent_m=10.0)


def ventola_2016(half: bool = False) -> Assembly:
    """14-fin heat sink of Ventola et al. (2016) in its 74.7 x 130.7 mm duct, as in HT-04.

    Base 57.2 x 41.4 x 8.400 mm; fins 21.8 mm high, 1.000 mm thick (gap 2.108 mm);
    heated patch 1.555 cm2 (15.1 x 10.3 mm); duct 3 L upstream and 6 L downstream.
    """
    length, gap, tf = 57.2e-3, (41.4e-3 - 14 * 1.0e-3) / 13, 1.0e-3
    src_y = 2 * (1.5 * gap + 2 * tf)
    return plate_fin_heat_sink(
        length=length,
        width=41.4e-3,
        base_thickness=8.4e-3,
        n_fins=14,
        fin_height=21.8e-3,
        fin_thickness=tf,
        duct_width=74.7e-3,
        duct_height=130.7e-3,
        upstream=3 * length,
        downstream=6 * length,
        heater=(1.555e-4 / src_y, src_y),
        half=half,
        name="ventola-2016",
    )


def rack_row(
    *,
    n_racks: int,
    rack_width: float,
    rack_depth: float,
    rack_height: float,
    room_length: float,
    room_depth: float,
    room_height: float,
    row_x0: float,
    row_y0: float,
    gap: float = 0.0,
    region: str = "air",
    first: int = 1,
    name: str = "rack-row",
) -> Assembly:
    """Room air around a row of black-box racks; rack fronts face -y.

    Each rack is a void with ``rackNN_outlet`` on its front (room air leaves into
    the rack), ``rackNN_inlet`` on its back and ``rackNN_wall`` on the other faces.
    """
    boxes = _rack_boxes(
        n_racks, rack_width, rack_depth, rack_height, row_x0, row_y0, gap
    )
    room = Box((0.0, 0.0, 0.0), (room_length, room_depth, room_height))
    if not all(_inside(b, room) for b in boxes):
        raise GeometryError("rack row does not fit in the room")
    return Assembly(
        name,
        [(region, [room]), (None, boxes)],
        _rack_rules(region, boxes, first, front_minus_y=True),
        max_extent_m=200.0,
    )


def _rack_boxes(
    n: int, w: float, d: float, h: float, x0: float, y0: float, gap: float
) -> list[Box]:
    _positive(w, d, h)
    if n < 1 or gap < 0:
        raise GeometryError("need at least one rack and a non-negative gap")
    return [
        Box((x0 + i * (w + gap), y0, 0.0), (x0 + i * (w + gap) + w, y0 + d, h))
        for i in range(n)
    ]


def _inside(b: Box, outer: Box) -> bool:
    return all(
        o_lo <= lo and hi <= o_hi
        for o_lo, lo, hi, o_hi in zip(outer.lo, b.lo, b.hi, outer.hi)
    )


def _rack_rules(
    region: str, boxes: list[Box], first: int, front_minus_y: bool, z0: float = 0.0
) -> list[FaceRule]:
    def rule(r: str, a: int, s: int, c: Vec) -> str | None:
        if r != region:
            return None
        for n, b in enumerate(boxes, start=first):
            touching = [
                abs(c[ax] - (b.hi[ax] if s < 0 else b.lo[ax])) < 1e-12
                if ax == a
                else b.lo[ax] < c[ax] < b.hi[ax]
                for ax in range(3)
            ]
            if all(touching):
                front = (a == 1) and ((s > 0) == front_minus_y)
                back = (a == 1) and not front
                return f"rack{n:02d}_" + (
                    "outlet" if front else "inlet" if back else "wall"
                )
        return None

    return [rule]


def data_hall(
    *,
    hall_length: float,
    hall_width: float,
    hall_height: float,
    plenum_height: float,
    floor_thickness: float,
    racks_per_row: int,
    rack_width: float,
    rack_depth: float,
    rack_height: float,
    cold_aisle: float,
    row_x0: float,
    pair_y0: float,
    containment: bool = False,
    panel_thickness: float = 0.01,
    name: str = "hall",
) -> Assembly:
    """Raised-floor hall with one pair of rack rows facing a cold aisle.

    Regions ``plenum`` (under the floor) and ``room``. The floor slab is a void
    except over the cold aisle, where plenum and room meet through the tiles
    (``room_to_plenum``). The plenum wall at x = 0 is ``inlet`` (cooler supply);
    the ceiling is ``outlet``. ``containment`` adds a roof on the rack tops over
    both rows and the aisle, and end doors across both rows, named ``containment``.
    """
    _positive(
        hall_length, hall_width, hall_height, plenum_height, floor_thickness, cold_aisle
    )
    zf = plenum_height + floor_thickness
    row_len = racks_per_row * rack_width
    aisle_y0, aisle_y1 = pair_y0 + rack_depth, pair_y0 + rack_depth + cold_aisle

    def lift(bs: list[Box]) -> list[Box]:
        return [
            Box((b.lo[0], b.lo[1], b.lo[2] + zf), (b.hi[0], b.hi[1], b.hi[2] + zf))
            for b in bs
        ]

    row_a = lift(
        _rack_boxes(
            racks_per_row, rack_width, rack_depth, rack_height, row_x0, pair_y0, 0.0
        )
    )
    row_b = lift(
        _rack_boxes(
            racks_per_row, rack_width, rack_depth, rack_height, row_x0, aisle_y1, 0.0
        )
    )
    if (
        row_x0 <= 0
        or row_x0 + row_len >= hall_length
        or pair_y0 <= 0
        or aisle_y1 + rack_depth >= hall_width
    ):
        raise GeometryError("rack rows do not fit in the hall with a clear border")
    if rack_height + (panel_thickness if containment else 0.0) >= hall_height:
        raise GeometryError("racks do not fit under the ceiling")
    layers: list[tuple[str | None, list[Box]]] = [
        ("plenum", [Box((0.0, 0.0, 0.0), (hall_length, hall_width, plenum_height))]),
        (
            "room",
            [
                Box(
                    (0.0, 0.0, plenum_height),
                    (hall_length, hall_width, zf + hall_height),
                )
            ],
        ),
        (None, [Box((0.0, 0.0, plenum_height), (hall_length, hall_width, zf))]),
        (
            "room",
            [Box((row_x0, aisle_y0, plenum_height), (row_x0 + row_len, aisle_y1, zf))],
        ),
        (None, row_a + row_b),
    ]
    panels: list[Box] = []
    if containment:
        top = zf + rack_height
        t = panel_thickness
        # Roof and doors span both rows to the rack backs: a panel that stopped at the
        # aisle edge would touch the room air only along an edge (non-manifold).
        y_lo, y_hi = pair_y0, aisle_y1 + rack_depth
        panels = [
            Box((row_x0, y_lo, top), (row_x0 + row_len, y_hi, top + t)),
            Box((row_x0 - t, y_lo, zf), (row_x0, y_hi, top + t)),
            Box((row_x0 + row_len, y_lo, zf), (row_x0 + row_len + t, y_hi, top + t)),
        ]
        layers.append((None, panels))
    rules = _rack_rules("room", row_a, 1, front_minus_y=False) + _rack_rules(
        "room", row_b, racks_per_row + 1, front_minus_y=True
    )

    def panel_rule(r: str, a: int, s: int, c: Vec) -> str | None:
        for b in panels:
            if all(
                (abs(c[ax] - (b.hi[ax] if s < 0 else b.lo[ax])) < 1e-12)
                if ax == a
                else (b.lo[ax] < c[ax] < b.hi[ax])
                for ax in range(3)
            ):
                return "containment"
        return None

    rules += [
        panel_rule,
        _plane("plenum", 0, -1, 0.0, "inlet"),
        _plane("room", 2, 1, zf + hall_height, "outlet"),
    ]
    return Assembly(name, layers, rules, max_extent_m=500.0)
