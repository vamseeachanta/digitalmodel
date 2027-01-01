#!/usr/bin/env python3
"""
ABOUTME: Multi-region hull ingestion (#2023): appendages that INTERPENETRATE
the hull are carried to the mesher as separate closed STL regions, and this
module places them on the hull's frame, gates each on its own closure, and
emits one STL per region. Measuring the set is ``region_report``.

WHY SEPARATE REGIONS AND NOT ONE SURFACE
----------------------------------------
A client rudder and propeller boss arrive as their own closed bodies that
overlap the hull. Concatenating the three triangle soups is not a union; it is
a soup with hundreds of NON-MANIFOLD edges where one body's skin passes through
another's, and the whole ingestion lane exists to refuse exactly that.

The boolean union that WOULD produce one clean surface needs a CAD kernel
operation on tessellated geometry -- slow, fragile on near-tangential
intersections, and capable of returning a plausible surface that has quietly
lost a fillet. snappyHexMesh does not need it. It performs a per-surface
inside/outside test and forms the union implicitly, provided that

  * every surface is INDIVIDUALLY closed, and
  * ``locationInMesh`` lies outside all of them.

So the design is: keep them separate, gate each one on its own closure, and
verify the two premises above rather than assume them.

WHAT THE HULL'S CAP HAS TO DO WITH THIS
---------------------------------------
Nothing, and that is the point. ``hull_cap`` closes a hull surface that stops
at deck level. The appendages are already closed, so capping them would either
be a no-op or would add a lid across a real opening that is not there. Capping
is a HULL step and is applied to the hull region only.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from pathlib import Path, PureWindowsPath
from typing import (
    TYPE_CHECKING,
    Dict,
    List,
    Mapping,
    Optional,
    Sequence,
    Tuple,
)

import numpy as np

from digitalmodel.common import validate
from digitalmodel.naval_architecture.kcs_geometry import (
    SurfaceCheck,
    _storage_roundoff,
    _triangle_area,
    check_surface,
    enclosed_volume,
    orient_consistently,
    write_stl,
)
from digitalmodel.naval_architecture.region_report import region_set
from digitalmodel.naval_architecture.solid_occlusion import (
    DEFAULT_SUBDIVISION_DEPTH,
)

if TYPE_CHECKING:  # pragma: no cover - annotations only
    from digitalmodel.naval_architecture.hull_ingest import HullTransform

__all__ = [
    "APPENDAGE",
    "HULL",
    "PreparedRegion",
    "ingest_appendages",
    "prepare_appendage",
    "region_set",
    "write_region_stls",
]

Vec3 = Tuple[float, float, float]
Tri = Tuple[Vec3, Vec3, Vec3]

HULL = "hull"
APPENDAGE = "appendage"


@dataclass(frozen=True)
class PreparedRegion:
    """One closed body, already in the hull's placed frame."""

    name: str
    role: str
    triangles: Tuple[Tri, ...]
    check: SurfaceCheck
    stl_file: str = ""

    @property
    def watertight(self) -> bool:
        return self.check.closed

    @property
    def bounds(self) -> Tuple[Vec3, Vec3]:
        return _bounds(self.triangles)


def prepare_appendage(
    name: str,
    triangles: Sequence[Tri],
    *,
    scale_to_m: float,
    forward: str,
    offset: Vec3,
    weld_tolerance: float,
    force: bool = False,
) -> PreparedRegion:
    """Place ONE appendage in the hull's frame and gate it on closure.

    The placement is the hull's, not its own. An appendage inferred
    independently would be scaled by its own longest dimension, rotated onto
    its own principal axis and translated onto its own keel -- three
    inferences that are individually reasonable and jointly put a rudder
    somewhere amidships. Only the hull's decision is used, which is why this
    takes the components rather than re-deriving them.

    Accepted domain: a non-empty sequence (or array) of triangles, each
    three vertices of three finite real coordinates, NumPy integer and float
    types included; a positive finite ``scale_to_m``; a finite non-negative
    ``weld_tolerance``; a finite three-component ``offset``. Booleans,
    masked entries, NaN, infinities, None, complex, time values and text are
    refused by ``digitalmodel.common.validate``. A closed body must also
    enclose volume distinguishable from source rounding, arithmetic
    roundoff and welding movement. Supply coordinates in their original
    precision so that the rounding allowance can be scaled into metres.
    Supply a nonblank single file stem without a colon as the region name,
    a signed x or y axis and a boolean ``force`` flag.

    Each closed edge-connected component must enclose measurable volume at
    float32 render-mesh precision. Closed components within one appendage
    require non-overlapping box interiors. This can exclude separate shapes
    with overlapping bounds until cavity containment is supported.

    ``force`` mirrors the hull gate: an appendage that is not closed is
    refused, because snappyHexMesh's inside/outside test on an open surface
    silently keeps the interior.
    """
    from scipy.cluster.hierarchy import DisjointSet

    # Imported here, not at module scope: ``hull_ingest`` imports this module,
    # so a top-level import would close the cycle.
    from digitalmodel.naval_architecture import hull_ingest  # noqa: PLC0415

    if (
        not isinstance(name, str)
        or not name.strip()
        or ":" in name
        or Path(name).name != name
    ):
        raise ValueError("appendage name must be a single file stem without a colon")
    if not isinstance(forward, str):
        raise TypeError("forward must be a signed x or y axis")
    if not isinstance(force, bool):
        raise TypeError("force must be a boolean")
    if not hasattr(triangles, "shape"):  # keep an array, and any mask, whole
        triangles = list(triangles)
    if len(triangles) == 0:
        raise hull_ingest.HullIngestError(f"appendage {name!r} has no triangles")
    coords = validate.finite_values(f"appendage {name!r} coordinates", triangles)
    if coords.ndim != 3 or coords.shape[1:] != (3, 3):
        raise ValueError(
            f"appendage {name!r} coordinates: expected triangles of three "
            f"(x, y, z) vertices, got shape {coords.shape}"
        )
    scale_to_m = validate.positive("scale_to_m", scale_to_m)
    weld_tolerance = validate.non_negative("weld_tolerance", weld_tolerance)
    shift = validate.finite_values("offset", offset)
    if shift.shape != (3,):
        raise ValueError(f"offset: expected (x, y, z), got shape {shift.shape}")
    offset = (float(shift[0]), float(shift[1]), float(shift[2]))
    tris = [tuple(map(tuple, face)) for face in (coords * scale_to_m).tolist()]
    welded = hull_ingest.weld_vertices(tris, weld_tolerance)
    # Keep movement aligned with surviving faces. Rotation preserves distances.
    kept = []
    movements = []
    for source, original, face in zip(triangles, tris, welded):
        if _triangle_area(*face) > 0.0:
            kept.append(face)
            weld = max(math.dist(p, q) for p, q in zip(original, face))
            movements.append(_storage_roundoff(source) * scale_to_m + weld)
    tris = hull_ingest._rotate_to_ship_axes(kept, forward)
    if not tris:
        raise hull_ingest.HullIngestError(
            f"every triangle of appendage {name!r} was degenerate after welding"
        )

    if len({tuple(sorted(tri)) for tri in tris}) != len(tris):
        raise ValueError(f"appendage {name!r} has duplicate faces")
    # Only welding may identify distinct vertices. If the surface check's
    # decimal keys merge even one pair, its closure and winding would refer
    # to a different mesh from the one used for volume and export.
    check = check_surface(tris)
    if check.vertex_count != len({p for tri in tris for p in tri}):
        raise hull_ingest.NotWatertightError(
            f"appendage {name!r} has an unresolved seam after welding"
        )
    if not check.closed and not force:
        raise hull_ingest.NotWatertightError(
            f"appendage {name!r} is not closed: {check.open_edge_count} open "
            f"edges and {check.nonmanifold_edge_count} non-manifold edges "
            f"across {check.triangle_count} triangles (weld tolerance "
            f"{weld_tolerance:g} m).\n"
            "Appendages are handed to snappyHexMesh as SEPARATE closed "
            "surfaces and the mesher decides what is solid from a per-surface "
            "inside/outside test; on an open surface that test keeps the "
            "interior and the appendage becomes a fluid-filled shell.\n"
            "Options: raise weld_tolerance= if the gaps are numerical; repair "
            "the body in CAD; or drop the layer from the ingest."
        )

    # Layers may contribute separate solids, even with opposite windings.
    # Sharing a vertex alone does not join two shells.
    components = DisjointSet(range(len(tris)))
    first_face = {}
    for i, (a, b, c) in enumerate(tris):
        for u, v in ((a, b), (b, c), (c, a)):
            edge = (u, v) if u < v else (v, u)
            components.merge(i, first_face.setdefault(edge, i))

    closed_bounds = []
    precision = np.finfo(np.float32)
    relative_step = float(precision.eps)
    minimum_step = float(precision.smallest_subnormal) * scale_to_m
    for indices in components.subsets():
        order = sorted(indices)
        shell = [tris[i] for i in order]
        if not check.closed and not check_surface(shell).closed:
            continue  # force permits this open component only
        lo, hi = _bounds(shell)
        # Orienting a cavity outward would add its volume. Only give shells
        # independent windings when their boxes establish separation.
        if any(
            all(a < d and c < b for a, b, c, d in zip(lo, hi, low, high))
            for low, high in closed_bounds
        ):
            raise ValueError(
                f"appendage {name!r} has overlapping component bounds "
                "and may contain nested shells"
            )
        closed_bounds.append((lo, hi))
        # Check this shell against source rounding, arithmetic roundoff and
        # its own welding movement.
        shell = orient_consistently(
            shell, require_volume=True,
            weld_displacements=[movements[i] for i in order],
        )
        volume = enclosed_volume(shell, hi[2])
        # Rhino stores float32 even when the reader returns Python floats.
        # Bound one source step per axis in metres before translation, sweep
        # the box faces by those steps, then allow for the float64 flux sum.
        dx, dy, dz = (b - a for a, b in zip(lo, hi))
        ux, uy, uz = (
            max(relative_step * max(abs(a), abs(b)), minimum_step)
            for a, b in zip(lo, hi)
        )
        coordinate_error = ux * dy * dz + uy * dx * dz + uz * dx * dy
        roundoff = coordinate_error + len(shell) * math.ulp(dx * dy * dz)
        if not math.isfinite(volume) or volume <= roundoff:
            raise ValueError(
                f"each component of appendage {name!r} must enclose "
                "positive volume above roundoff"
            )
        for i, face in zip(order, shell):
            tris[i] = face
    tris = [
        tuple(
            (p[0] + offset[0], p[1] + offset[1], p[2] + offset[2]) for p in tri
        )
        for tri in tris
    ]  # type: ignore[misc]
    return PreparedRegion(
        name=name, role=APPENDAGE, triangles=tuple(tris), check=check
    )


def _check_destinations(out: Path, filenames: Sequence[str]) -> None:
    """Require simple, distinct output names and file identities before writing."""
    seen_names = set()
    seen_paths = set()
    seen_files = set()
    for filename in filenames:
        path = PureWindowsPath(filename)
        if (path.name != filename or path.is_reserved() or ":" in filename
                or filename in {"", ".", "..", ".stl"} or "\0" in filename):
            raise ValueError("each STL must have a simple filename")
        destination = out / filename
        # A symlink can point at a hull that has not been written yet.
        resolved = str(destination.resolve()).casefold()
        if filename.casefold() in seen_names or resolved in seen_paths:
            raise ValueError(f"{filename!r} collides with another region output")
        seen_names.add(filename.casefold())
        seen_paths.add(resolved)
        try:
            info = destination.stat()
        except FileNotFoundError:
            continue
        identity = (info.st_dev, info.st_ino)
        if identity in seen_files:
            raise ValueError(f"{filename!r} collides with another region output")
        seen_files.add(identity)


def write_region_stls(
    regions: Sequence[PreparedRegion], out_dir: Path | str
) -> Tuple[PreparedRegion, ...]:
    """Emit one STL per region and return the regions with their file names.

    Accept prepared regions with finite XYZ triangles and distinct simple
    output names in one directory. Skip the hull because ``ingest_triangles``
    already wrote it under the caller's chosen ``stl_name``.
    """
    out = Path(out_dir)
    _check_destinations(out, [
        r.stl_file if r.role == HULL else f"{r.name}.stl" for r in regions
    ])
    for region in regions:
        if not isinstance(region.name, str) or not region.name.strip():
            raise ValueError("region name must be nonempty text")
        vertices = validate.finite_values(
            "region vertices", [p for tri in region.triangles for p in tri]
        )
        if vertices.shape[1:] != (3,) or any(len(tri) != 3 for tri in region.triangles):
            raise ValueError("each region requires triangles with three XYZ vertices")
    out.mkdir(parents=True, exist_ok=True)
    placed: List[PreparedRegion] = []
    for region in regions:
        if region.role == HULL:
            placed.append(region)
            continue
        path = write_stl(
            list(region.triangles), out / f"{region.name}.stl", name=region.name
        )
        placed.append(
            PreparedRegion(
                name=region.name,
                role=region.role,
                triangles=region.triangles,
                check=region.check,
                stl_file=path.name,
            )
        )
    return tuple(placed)


def ingest_appendages(
    appendages: Mapping[str, Sequence[Tri]],
    *,
    out_dir: Path | str,
    transform: "HullTransform",
    hull_triangles: Sequence[Tri],
    hull_name: str,
    hull_stl_file: str,
    hull_check: SurfaceCheck,
    waterline_z: float,
    weld_tolerance: float,
    force: bool = False,
    subdivision_depth: Optional[int] = None,
) -> Dict[str, object]:
    """Place, gate, emit and measure every appendage. Returns the manifest block.

    Called from ``hull_ingest.ingest_triangles`` once the hull is placed, so
    the hull triangles handed in are already in their final frame and the
    hull's own occlusion by the appendages is measured on the same geometry
    the STL carries. Every appendage is prepared and measured before any STL
    is written, and the caller writes the hull STL only after this returns,
    so a refused appendage does not replace a previous export.
    """
    depth = (
        DEFAULT_SUBDIVISION_DEPTH if subdivision_depth is None
        else int(subdivision_depth)
    )
    prepared: List[PreparedRegion] = [
        PreparedRegion(
            name=hull_name,
            role=HULL,
            triangles=tuple(hull_triangles),
            check=hull_check,
            stl_file=hull_stl_file,
        )
    ]
    for name in sorted(appendages):
        if name == hull_name:
            raise ValueError(
                f"appendage {name!r} collides with the hull region name; the "
                "two would write the same STL and the second would win"
            )
        prepared.append(
            prepare_appendage(
                name,
                appendages[name],
                scale_to_m=transform.scale_to_m,
                forward=transform.forward,
                offset=transform.offset,
                weld_tolerance=weld_tolerance,
                force=force,
            )
        )
    # Measure with the file names the STLs will carry, then write. A region
    # that fails here leaves the destination as it was.
    named = [
        region if region.role == HULL else PreparedRegion(
            name=region.name, role=region.role, triangles=region.triangles,
            check=region.check, stl_file=f"{region.name}.stl",
        )
        for region in prepared
    ]
    block = region_set(named, waterline_z, subdivision_depth=depth).to_dict()
    write_region_stls(prepared, out_dir)
    return block


def _bounds(tris: Sequence[Tri]) -> Tuple[Vec3, Vec3]:
    xs = [p[0] for t in tris for p in t]
    ys = [p[1] for t in tris for p in t]
    zs = [p[2] for t in tris for p in t]
    return (min(xs), min(ys), min(zs)), (max(xs), max(ys), max(zs))
