"""
ABOUTME: Client hull geometry ingestion for CFD (#2023). Converts a Rhino
``.3dm`` hull into a normalised, watertight, OpenFOAM-ready STL plus a
``hull_manifest.json`` describing exactly what was done to it.

WHY THIS STAGE EXISTS
---------------------
The repository can already solve ship resistance for a benchmark hull whose
geometry it generates itself. A CLIENT hull arrives instead as a CAD file in
unknown units, in an unknown orientation, about an unknown origin, and is
frequently not closed. Every one of those unknowns has a failure mode that is
silent: the case meshes, the solver converges, and the answer is wrong.

    unit wrong        -> hull is the wrong SIZE -> wrong Reynolds number
    direction wrong   -> hull is towed stern-first
    origin wrong      -> refinement boxes land somewhere else
    surface leaky     -> snappyHexMesh meshes it anyway

So this module infers each of those, STATES the inference in the manifest,
lets the caller override it, and refuses to proceed when the evidence is
ambiguous. Failing loudly is the entire point: a plausible wrong answer is
more expensive than a stopped pipeline.

WHAT rhino3dm CAN AND CANNOT DO
-------------------------------
``rhino3dm`` is a file-I/O library, NOT a geometry kernel. It cannot tessellate
a NURBS surface. What it CAN do is hand back the RENDER MESH that Rhino cached
in the file when the object was last shaded.

That distinction decides the whole reader. A ``.3dm`` full of trimmed NURBS
Breps with no cached render meshes cannot be ingested here, and the honest
response is to say so and name the fix (re-save from Rhino with render meshes,
or export a tessellated format). The alternative -- grid-evaluating each
trimmed surface over its full parameter domain -- ignores the trim curves and
produces overlapping patches that are guaranteed not to be watertight. That
would replace a clear failure with exactly the kind of confident wrong answer
this module exists to prevent.

Note also that render-mesh vertices are stored as **float32**. Adjacent patches
therefore meet at coordinates differing in the last bits, and the raw soup
reads as leaky. Welding to a tolerance is mandatory, not cosmetic -- see
``weld_vertices``.

The geometry primitives (closure counting, hydrostatics, STL writing,
orientation repair) are reused from ``kcs_geometry`` rather than reimplemented.
"""

from __future__ import annotations

import copy
import hashlib
import json
import math
import os
import shutil
from contextlib import contextmanager
from dataclasses import dataclass, field, replace
from pathlib import Path
from tempfile import TemporaryDirectory, mkdtemp
from typing import (
    Dict, Iterable, Iterator, List, Mapping, Optional, Sequence, Tuple,
)

import numpy as np

from digitalmodel.common import validate
from digitalmodel.naval_architecture.kcs_geometry import (
    check_surface,
    enclosed_volume,
    orient_consistently,
    wetted_surface_area,
    write_stl,
)

Vec3 = Tuple[float, float, float]
Tri = Tuple[Vec3, Vec3, Vec3]

__all__ = [
    "CAD_EXTRA",
    "DEFAULT_WELD_TOLERANCE_M",
    "MANIFEST_CONTRACT_KEYS",
    "NO_MESH_REMEDIES",
    "PLAUSIBLE_LENGTH_M",
    "RHINO_UNIT_CODES",
    "UNIT_SCALE_TO_M",
    "AmbiguousOrientationError",
    "AmbiguousUnitsError",
    "HullIngestError",
    "HullManifest",
    "HullTransform",
    "ImplausibleScaleError",
    "MissingCadDependencyError",
    "NoMeshGeometryError",
    "OrientationDecision",
    "Rhino3dmGeometry",
    "UnitDecision",
    "NotWatertightError",
    "infer_orientation",
    "infer_units",
    "ingest_3dm",
    "ingest_triangles",
    "read_3dm_triangles",
    "weld_vertices",
]

#: Name of the optional dependency group that carries the CAD readers.
CAD_EXTRA = "cad"

#: Exact conversions to metres. ``in`` and ``ft`` are exact by definition of
#: the international inch (25.4 mm), so none of these is an approximation.
UNIT_SCALE_TO_M: Dict[str, float] = {
    "mm": 0.001,
    "cm": 0.01,
    "m": 1.0,
    "in": 0.0254,
    "ft": 0.3048,
}

#: Rhino's ``UnitSystem`` enumeration, restricted to the values a hull is
#: plausibly modelled in. Anything else is treated as "the file did not say".
RHINO_UNIT_CODES: Dict[int, str] = {
    2: "mm",
    3: "cm",
    4: "m",
    8: "in",
    9: "ft",
}

#: The window a ship hull's overall length must fall in, in metres. The lower
#: bound admits towing-tank models; the upper bound sits above the largest ship
#: ever built. Used ONLY to reject readings, never to choose between two that
#: both fit -- that case raises instead.
PLAUSIBLE_LENGTH_M: Tuple[float, float] = (2.0, 500.0)

#: Vertex weld tolerance in metres. 0.1 mm is far above the float32 spacing of
#: a render mesh at ship scale (about 0.03 mm at 300 m) and far below any gap
#: that represents a real hole in the surface.
DEFAULT_WELD_TOLERANCE_M = 1e-4

#: What to tell a caller whose ``.3dm`` carries no cached render meshes. Kept
#: as a constant because it is the first wall most client files hit, and the
#: list has to stay ordered by how little it costs the client: re-saving from
#: Rhino or exporting an STL takes them two minutes and involves no
#: approximation, whereas rebuilding the trimmed Breps in a CAD kernel is our
#: approximation to defend. That ordering is the point, so it is not a docstring
#: that can drift away from the code.
NO_MESH_REMEDIES = (
    "Fixes, in order of preference:\n"
    "  1. In Rhino, shade the hull (so render meshes are built) and re-save, "
    "with 'Save geometry only' OFF.\n"
    "  2. Export the hull as STL/OBJ and ingest that instead.\n"
    "  3. Check the layer filter: the hull may be on a layer this call "
    "excluded.\n"
    "  4. Pass tessellate_breps=True to rebuild the trimmed NURBS in the "
    "OpenCASCADE kernel (needs the 'cad' extra). This is opt-in because it "
    "approximates the surface and its trim fidelity has to be inspected, not "
    "assumed."
)

#: The manifest keys another lane consumes to size its computational domain.
#: Renaming any of these is a breaking change to that interface.
MANIFEST_CONTRACT_KEYS: Tuple[str, ...] = (
    "source_file",
    "source_sha256",
    "units_in",
    "scale_to_m",
    "orientation",
    "origin",
    "lpp_m",
    "beam_m",
    "draft_m",
    "wetted_surface_m2",
    "displacement_m3",
    "watertight",
    "n_triangles",
    "bbox_min_m",
    "bbox_max_m",
)

#: The orientation the emitted STL is normalised TO. Constant by construction:
#: the stage rotates every hull into it, so a consumer never has to branch.
OUTPUT_ORIENTATION: Dict[str, str] = {"x": "forward", "y": "port", "z": "up"}

#: The origin the emitted STL is normalised TO.
OUTPUT_ORIGIN = "aft_perpendicular_keel"

_AXIS_NAMES = ("x", "y", "z")


# --------------------------------------------------------------------------- #
#  Errors - each names the action that resolves it
# --------------------------------------------------------------------------- #

class HullIngestError(Exception):
    """Base class for every failure this stage raises deliberately."""


class PublishRecoveryError(HullIngestError, OSError):
    """Publishing failed and some earlier outputs could not be restored.

    ``recovery_dir`` keeps the earlier copies of those outputs.
    """

    def __init__(self, message: str, recovery_dir: Path):
        super().__init__(message)
        self.recovery_dir = recovery_dir


class MissingCadDependencyError(HullIngestError):
    """The optional CAD reader is not installed."""


class NoMeshGeometryError(HullIngestError):
    """The file holds no tessellated geometry this reader can use."""


class AmbiguousUnitsError(HullIngestError):
    """More than one unit reading gives a plausible hull."""


class ImplausibleScaleError(HullIngestError):
    """No unit reading, or the stated one, gives a plausible hull."""


class AmbiguousOrientationError(HullIngestError):
    """The hull is too symmetric for its forward direction to be derived."""


class NotWatertightError(HullIngestError):
    """The surface is not closed and the caller did not force the issue."""


def _raise_missing_cad(exc: Optional[BaseException] = None) -> None:
    raise MissingCadDependencyError(
        "Reading Rhino .3dm geometry requires the optional 'rhino3dm' package, "
        "which is not installed.\n"
        f"    pip install 'digitalmodel[{CAD_EXTRA}]'\n"
        f"    uv pip install rhino3dm\n"
        "Everything else in digitalmodel works without it; only .3dm ingestion "
        "needs this extra."
    ) from exc


def _import_rhino3dm():
    """Import ``rhino3dm`` lazily.

    Kept inside a function on purpose. A module-level import would make the
    CAD reader a hard runtime dependency of the whole package, which is both
    wrong for users who never touch CAD and a violation of the dependency
    contract enforced by ``tests/contracts/test_runtime_dependencies.py``.
    """
    try:
        import rhino3dm  # noqa: PLC0415  (deliberately lazy - see docstring)
    except ImportError as exc:  # pragma: no cover - exercised via monkeypatch
        _raise_missing_cad(exc)
    return rhino3dm


# --------------------------------------------------------------------------- #
#  Units
# --------------------------------------------------------------------------- #

@dataclass(frozen=True)
class UnitDecision:
    """How the source units were settled, and on what evidence."""

    units: str
    scale_to_m: float
    source: str          # caller | file_header | inferred_extent
    note: str = ""


def _plausible(length_m: float) -> bool:
    low, high = PLAUSIBLE_LENGTH_M
    return low <= length_m <= high


def infer_units(
    longest_extent: float,
    *,
    declared: Optional[str] = None,
    override: Optional[str] = None,
    force: bool = False,
) -> UnitDecision:
    """Settle the source units, preferring evidence over guesswork.

    Precedence is caller, then the file's own header, then the bounding box.
    The bounding box is the weakest evidence and is used only when it points
    at exactly ONE answer: a hull measuring 180 units is 180 m or 54.9 m
    depending on whether the file is in metres or feet, and both are ordinary
    ships. Picking the likelier one there would be a coin flip whose loss is a
    Reynolds number wrong by a factor of three, so that case raises.

    ``force`` skips the plausibility gate for a caller who genuinely has a
    model-scale or otherwise unusual hull.
    """
    if not isinstance(force, bool):
        raise ValueError("force must be boolean")
    if override is not None:
        chosen, source = override, "caller"
    elif declared is not None:
        chosen, source = declared, "file_header"
    else:
        chosen, source = None, "inferred_extent"

    if chosen is not None:
        if chosen not in UNIT_SCALE_TO_M:
            raise HullIngestError(
                f"unknown unit {chosen!r}; expected one of "
                f"{sorted(UNIT_SCALE_TO_M)}"
            )
        scale = UNIT_SCALE_TO_M[chosen]
        length_m = longest_extent * scale
        if not force and not _plausible(length_m):
            raise ImplausibleScaleError(
                f"units {chosen!r} ({source}) make the longest extent "
                f"{longest_extent:g} read as {length_m:g} m, outside the "
                f"plausible hull range {PLAUSIBLE_LENGTH_M[0]:g}-"
                f"{PLAUSIBLE_LENGTH_M[1]:g} m. The file's declared unit is "
                "often wrong; pass units_in= explicitly, or force=True if the "
                "hull really is this size."
            )
        return UnitDecision(chosen, scale, source, f"longest extent {length_m:g} m")

    candidates = [
        unit
        for unit, scale in UNIT_SCALE_TO_M.items()
        if _plausible(longest_extent * scale)
    ]
    if not candidates:
        raise ImplausibleScaleError(
            f"no unit reading makes a longest extent of {longest_extent:g} a "
            f"plausible hull ({PLAUSIBLE_LENGTH_M[0]:g}-"
            f"{PLAUSIBLE_LENGTH_M[1]:g} m). Pass units_in= explicitly, or "
            "force=True."
        )
    if len(candidates) > 1:
        readings = ", ".join(
            f"{u} -> {longest_extent * UNIT_SCALE_TO_M[u]:.4g} m"
            for u in candidates
        )
        raise AmbiguousUnitsError(
            f"a longest extent of {longest_extent:g} is a plausible hull in "
            f"more than one unit ({readings}). The file did not declare its "
            "units, so this cannot be settled from the geometry. Pass "
            "units_in= explicitly."
        )
    unit = candidates[0]
    return UnitDecision(
        unit,
        UNIT_SCALE_TO_M[unit],
        "inferred_extent",
        f"only plausible reading; longest extent "
        f"{longest_extent * UNIT_SCALE_TO_M[unit]:g} m",
    )


# --------------------------------------------------------------------------- #
#  Orientation
# --------------------------------------------------------------------------- #

@dataclass(frozen=True)
class OrientationDecision:
    """Which way the hull points in its SOURCE coordinates."""

    forward: str             # "+x" | "-x" | "+y" | "-y"
    source: str              # caller | inferred_taper
    longitudinal_axis: str = ""
    taper_ratio: float = float("nan")
    note: str = ""


def _bounds(tris: Sequence[Tri]) -> Tuple[Vec3, Vec3]:
    if not tris:
        raise HullIngestError("no triangles: nothing to measure")
    lo = [math.inf] * 3
    hi = [-math.inf] * 3
    for tri in tris:
        for p in tri:
            for k in range(3):
                if p[k] < lo[k]:
                    lo[k] = p[k]
                if p[k] > hi[k]:
                    hi[k] = p[k]
    return (lo[0], lo[1], lo[2]), (hi[0], hi[1], hi[2])


#: Above this ratio of end half-beams the hull is treated as symmetric and its
#: forward direction is refused rather than guessed.
_TAPER_AMBIGUITY_RATIO = 0.9

#: Fractions of the length, measured in from each end, used to compare how fine
#: the two ends are.
#:
#: All are SMALL on purpose. Bow-versus-stern fineness is a property of the
#: extremities; by 20% of the length a hull with any parallel midbody is at
#: full beam at both ends, so a wide band no longer compares the bow with the
#: stern, it compares where the midbody happens to start. That is not a
#: direction signal, and it is actively misleading: on a real full-form tanker
#: a 20% band reported the bow at the WRONG end while every band at or below
#: 10% agreed on the right one (confirmed against the file's own bow
#: construction curves).
_TAPER_BANDS: Tuple[float, ...] = (0.01, 0.02, 0.05)

#: A band holding fewer point samples than this is discarded as too sparse to
#: measure, rather than allowed to contribute a reading built on two vertices.
_MIN_BAND_POINTS = 3


def infer_orientation(
    tris: Sequence[Tri], *, bands: Sequence[float] = _TAPER_BANDS
) -> OrientationDecision:
    """Derive which way the bow points from the hull's own taper.

    Two of the three axes are settled by geometry rather than convention: the
    longitudinal axis is simply the longest one, and once forward and up are
    fixed the transverse direction FOLLOWS from right-handedness (port is
    up x forward), so it is never guessed.

    Only the SIGN of the longitudinal axis needs evidence, and the evidence is
    that a displacement hull is finer at the bow than at the stern -- a stern
    carries its beam aft to a transom, a bow tapers to a stem.

    That comparison is made at SEVERAL bands and every band must agree. A
    single band is not trustworthy: measured on a real tanker, bands from 1% to
    10% agreed on the bow and a 20% band pointed the other way. Requiring
    agreement turns that from a silent wrong answer into a refusal, which is
    the only acceptable outcome given that the wrong choice tows the hull
    stern-first through a case that otherwise looks perfectly healthy.

    Raises ``AmbiguousOrientationError`` when the bands disagree or when the
    ends are too alike to separate (a barge has no finer end).

    ``z`` is assumed to be up. That assumption is checked, not silent: a model
    whose longest axis is ``z`` is rejected rather than reinterpreted.
    """
    lo, hi = _bounds(tris)
    extents = [hi[k] - lo[k] for k in range(3)]
    axis_long = max(range(3), key=lambda k: extents[k])
    if axis_long == 2:
        raise AmbiguousOrientationError(
            "the longest axis of this geometry is z, but this stage assumes "
            "z is up. Either the model is not a hull, or it is not z-up. "
            "Rotate it before ingestion, or pass forward= explicitly."
        )
    axis_tran = 1 if axis_long == 0 else 0

    length = extents[axis_long]
    if length <= 0.0:
        raise AmbiguousOrientationError("degenerate hull: zero length")
    centre_tran = 0.5 * (lo[axis_tran] + hi[axis_tran])
    axis_name = _AXIS_NAMES[axis_long]

    def offsets_at(station):
        for triangle in tris:
            for a, b in zip(triangle, triangle[1:] + triangle[:1]):
                x, y = a[axis_long], b[axis_long]
                if x == station:
                    yield abs(a[axis_tran] - centre_tran)
                elif min(x, y) < station < max(x, y):
                    t = (station - x) / (y - x)
                    yield abs(a[axis_tran] + t * (b[axis_tran] - a[axis_tran]) - centre_tran)

    readings: List[Tuple[float, float, str, float, float]] = []
    for band in bands:
        cut = band * length
        low = list(offsets_at(lo[axis_long] + cut))
        high = list(offsets_at(hi[axis_long] - cut))
        if min(len(low), len(high)) < _MIN_BAND_POINTS:
            continue
        half_lo, half_hi = max(low), max(high)
        wider = max(half_lo, half_hi)
        if wider <= 0.0:
            continue
        ratio = min(half_lo, half_hi) / wider
        forward = f"+{axis_name}" if half_hi < half_lo else f"-{axis_name}"
        readings.append((band, ratio, forward, half_lo, half_hi))

    if not readings:
        raise AmbiguousOrientationError(
            "the ends of this hull hold too few points to compare; its "
            "forward direction cannot be derived. Pass forward= explicitly, "
            f"one of '+{axis_name}' or '-{axis_name}'."
        )

    directions = {reading[2] for reading in readings}
    detail = ", ".join(
        f"{band:.0%} band: {half_lo:.4g} vs {half_hi:.4g} -> {forward}"
        for band, _ratio, forward, half_lo, half_hi in readings
    )
    if len(directions) > 1:
        raise AmbiguousOrientationError(
            "the ends of this hull disagree about which is finer depending on "
            f"how far in they are measured ({detail}), so the forward "
            "direction cannot be derived. Getting this wrong tows the hull "
            f"stern-first. Pass forward= explicitly, one of '+{axis_name}' or "
            f"'-{axis_name}'."
        )

    band, ratio, forward, half_lo, half_hi = min(readings, key=lambda r: r[1])
    if ratio > _TAPER_AMBIGUITY_RATIO:
        raise AmbiguousOrientationError(
            f"the two ends of this hull are equally full ({detail}; best "
            f"ratio {ratio:.3f}), so which end is the bow cannot be derived "
            "from the geometry. Getting this wrong tows the hull stern-first. "
            f"Pass forward= explicitly, one of '+{axis_name}' or "
            f"'-{axis_name}'."
        )

    return OrientationDecision(
        forward=forward,
        source="inferred_taper",
        longitudinal_axis=axis_name,
        taper_ratio=ratio,
        note=(
            f"the finer end is the bow; {detail}; all "
            f"{len(readings)} bands agree"
        ),
    )


def _forward_vector(forward: str) -> Vec3:
    if len(forward) != 2 or forward[0] not in "+-" or forward[1] not in "xyz":
        raise HullIngestError(
            f"forward must look like '+x', '-x', '+y' or '-y', got {forward!r}"
        )
    axis = _AXIS_NAMES.index(forward[1])
    if axis == 2:
        raise HullIngestError(
            "forward cannot be the z axis: this stage assumes z is up"
        )
    sign = 1.0 if forward[0] == "+" else -1.0
    vector = tuple(sign if k == axis else 0.0 for k in range(3))
    return vector  # type: ignore[return-value]


def _rotate_to_ship_axes(tris: Sequence[Tri], forward: str) -> List[Tri]:
    """Express the hull in x-forward, y-port, z-up axes.

    Built as an orthonormal change of basis with ``port = up x forward``, so
    the result is a rotation (determinant +1) and triangle winding is carried
    through unchanged. That matters: a transform that quietly mirrored the
    hull would invert every normal and turn the solid inside out.
    """
    ex = _forward_vector(forward)
    ez = (0.0, 0.0, 1.0)
    ey = (
        ez[1] * ex[2] - ez[2] * ex[1],
        ez[2] * ex[0] - ez[0] * ex[2],
        ez[0] * ex[1] - ez[1] * ex[0],
    )

    def project(p: Vec3) -> Vec3:
        return (
            p[0] * ex[0] + p[1] * ex[1] + p[2] * ex[2],
            p[0] * ey[0] + p[1] * ey[1] + p[2] * ey[2],
            p[0] * ez[0] + p[1] * ez[1] + p[2] * ez[2],
        )

    return [tuple(project(p) for p in tri) for tri in tris]  # type: ignore[misc]


# --------------------------------------------------------------------------- #
#  Welding
# --------------------------------------------------------------------------- #

def weld_vertices(
    tris: Sequence[Tri], tolerance: float = DEFAULT_WELD_TOLERANCE_M
) -> List[Tri]:
    """Snap near-coincident vertices onto a shared value.

    Necessary because Rhino render meshes store vertices as float32. Two
    patches that meet exactly in the NURBS model meet only to about 1e-7
    relative in the cached mesh, so the raw soup has thousands of edges used by
    one triangle each and reads as leaky when it is not.

    Uses a spatial hash and checks the 27 neighbouring cells rather than simply
    rounding coordinates. Rounding puts a bin boundary somewhere, and two
    points a nanometre apart that straddle one would never merge -- which is
    precisely the failure being fixed, reintroduced by the fix.
    """
    if tolerance <= 0.0:
        return [tuple(tri) for tri in tris]  # type: ignore[misc]

    cell = tolerance
    grid: Dict[Tuple[int, int, int], List[Vec3]] = {}
    exact: Dict[Vec3, Vec3] = {}

    def canonical(p: Vec3) -> Vec3:
        hit = exact.get(p)
        if hit is not None:
            return hit
        base = (
            int(math.floor(p[0] / cell)),
            int(math.floor(p[1] / cell)),
            int(math.floor(p[2] / cell)),
        )
        for di in (-1, 0, 1):
            for dj in (-1, 0, 1):
                for dk in (-1, 0, 1):
                    bucket = grid.get((base[0] + di, base[1] + dj, base[2] + dk))
                    if not bucket:
                        continue
                    for q in bucket:
                        if (
                            abs(q[0] - p[0]) <= tolerance
                            and abs(q[1] - p[1]) <= tolerance
                            and abs(q[2] - p[2]) <= tolerance
                        ):
                            exact[p] = q
                            return q
        grid.setdefault(base, []).append(p)
        exact[p] = p
        return p

    return [tuple(canonical(p) for p in tri) for tri in tris]  # type: ignore[misc]


def _triangle_area(a: Vec3, b: Vec3, c: Vec3) -> float:
    ux, uy, uz = b[0] - a[0], b[1] - a[1], b[2] - a[2]
    vx, vy, vz = c[0] - a[0], c[1] - a[1], c[2] - a[2]
    nx, ny, nz = uy * vz - uz * vy, uz * vx - ux * vz, ux * vy - uy * vx
    return 0.5 * math.sqrt(nx * nx + ny * ny + nz * nz)


# --------------------------------------------------------------------------- #
#  Waterline measurements
# --------------------------------------------------------------------------- #

def _waterline_points(tris: Sequence[Tri], waterline_z: float) -> List[Vec3]:
    """Every point of the surface at or below the waterline.

    Includes the interpolated crossings on edges that straddle the plane, not
    just the vertices below it. On a coarse mesh the difference is real: the
    widest point of a section often sits between two vertices, and taking only
    vertices would under-report the beam.
    """
    out: List[Vec3] = []
    for tri in tris:
        for k in range(3):
            a, b = tri[k], tri[(k + 1) % 3]
            if a[2] <= waterline_z:
                out.append(a)
            if (a[2] <= waterline_z) != (b[2] <= waterline_z):
                t = (waterline_z - a[2]) / (b[2] - a[2])
                out.append(
                    (
                        a[0] + t * (b[0] - a[0]),
                        a[1] + t * (b[1] - a[1]),
                        waterline_z,
                    )
                )
    return out


# --------------------------------------------------------------------------- #
#  The placement, as a reusable object
# --------------------------------------------------------------------------- #

@dataclass(frozen=True)
class HullTransform:
    """The rigid placement this stage chose for the hull, made reusable.

    Every inference the stage makes -- the unit scale, the forward direction,
    the origin -- is a property of the MODEL, not of one layer in it. An
    appendage on its own layer has to be placed by the hull's decision, because
    inferring its own would scale a rudder by the rudder's longest dimension,
    rotate it onto the rudder's principal axis and drop its own keel onto
    z = 0: three individually reasonable inferences that jointly put the rudder
    amidships, at the wrong size, pointing sideways. And it would all still
    mesh.

    ``offset`` is applied AFTER the rotation, and is the composition of both
    translations the stage performs (centreplane onto y = 0 and keel onto
    z = 0, then the aft perpendicular onto x = 0) -- they commute, so one
    vector is exact rather than a summary.
    """

    scale_to_m: float
    forward: str
    offset: Vec3

    def apply(self, triangles: Sequence[Tri]) -> List[Tri]:
        """Scale, rotate onto ship axes, translate. No welding, no repair."""
        tris = list(triangles)
        if self.scale_to_m != 1.0:
            tris = [
                tuple(tuple(c * self.scale_to_m for c in p) for p in tri)
                for tri in tris
            ]  # type: ignore[misc]
        tris = _rotate_to_ship_axes(tris, self.forward)
        dx, dy, dz = self.offset
        return [
            tuple((p[0] + dx, p[1] + dy, p[2] + dz) for p in tri)
            for tri in tris
        ]  # type: ignore[misc]

    def to_dict(self) -> Dict[str, object]:
        return {
            "scale_to_m": self.scale_to_m,
            "forward_axis_in": self.forward,
            "offset_m": list(self.offset),
        }


# --------------------------------------------------------------------------- #
#  The manifest
# --------------------------------------------------------------------------- #

@dataclass(frozen=True)
class HullManifest:
    """What the stage produced, and every choice it made getting there.

    The fields above ``units_source`` are the interface another lane consumes
    to size its computational domain; everything below is provenance, and is
    written under a ``provenance`` key so the top level of the JSON stays
    exactly the agreed contract.
    """

    source_file: str
    source_sha256: str
    units_in: str
    scale_to_m: float
    orientation: Dict[str, str]
    origin: str
    lpp_m: float
    beam_m: float
    draft_m: float
    wetted_surface_m2: float
    displacement_m3: float
    watertight: bool
    n_triangles: int
    bbox_min_m: List[float]
    bbox_max_m: List[float]

    units_source: str = ""
    units_note: str = ""
    orientation_source: str = ""
    forward_axis_in: str = ""
    orientation_note: str = ""
    origin_method: str = ""
    draft_source: str = ""
    length_measure: str = ""
    open_edge_count: int = 0
    nonmanifold_edge_count: int = 0
    degenerate_removed: int = 0
    weld_tolerance_m: float = 0.0
    forced: bool = False
    capped: bool = False
    cap_triangles_added: int = 0
    cap_area_m2: float = 0.0
    cap_below_waterline: bool = False
    cap_loops: List[Dict[str, object]] = field(default_factory=list)
    stl_file: str = ""
    source_layers: List[str] = field(default_factory=list)
    notes: List[str] = field(default_factory=list)

    #: Multi-region block, present only when appendages were ingested. It is
    #: TOP LEVEL and not provenance because the case builder consumes it: it
    #: names the STLs to place, and carries the union's external wetted area,
    #: which is what ``Aref`` has to be built from.
    regions: Optional[Dict[str, object]] = None
    #: The placement, so a later ingest of another layer can be placed on the
    #: same frame instead of inferring its own.
    transform: Optional[Dict[str, object]] = None
    #: Evidence from the reader, absent for direct triangle ingestion.
    tessellation: Optional[Dict[str, object]] = None
    appendage_tessellation: Dict[str, Dict[str, object]] = field(default_factory=dict)

    def to_dict(self) -> Dict[str, object]:
        contract: Dict[str, object] = {
            "source_file": self.source_file,
            "source_sha256": self.source_sha256,
            "units_in": self.units_in,
            "scale_to_m": self.scale_to_m,
            "orientation": dict(self.orientation),
            "origin": self.origin,
            "lpp_m": self.lpp_m,
            "beam_m": self.beam_m,
            "draft_m": self.draft_m,
            "wetted_surface_m2": self.wetted_surface_m2,
            "displacement_m3": self.displacement_m3,
            "watertight": self.watertight,
            "n_triangles": self.n_triangles,
            "bbox_min_m": list(self.bbox_min_m),
            "bbox_max_m": list(self.bbox_max_m),
        }
        if self.regions is not None:
            contract["regions"] = self.regions
        provenance: Dict[str, object] = {
            "transform": self.transform,
            "units_source": self.units_source,
            "units_note": self.units_note,
            "orientation_source": self.orientation_source,
            "forward_axis_in": self.forward_axis_in,
            "orientation_note": self.orientation_note,
            "origin_method": self.origin_method,
            "draft_source": self.draft_source,
            "length_measure": self.length_measure,
            "open_edge_count": self.open_edge_count,
            "nonmanifold_edge_count": self.nonmanifold_edge_count,
            "degenerate_removed": self.degenerate_removed,
            "weld_tolerance_m": self.weld_tolerance_m,
            "forced": self.forced,
            # Capping is recorded in full, not as a single boolean. A hull that
            # was silently closed for you is a hull whose reported displacement
            # you cannot audit: the reader needs to see WHERE the lids went and
            # how much surface they added before trusting the numbers above.
            "capped": self.capped,
            "cap_triangles_added": self.cap_triangles_added,
            "cap_area_m2": self.cap_area_m2,
            "cap_below_waterline": self.cap_below_waterline,
            "cap_loops": [dict(loop) for loop in self.cap_loops],
            "stl_file": self.stl_file,
            "source_layers": list(self.source_layers),
            "notes": list(self.notes),
        }
        if self.tessellation is not None:
            provenance["tessellation"] = copy.deepcopy(self.tessellation)
        if self.appendage_tessellation:
            provenance["appendage_tessellation"] = copy.deepcopy(
                self.appendage_tessellation
            )
        contract["provenance"] = provenance
        return contract

    def write(self, path: Path | str) -> Path:
        out = Path(path)
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(json.dumps(self.to_dict(), indent=2) + "\n")
        return out


def _sha256_of_file(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _sha256_of_triangles(tris: Sequence[Tri]) -> str:
    digest = hashlib.sha256()
    for tri in tris:
        for p in tri:
            digest.update(f"{p[0]!r},{p[1]!r},{p[2]!r};".encode())
    return digest.hexdigest()


# --------------------------------------------------------------------------- #
#  The Rhino reader
# --------------------------------------------------------------------------- #

@dataclass
class Rhino3dmGeometry:
    """Raw triangles and the route actually executed, in file units.

    ``source`` distinguishes cached Brep meshes, standalone mesh objects, their
    mixture, and an OpenCASCADE rebuild. Only the last route applies
    ``linear_deflection``. Face coverage counts selected Brep/Extrusion faces,
    including faces without a cache; a cached face is counted as meshed only
    when extraction contributes triangles. Standalone meshes add no Brep faces.
    """

    triangles: List[Tri]
    declared_units: Optional[str]
    layer_triangles: Dict[str, int]
    objects_total: int = 0
    objects_meshed: int = 0
    objects_without_mesh: int = 0
    layers_available: List[str] = field(default_factory=list)
    source: str = "unknown"
    cached_mesh_faces: int = 0
    brep_faces: int = 0
    linear_deflection: Optional[float] = None
    fidelity: Optional[Dict[str, object]] = None

    def to_provenance(self) -> Dict[str, object]:
        """Describe observed execution; unused deflection is deliberately absent."""
        record: Dict[str, object] = {
            "source": self.source,
            "cached_mesh_face_coverage": {
                "meshed": self.cached_mesh_faces, "total": self.brep_faces,
            },
        }
        if self.source == "occ-rebuild":
            # BrepTessellation.linear_deflection is the effective value in file
            # units, including the kernel wrapper's derived default.
            record["linear_deflection"] = self.linear_deflection
            if self.fidelity is not None:
                record["fidelity"] = copy.deepcopy(self.fidelity)
        return record


def _meshes_and_face_count(geometry, rhino3dm) -> Tuple[List[object], int]:
    """Every available mesh and the number of Brep faces examined.

    ``GetMesh`` lives on ``BrepFace``, not on ``Brep`` -- a Brep is asked face
    by face. Missing that is why a first pass at this reader concluded, wrongly,
    that a perfectly good 88-face solid hull carried no mesh at all.
    """
    kind = type(geometry).__name__
    if kind == "Mesh":
        return [geometry], 0

    brep = None
    if kind == "Brep":
        brep = geometry
    elif kind == "Extrusion":
        try:
            brep = geometry.ToBrep(True)
        except Exception:  # pragma: no cover - defensive against kernel quirks
            brep = None
    if brep is None:
        return [], 0

    out: List[object] = []
    try:
        faces = brep.Faces
    except Exception:  # pragma: no cover
        return [], 0
    for face in faces:
        try:
            mesh = face.GetMesh(rhino3dm.MeshType.Any)
        except Exception:  # pragma: no cover
            mesh = None
        if mesh is not None and len(mesh.Faces) > 0:
            out.append(mesh)
    return out, len(faces)


def _triangles_of_mesh(mesh) -> List[Tri]:
    """Read finite Rhino Point3f vertices and four integral indices per face.

    The binding widens Point3f to Python floats. Retain the mesh's storage
    precision for the volume check. Kernel tessellations bypass this reader.
    Indices are zero-based and must refer to an existing vertex. A triangle
    repeats the third index in the fourth position.
    """
    xyz = validate.finite_values(
        "mesh coordinates", [(v.X, v.Y, v.Z) for v in mesh.Vertices]
    )
    if xyz.size and (xyz.shape[1:] != (3,) or np.abs(xyz).max() > np.finfo(np.float32).max):
        raise ValueError("mesh coordinates must be finite float32 triples")
    verts = list(map(tuple, xyz.astype(np.float32)))
    faces = validate.non_negative_values("mesh face indices", list(mesh.Faces))
    if faces.size and (
        faces.shape[1:] != (4,) or (faces >= len(verts)).any()
        or (faces != np.floor(faces)).any()
    ):
        raise ValueError("mesh face indices must be four integers in the vertex list")
    tris: List[Tri] = []
    for a, b, c, d in faces.astype(int):
        tris.append((verts[a], verts[b], verts[c]))
        if d != c:                       # a quad; Rhino repeats c for triangles
            tris.append((verts[a], verts[c], verts[d]))
    return tris


def _normalise_layer_filter(layers: Optional[Iterable[str]]) -> Optional[set]:
    """An empty or blank-only filter means "every layer", not "no layers".

    ``os.environ.get("X", "").split(",")`` yields ``['']``, which is truthy and
    would otherwise silently select nothing and report an empty hull.
    """
    if layers is None:
        return None
    wanted = {name.strip().lower() for name in layers if name and name.strip()}
    return wanted or None


def read_3dm_triangles(
    path: Path | str,
    *,
    layers: Optional[Iterable[str]] = None,
    tessellate_breps: bool = False,
    linear_deflection: Optional[float] = None,
    allow_partial_mesh: bool = False,
) -> Rhino3dmGeometry:
    """Recover tessellated geometry and the declared unit system from a ``.3dm``.

    Cached render meshes and standalone mesh objects take precedence. The
    returned ``source`` flag and :meth:`Rhino3dmGeometry.to_provenance` report
    whether the fallback actually ran. A supplied ``linear_deflection`` has
    no effect unless ``source == "occ-rebuild"``; enabling fallback does not
    force a rebuild. See ``brep_tessellate.tessellate_3dm`` for a forced rebuild.

    A selected Brep face without a cached mesh leaves a hole in the hull, so
    partial coverage raises HullIngestError (NA-18). ``allow_partial_mesh``
    accepts it; the provenance then records the faces meshed and the total.

    ``tessellate_breps`` opts in to the CAD-kernel fallback in
    ``brep_tessellate``, which rebuilds the trimmed NURBS Breps in OpenCASCADE
    and meshes them. It is OFF by default and never fires implicitly. Two
    reasons, both about not lying to the caller:

    1. It is a modelling decision, not a format detail. The caller is choosing
       a chordal deflection and accepting a trim reconstruction, and the
       resulting surface is an approximation whose fidelity has to be reported
       (``BrepTessellation.fidelity``) rather than assumed.
    2. It needs a dependency -- an OpenCASCADE binding -- that the render-mesh
       path does not. Falling back silently would turn a clear "this file has
       no meshes, here is how to fix it" into an intermittent import error
       whose cause depends on the machine.
    """
    rhino3dm = _import_rhino3dm()
    source = Path(path)
    if not source.is_file():
        raise HullIngestError(f"no such file: {source}")

    model = rhino3dm.File3dm.Read(str(source))
    if model is None:
        raise HullIngestError(
            f"rhino3dm could not read {source.name}; it may be corrupt or "
            "written by a Rhino version this reader does not support"
        )

    declared: Optional[str] = None
    try:
        declared = RHINO_UNIT_CODES.get(int(model.Settings.ModelUnitSystem))
    except Exception:  # pragma: no cover - older files may lack settings
        declared = None

    layer_names = {i: layer.Name for i, layer in enumerate(model.Layers)}
    wanted = _normalise_layer_filter(layers)

    triangles: List[Tri] = []
    per_layer: Dict[str, int] = {}
    total = meshed = unmeshed = 0
    cached_faces = brep_faces = 0
    used_cached_mesh = used_mesh_object = False

    for obj in model.Objects:
        try:
            name = layer_names.get(obj.Attributes.LayerIndex, "")
        except Exception:  # pragma: no cover
            name = ""
        if wanted is not None and name.strip().lower() not in wanted:
            continue
        total += 1
        got: List[Tri] = []
        meshes, face_count = _meshes_and_face_count(obj.Geometry, rhino3dm)
        brep_faces += face_count
        for mesh in meshes:
            extracted = _triangles_of_mesh(mesh)
            if face_count and extracted:
                cached_faces += 1
            got.extend(extracted)
        if got:
            if type(obj.Geometry).__name__ == "Mesh":
                used_mesh_object = True
            else:
                used_cached_mesh = True
            meshed += 1
            triangles.extend(got)
            per_layer[name] = per_layer.get(name, 0) + len(got)
        else:
            unmeshed += 1

    if not triangles and tessellate_breps:
        geometry = _tessellate_breps_of(
            source,
            layers=layers,
            declared=declared,
            objects_total=total,
            objects_without_mesh=unmeshed,
            layers_available=[layer.Name for layer in model.Layers],
            linear_deflection=linear_deflection,
        )
        geometry.cached_mesh_faces = cached_faces
        geometry.brep_faces = brep_faces
        return geometry

    if not triangles:
        raise NoMeshGeometryError(
            f"{source.name} yielded no tessellated geometry "
            f"({total} objects examined, {unmeshed} with no cached mesh).\n"
            "rhino3dm is a file reader, not a geometry kernel: it cannot "
            "tessellate NURBS surfaces, it can only return render meshes that "
            "Rhino already stored in the file.\n" + NO_MESH_REMEDIES
        )

    if cached_faces < brep_faces and not allow_partial_mesh:
        raise HullIngestError(
            f"{source.name}: only {cached_faces} of {brep_faces} selected Brep faces "
            "carry a cached render mesh, so the hull has holes. Mesh every face in "
            "Rhino, rebuild with brep_tessellate.tessellate_3dm, select fewer layers, "
            "or pass allow_partial_mesh=True to accept the gap"
        )

    return Rhino3dmGeometry(
        triangles=triangles,
        declared_units=declared,
        layer_triangles=per_layer,
        objects_total=total,
        objects_meshed=meshed,
        objects_without_mesh=unmeshed,
        layers_available=[layer.Name for layer in model.Layers],
        source="+".join(
            name for name, used in (
                ("cached-render-mesh", used_cached_mesh),
                ("mesh-object", used_mesh_object),
            ) if used
        ),
        cached_mesh_faces=cached_faces,
        brep_faces=brep_faces,
    )


def _tessellate_breps_of(
    source: Path,
    *,
    layers: Optional[Iterable[str]],
    declared: Optional[str],
    objects_total: int,
    objects_without_mesh: int,
    layers_available: List[str],
    linear_deflection: Optional[float],
) -> Rhino3dmGeometry:
    """The opt-in CAD-kernel path, imported lazily.

    Kept behind a function-level import so that ``hull_ingest`` still has
    exactly one optional dependency from the point of view of anyone who never
    asks for this, and so the kernel's several-hundred-megabyte import cost is
    not paid by the render-mesh path.

    The fidelity summary is copied into the geometry's provenance rather than
    discarded: a Brep tessellation that quietly ignored its trims is the single
    failure this whole route has to be defended against, and the evidence for
    "it did not" belongs in the manifest the caller keeps.
    """
    from digitalmodel.naval_architecture import brep_tessellate  # noqa: PLC0415

    result = brep_tessellate.tessellate_3dm(
        source, layers=layers, linear_deflection=linear_deflection
    )
    fidelity = result.fidelity
    if fidelity is not None and not fidelity.within_reference_box:
        raise NotWatertightError(
            f"the Brep tessellation of {source.name} reaches "
            f"{fidelity.max_overshoot:g} file units OUTSIDE the Brep's own "
            "bounding box, which means trim boundaries were not honoured and "
            "the hull is the wrong size:\n" + fidelity.describe()
        )
    layer_triangles = {}
    if result.layer_faces:
        # Face counts, not triangle counts, are what the kernel path knows per
        # layer; recorded under the same key so the manifest stays one shape.
        share = len(result.triangles) / max(sum(result.layer_faces.values()), 1)
        layer_triangles = {
            name: int(round(faces * share))
            for name, faces in result.layer_faces.items()
        }
    return Rhino3dmGeometry(
        triangles=result.triangles,
        declared_units=declared or result.declared_units,
        layer_triangles=layer_triangles,
        objects_total=objects_total,
        objects_meshed=result.faces_converted,
        objects_without_mesh=objects_without_mesh,
        layers_available=layers_available or result.layers_available,
        source="occ-rebuild",
        linear_deflection=result.linear_deflection,
        fidelity={
            "within_reference_box": fidelity.within_reference_box,
            "max_overshoot": fidelity.max_overshoot,
            "max_trim_deviation": fidelity.max_trim_deviation,
            "reference_bbox": (
                [list(point) for point in fidelity.reference_bbox]
                if fidelity.reference_bbox is not None else None
            ),
            "trim_bbox": (
                [list(point) for point in fidelity.trim_bbox]
                if fidelity.trim_bbox is not None else None
            ),
        } if fidelity is not None else None,
    )


# --------------------------------------------------------------------------- #
#  The stage
# --------------------------------------------------------------------------- #

def _require_separate_shells(tris: Sequence[Tri]) -> None:
    """Reject possible double counting when closed shell bounds overlap."""
    # The welded, closed surface has two faces per edge. Find each shell
    # without making the pure Python ingestion path depend on SciPy.
    neighbors = [[] for _ in tris]
    edges = {}
    for i, tri in enumerate(tris):
        # Match check_surface's coordinate precision.
        a, b, c = (tuple(round(value, 9) for value in point) for point in tri)
        for u, v in ((a, b), (b, c), (c, a)):
            edge = (u, v) if u < v else (v, u)
            j = edges.pop(edge, None)
            if j is None:
                edges[edge] = i
            else:
                neighbors[i].append(j)
                neighbors[j].append(i)

    remaining = set(range(len(tris)))
    bounds = []
    while remaining:
        stack = [remaining.pop()]
        shell = []
        while stack:
            i = stack.pop()
            shell.append(tris[i])
            for j in neighbors[i]:
                if j in remaining:
                    remaining.remove(j)
                    stack.append(j)
        if not bounds and not remaining:
            return
        low, high = _bounds(shell)
        for lo, hi in bounds:
            if all(low[k] < hi[k] and lo[k] < high[k] for k in range(3)):
                raise HullIngestError("shell bounds overlap, separate volumes are unverified")
        bounds.append((low, high))


#: Lock file that serialises publication and rollback in one output directory.
PUBLISH_LOCK = ".hull-publish.lock"


@contextmanager
def _publish_lock(out: Path) -> Iterator[None]:
    """Hold an exclusive lock on ``out`` across threads and processes.

    ``out`` is an existing directory path. The lock is an operating-system
    lock on byte 0 of :data:`PUBLISH_LOCK`, taken by a fresh handle, so two
    publishers in one process exclude each other as two processes do. The
    lock file is not followed when it is a symbolic link. The file stays in
    place: removing it would let a waiting publisher lock a stale inode.
    """
    path = out / PUBLISH_LOCK
    if path.is_symlink():
        raise ValueError(f"refusing to lock through symbolic link {path.name}")
    flags = os.O_RDWR | os.O_CREAT | getattr(os, "O_NOFOLLOW", 0)
    handle = os.open(path, flags, 0o666)
    try:
        if os.name == "nt":
            import msvcrt  # noqa: PLC0415

            while True:
                try:
                    msvcrt.locking(handle, msvcrt.LK_LOCK, 1)
                    break
                except OSError:  # LK_LOCK gives up after ten seconds.
                    continue
            try:
                yield
            finally:
                os.lseek(handle, 0, os.SEEK_SET)
                msvcrt.locking(handle, msvcrt.LK_UNLCK, 1)
        else:
            import fcntl  # noqa: PLC0415

            fcntl.flock(handle, fcntl.LOCK_EX)
            try:
                yield
            finally:
                fcntl.flock(handle, fcntl.LOCK_UN)
    finally:
        os.close(handle)


def _publish_export(stage: Path, out: Path, manifest: Path) -> None:
    """Publish STLs from a staging directory in ``out``, then its JSON manifest.

    All arguments are paths. Existing targets must be writable regular files.
    Keep recovery copies outside the automatically cleaned staging directory
    until every replacement or every rollback operation has succeeded.
    Publication, rollback and the backups they use run under
    :func:`_publish_lock`, so a failing publisher never removes or overwrites
    files that another publisher wrote to the same directory.
    """
    with _publish_lock(out):
        _publish_locked(stage, out, manifest)


def _publish_locked(stage: Path, out: Path, manifest: Path) -> None:
    """Body of :func:`_publish_export`; the caller holds the directory lock."""
    files = [*sorted(stage.glob("*.stl")), manifest]
    previous = Path(mkdtemp(prefix=".hull-ingest-previous-", dir=out))
    backups = {}
    published = []
    failures = []
    try:
        for source in files:
            target = out / source.name
            if target.is_symlink():
                raise ValueError(f"refusing to replace symbolic link {target.name}")
            if not target.exists():
                continue
            # A rename can overwrite even a read-only file.
            if (
                not target.is_file()
                or not (target.stat().st_mode & 0o222)
                or not os.access(target, os.W_OK)
            ):
                raise PermissionError(f"cannot replace {target.name}")
            backups[target] = previous / target.name
            shutil.copy2(target, backups[target])
            shutil.copymode(target, source)

        for source in files:
            target = out / source.name
            source.replace(target)
            published.append(target)
    except BaseException as exc:
        for target in reversed(published):
            backup = backups.get(target)
            try:
                if backup is not None:
                    backup.replace(target)
                else:
                    target.unlink()
            except OSError as error:
                recovery = (
                    f"original kept at {backup}"
                    if backup is not None else "new file could not be removed"
                )
                failures.append(f"{target} ({recovery}, {error})")
        if failures:
            raise PublishRecoveryError(
                f"Hull publication failed ({exc}), rollback incomplete for "
                + ", ".join(failures)
                + f". Recovery copies kept in {previous}",
                previous,
            ) from exc
        raise
    finally:
        if not failures:
            shutil.rmtree(previous)


def ingest_triangles(
    triangles: Sequence[Tri],
    out_dir: Path | str,
    *,
    source_name: Optional[str] = None,
    source_path: Optional[Path | str] = None,
    declared_units: Optional[str] = None,
    units_in: Optional[str] = None,
    force_units: bool = False,
    forward: Optional[str] = None,
    draft_m: Optional[float] = None,
    weld_tolerance: Optional[float] = None,
    force: bool = False,
    cap_open_boundaries: bool = False,
    cap_below_waterline: bool = False,
    stl_name: str = "hull",
    source_layers: Optional[Sequence[str]] = None,
    notes: Optional[Sequence[str]] = None,
    appendages: Optional[Mapping[str, Sequence[Tri]]] = None,
    subdivision_depth: Optional[int] = None,
    tessellation: Optional[Mapping[str, object]] = None,
    appendage_tessellation: Optional[Mapping[str, Mapping[str, object]]] = None,
) -> HullManifest:
    """Normalise a triangle soup into an OpenFOAM-ready STL plus its manifest.

    The CAD-free half of the stage, so the whole pipeline downstream of the
    reader is testable without ``rhino3dm`` and without a client file.

    Order matters and is deliberate: scale to metres, weld, rotate onto ship
    axes, drop degenerates, CAP if asked, gate on closure, orient, translate
    onto the origin, then measure. Measuring before the gate would put numbers
    derived from a leaky surface into a manifest another lane treats as
    authoritative.

    ``cap_open_boundaries`` opts in to closing the surface's open boundary
    loops with lids (see ``hull_cap``). Like ``tessellate_breps`` it is OFF by
    default and never fires implicitly, and for the same reason: it is a
    modelling decision the caller has to own. It is an ADDITIONAL route to
    watertightness, not a relaxation of the gate -- a hull that is still open
    after capping is refused exactly as before, and a boundary that is torn
    rather than merely open is refused instead of being closed.

    ``cap_below_waterline`` forwards the capper's opt-in for a submerged
    opening. Leaving it False is what keeps ``displacement_m3`` and
    ``wetted_surface_m2`` describing the client's surface rather than this
    stage's repair of it.

    ``appendages`` maps a region name to a triangle soup that is ALREADY a
    closed body -- a rudder, a propeller boss -- and is emitted as its own STL
    beside the hull's, placed by the hull's transform and gated on its own
    closure. They are deliberately NOT merged: interpenetrating closed bodies
    concatenated into one soup are non-manifold where they cross, and
    snappyHexMesh forms the union itself from per-surface inside/outside tests.
    See ``hull_regions``. Capping applies to the HULL only; an already-closed
    appendage has no boundary loop to cap.

    Hull and appendages take nonempty (N, 3, 3) finite real coordinates.
    Supplied draft must be finite and positive in metres. Weld tolerance
    must be finite and non-negative in metres.
    Forward is a signed x or y axis. Force and capping options are booleans.
    Subdivision depth is a non-negative integer. Omitted options use the
    defaults above. Hull and appendage names must be nonblank single file
    stems without colons. Names are checked before staging. Publication writes
    the staged STLs first and the manifest last, under an exclusive lock on
    ``out_dir/.hull-publish.lock`` shared by threads and processes, so a failed
    publication rolls back only its own files. If rollback is incomplete,
    the error identifies the affected files and their retained backups.
    """
    # A Windows named stream would be invisible to the staged STL glob.
    for name in (stl_name, *(appendages or ())):
        if (
            not isinstance(name, str)
            or not name.strip()
            or ":" in name
            or Path(name).name != name
        ):
            raise ValueError(
                "hull or appendage name must be a single file stem without "
                f"a colon, got {name!r}"
            )
    if forward is not None:
        _forward_vector(forward)
    for name, flag in (("force", force), ("force_units", force_units),
                       ("cap_open_boundaries", cap_open_boundaries),
                       ("cap_below_waterline", cap_below_waterline)):
        if not isinstance(flag, bool):
            raise ValueError(f"{name} must be boolean")
    if not hasattr(triangles, "shape"):
        triangles = list(triangles)
    if len(triangles) == 0:
        raise HullIngestError("no triangles to ingest")
    coords = validate.finite_values("hull coordinates", triangles)
    if coords.ndim != 3 or coords.shape[1:] != (3, 3):
        raise ValueError("expected hull triangles of three (x, y, z) vertices")
    tris: List[Tri] = [tuple(map(tuple, face)) for face in coords.tolist()]
    if draft_m is not None:
        if isinstance(draft_m, bool):
            raise ValueError("draft_m must be finite and positive")
        draft_m = validate.positive("draft_m", draft_m)
    if weld_tolerance is not None:
        weld_tolerance = validate.non_negative("weld_tolerance", weld_tolerance)
    if subdivision_depth is not None:
        levels = validate.non_negative("subdivision_depth", subdivision_depth)
        if not levels.is_integer():
            raise ValueError("subdivision_depth must be an integer")
        subdivision_depth = int(levels)

    note_list: List[str] = list(notes or [])

    if source_path is not None:
        source_path = Path(source_path)
        resolved_name = source_name or source_path.name
        digest = _sha256_of_file(source_path)
    else:
        resolved_name = source_name or "<in-memory>"
        digest = _sha256_of_triangles(triangles)
        note_list.append(
            "source_sha256 is the digest of the ingested triangles, not of a "
            "source file: no source file was supplied"
        )

    # --- units ------------------------------------------------------------ #
    lo, hi = _bounds(tris)
    longest = max(hi[k] - lo[k] for k in range(3))
    unit_decision = infer_units(
        longest, declared=declared_units, override=units_in, force=force_units
    )
    scale = unit_decision.scale_to_m
    if scale != 1.0:
        tris = [
            tuple(tuple(c * scale for c in p) for p in tri) for tri in tris
        ]  # type: ignore[misc]

    # --- weld -------------------------------------------------------------- #
    tolerance = (
        DEFAULT_WELD_TOLERANCE_M if weld_tolerance is None else weld_tolerance
    )
    tris = weld_vertices(tris, tolerance)

    # --- orientation ------------------------------------------------------- #
    if forward is not None:
        orientation = OrientationDecision(
            forward=forward, source="caller", longitudinal_axis=forward[1]
        )
    else:
        orientation = infer_orientation(tris)
    tris = _rotate_to_ship_axes(tris, orientation.forward)

    # --- degenerates ------------------------------------------------------- #
    before = len(tris)
    tris = [tri for tri in tris if _triangle_area(*tri) > 0.0]
    dropped = before - len(tris)
    if not tris:
        raise HullIngestError("every triangle was degenerate after welding")

    # --- capping the open boundaries, opt-in ------------------------------- #
    #
    # Placed HERE, between degenerate removal and the closure gate, for two
    # reasons. Degenerates have to be gone first because a zero-area triangle
    # is invisible to the edge counter and would make a real boundary look
    # torn; and the gate has to run afterwards, on the capped surface, so that
    # capping is checked by exactly the same test as everything else rather
    # than trusted.
    cap_result = None
    cap_datum = 0.0
    if cap_open_boundaries:
        # Imported inside the function to keep the module graph acyclic:
        # ``hull_cap`` derives its errors from this module's error family, the
        # same arrangement ``brep_tessellate`` uses.
        from digitalmodel.naval_architecture import hull_cap  # noqa: PLC0415

        if draft_m is None:
            raise HullIngestError(
                "capping needs a draft. Without draft_m this stage places the "
                "waterline at the top of the hull and treats it as fully "
                "submerged, so every boundary loop would be at or below the "
                "water and no cap could be shown to leave the displacement "
                "alone. Pass draft_m=, or ingest with force=True instead."
            )
        # The capper works in the pre-origin frame, so the waterline is stated
        # relative to the keel as it stands now. Caps add no new vertices, only
        # new triangles over existing ones, so this keel height is the same one
        # the origin block below finds.
        cap_datum = _bounds(tris)[0][2]
        cap_result = hull_cap.cap_boundary_loops(
            tris,
            waterline_z=cap_datum + float(draft_m),
            allow_below_waterline=cap_below_waterline,
        )
        if cap_result.n_caps:
            tris = cap_result.triangles
            note_list.append(
                f"{cap_result.n_caps} open boundary loop(s) were CAPPED, "
                f"adding {cap_result.n_cap_triangles} triangles and "
                f"{cap_result.cap_area:g} m2 of surface; see provenance."
                "cap_loops for where"
            )
            if cap_result.below_waterline:
                note_list.append(
                    "at least one cap lies AT or BELOW the waterline "
                    "(cap_below_waterline was set): displacement_m3 and "
                    "wetted_surface_m2 include surface the source geometry "
                    "did not describe"
                )

    # --- the watertightness gate ------------------------------------------- #
    check = check_surface(tris)
    watertight = check.closed
    if not watertight and not force:
        raise NotWatertightError(
            f"the surface is not closed: {check.open_edge_count} open edges "
            f"and {check.nonmanifold_edge_count} non-manifold edges across "
            f"{check.triangle_count} triangles (weld tolerance "
            f"{tolerance:g} m).\n"
            "snappyHexMesh will mesh a leaky hull without complaint and the "
            "solver will return a confident wrong answer, so this stage stops "
            "here.\n"
            "Options: raise weld_tolerance= if the gaps are numerical; repair "
            "the surface in CAD if they are real; pass "
            "cap_open_boundaries=True if the surface simply stops at deck "
            "level and its openings are closed loops ABOVE the waterline; or "
            "pass force=True to emit the STL anyway with watertight=false "
            "recorded in the manifest."
        )

    if watertight:
        _require_separate_shells(tris)
        tris = orient_consistently(tris)
    else:
        note_list.append(
            "normals were NOT made consistent: that repair assumes a closed "
            "manifold, which this surface is not"
        )

    # --- origin ------------------------------------------------------------ #
    lo, hi = _bounds(tris)
    keel_z = lo[2]
    centre_y = 0.5 * (lo[1] + hi[1])
    tris = [
        tuple((p[0], p[1] - centre_y, p[2] - keel_z) for p in tri) for tri in tris
    ]  # type: ignore[misc]

    lo, hi = _bounds(tris)
    depth = hi[2] - lo[2]
    if draft_m is None:
        waterline_z = hi[2]
        draft_source = "assumed_full_hull_depth"
        note_list.append(
            "no draft was supplied, so the waterline was placed at the top of "
            "the hull and the hull treated as fully submerged; "
            "wetted_surface_m2 and displacement_m3 are for that condition"
        )
    else:
        waterline_z = float(draft_m)
        draft_source = "caller"
        if waterline_z > depth + tolerance:
            note_list.append(
                f"the requested draft {waterline_z:g} m exceeds the hull depth "
                f"{depth:g} m; the hull is fully submerged at this draft"
            )

    wet = _waterline_points(tris, waterline_z)
    if wet:
        x_ap = min(p[0] for p in wet)
        origin_method = "aft_extremity_of_the_wetted_surface"
    else:  # pragma: no cover - only for a waterline below the keel
        x_ap = lo[0]
        origin_method = "aft_extremity_of_the_hull"
        note_list.append(
            "nothing lies below the waterline; the origin fell back to the "
            "aft extremity of the whole hull"
        )
    tris = [
        tuple((p[0] - x_ap, p[1], p[2]) for p in tri) for tri in tris
    ]  # type: ignore[misc]

    # --- measure ----------------------------------------------------------- #
    wet = _waterline_points(tris, waterline_z)
    line = [p[0] for p in wet if p[2] == waterline_z]
    if line and max(line) - min(line) <= tolerance:
        # The plane only touches the hull at one station (a sloping deck's
        # high edge, say). At the top of the hull that is the fully submerged
        # case; anywhere else the length is undefined, so refuse it.
        if waterline_z < hi[2] - tolerance:
            raise HullIngestError(
                f"the waterline at {waterline_z:g} m meets the hull at a single "
                "station; give a draft_m that cuts the hull"
            )
        line = []
    if wet:
        lpp = max(line) - min(line) if line else hi[0] - lo[0]
        beam = max(p[1] for p in wet) - min(p[1] for p in wet)
    else:  # pragma: no cover
        lpp = hi[0] - lo[0]
        beam = hi[1] - lo[1]

    wetted = wetted_surface_area(tris, waterline_z)
    displacement = enclosed_volume(tris, waterline_z)
    lo, hi = _bounds(tris)

    # --- emit -------------------------------------------------------------- #
    out = Path(out_dir)
    out.mkdir(parents=True, exist_ok=True)
    stl_file = f"{stl_name}.stl"

    # The placement, recorded exactly as applied. x_ap was measured after the
    # y/z translation, but neither of those touches x, so the three shifts
    # compose into one vector without approximation.
    transform = HullTransform(
        scale_to_m=unit_decision.scale_to_m,
        forward=orientation.forward,
        offset=(-x_ap, -centre_y, -keel_z),
    )
    manifest = HullManifest(
        source_file=resolved_name,
        source_sha256=digest,
        units_in=unit_decision.units,
        scale_to_m=unit_decision.scale_to_m,
        orientation=dict(OUTPUT_ORIENTATION),
        origin=OUTPUT_ORIGIN,
        lpp_m=lpp,
        beam_m=beam,
        draft_m=waterline_z,
        wetted_surface_m2=wetted,
        displacement_m3=displacement,
        watertight=watertight,
        n_triangles=len(tris),
        bbox_min_m=[lo[0], lo[1], lo[2]],
        bbox_max_m=[hi[0], hi[1], hi[2]],
        units_source=unit_decision.source,
        units_note=unit_decision.note,
        orientation_source=orientation.source,
        forward_axis_in=orientation.forward,
        orientation_note=orientation.note,
        origin_method=origin_method,
        draft_source=draft_source,
        length_measure=(
            "waterline length at the stated draft, used as a proxy for Lpp"
            if line else "fully submerged hull length, no waterline intersection"
        ),
        open_edge_count=check.open_edge_count,
        nonmanifold_edge_count=check.nonmanifold_edge_count,
        degenerate_removed=dropped,
        weld_tolerance_m=tolerance,
        forced=bool(force and not watertight),
        capped=bool(cap_result is not None and cap_result.n_caps),
        cap_triangles_added=(
            cap_result.n_cap_triangles if cap_result is not None else 0
        ),
        cap_area_m2=cap_result.cap_area if cap_result is not None else 0.0,
        cap_below_waterline=(
            bool(cap_result.below_waterline) if cap_result is not None else False
        ),
        cap_loops=(
            cap_result.loop_records(z_datum=cap_datum)
            if cap_result is not None
            else []
        ),
        stl_file=stl_file,
        source_layers=list(source_layers or []),
        notes=note_list,
        transform=transform.to_dict(),
        tessellation=copy.deepcopy(tessellation),
        appendage_tessellation=copy.deepcopy(appendage_tessellation or {}),
    )
    with TemporaryDirectory(dir=out) as directory:
        stage = Path(directory)
        if appendages:
            from digitalmodel.naval_architecture import (  # noqa: PLC0415
                hull_regions,
            )

            regions_block = hull_regions.ingest_appendages(
                appendages,
                out_dir=stage,
                transform=transform,
                hull_triangles=tris,
                hull_name=stl_name,
                hull_stl_file=stl_file,
                hull_check=check,
                waterline_z=waterline_z,
                weld_tolerance=tolerance,
                force=force,
                subdivision_depth=subdivision_depth,
            )
            manifest = replace(
                manifest, regions=regions_block,
                notes=note_list + regions_block["union"]["notes"],  # type: ignore[index]
            )
        write_stl(tris, stage / stl_file, name=stl_name)
        record = manifest.write(stage / f"{stl_name}_manifest.json")
        _publish_export(stage, out, record)
    return manifest


def ingest_3dm(
    path: Path | str,
    out_dir: Path | str,
    *,
    layers: Optional[Iterable[str]] = None,
    units_in: Optional[str] = None,
    force_units: bool = False,
    forward: Optional[str] = None,
    draft_m: Optional[float] = None,
    weld_tolerance: Optional[float] = None,
    force: bool = False,
    cap_open_boundaries: bool = False,
    cap_below_waterline: bool = False,
    stl_name: str = "hull",
    tessellate_breps: bool = False,
    linear_deflection: Optional[float] = None,
    appendage_layers: Optional[Mapping[str, Sequence[str]]] = None,
    subdivision_depth: Optional[int] = None,
    allow_partial_mesh: bool = False,
) -> HullManifest:
    """Ingest a Rhino ``.3dm`` hull into a normalised STL plus its manifest.

    ``layers`` restricts which Rhino layers contribute geometry. Real client
    files routinely carry the hull alongside cranes, accommodation blocks and
    traced 2D drawings, and ingesting all of it produces a "hull" that is not
    one; the layer report on ``Rhino3dmGeometry`` is there to make choosing
    easy.

    ``tessellate_breps`` opts in to the CAD-kernel fallback for files that
    carry no cached render meshes. See :func:`read_3dm_triangles` for why it is
    never automatic. The actual route and cached face coverage are recorded in
    ``provenance.tessellation``. ``linear_deflection`` is recorded there only
    when the kernel executed, using its effective value in file units.

    ``cap_open_boundaries`` opts in to closing a hull surface that stops at
    deck level. See :func:`ingest_triangles` and ``hull_cap``.

    ``appendage_layers`` maps a region name to the layers that make it up --
    ``{"rudder": ["Rudder"], "boss": ["Boss"]}``. Each region is read in its
    OWN pass rather than in one pass filtered afterwards, and that is a
    correctness requirement, not an optimisation: the Brep route SEWS every
    selected face into a single shell, so reading the hull and the rudder
    together would try to sew two bodies that merely intersect into one, and
    would either fail or produce a shell that is not either of them.
    It needs explicit hull ``layers``: without them the hull would read every
    layer, the appendage layers included (NA-17).

    ``allow_partial_mesh`` is passed to :func:`read_3dm_triangles`.
    """
    appendage_triangles, appendage_tessellation = _read_appendage_layers(
        path,
        layers=layers,
        appendage_layers=appendage_layers,
        tessellate_breps=tessellate_breps,
        linear_deflection=linear_deflection,
        allow_partial_mesh=allow_partial_mesh,
    )
    geometry = read_3dm_triangles(
        path,
        layers=layers,
        tessellate_breps=tessellate_breps,
        linear_deflection=linear_deflection,
        allow_partial_mesh=allow_partial_mesh,
    )
    used = sorted(geometry.layer_triangles)
    notes = [f"read {len(geometry.triangles)} triangles via {geometry.source}"]
    if geometry.source == "occ-rebuild":
        notes.append(
            "trimmed NURBS Breps were rebuilt in the OpenCASCADE kernel "
            "(brep_tessellate); triangles are an approximation of the NURBS "
            "surface, not the modeller's own tessellation"
        )
    else:
        notes.append(
            f"cached render meshes on {geometry.cached_mesh_faces}/"
            f"{geometry.brep_faces} selected Brep faces; "
            f"{geometry.objects_meshed}/{geometry.objects_total} objects "
            "provided triangles"
        )
        if tessellate_breps:
            notes.append(
                "CAD fallback was enabled but unused; linear_deflection was "
                "not applied. Varying it does not test tessellation convergence."
            )
    if geometry.declared_units is None:
        notes.append("the file did not declare a usable unit system")
    return ingest_triangles(
        geometry.triangles,
        out_dir,
        source_path=Path(path),
        declared_units=geometry.declared_units,
        units_in=units_in,
        force_units=force_units,
        forward=forward,
        draft_m=draft_m,
        weld_tolerance=weld_tolerance,
        force=force,
        cap_open_boundaries=cap_open_boundaries,
        cap_below_waterline=cap_below_waterline,
        stl_name=stl_name,
        source_layers=used,
        notes=notes,
        appendages=appendage_triangles,
        subdivision_depth=subdivision_depth,
        tessellation=geometry.to_provenance(),
        appendage_tessellation=appendage_tessellation,
    )


def _read_appendage_layers(
    path: Path | str,
    *,
    layers: Optional[Iterable[str]],
    appendage_layers: Optional[Mapping[str, Sequence[str]]],
    tessellate_breps: bool,
    linear_deflection: Optional[float],
    allow_partial_mesh: bool,
) -> Tuple[Optional[Dict[str, List[Tri]]], Dict[str, Dict[str, object]]]:
    """One read per appendage region, with the hull/appendage overlap refused.

    A layer named in both places would be meshed twice, once as part of the
    hull and once as a body sitting exactly on top of it. snappyHexMesh would
    take the union of a thing with itself, which is the thing -- and the
    wetted-area accounting would then report the duplicate as occluded and be
    right about the area while being wrong about the model. Better to stop.
    """
    if not appendage_layers:
        return None, {}
    hull_layers = _normalise_layer_filter(layers)
    if hull_layers is None:
        raise HullIngestError(
            "appendage_layers needs an explicit hull layer list in layers: the hull "
            "would otherwise read every layer, including those of the appendages, "
            "and emit the same geometry twice"
        )
    out: Dict[str, List[Tri]] = {}
    records: Dict[str, Dict[str, object]] = {}
    for region in sorted(appendage_layers):
        wanted = _normalise_layer_filter(appendage_layers[region])
        if not wanted:
            raise HullIngestError(
                f"appendage region {region!r} names no layers"
            )
        clash = sorted(wanted & hull_layers)
        if clash:
            raise HullIngestError(
                f"layer(s) {clash} are claimed by BOTH the hull and the "
                f"appendage region {region!r}; the same geometry would be "
                "emitted twice, as the hull and as a body lying on it"
            )
        geometry = read_3dm_triangles(
            path,
            layers=appendage_layers[region],
            tessellate_breps=tessellate_breps,
            linear_deflection=linear_deflection,
            allow_partial_mesh=allow_partial_mesh,
        )
        out[region] = geometry.triangles
        records[region] = geometry.to_provenance()
    return out, records
