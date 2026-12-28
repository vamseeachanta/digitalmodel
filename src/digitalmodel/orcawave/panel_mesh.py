"""
ABOUTME: Panel mesh utilities for OrcaWave diffraction analysis.
Read/write WAMIT GDF panel format, compute mesh quality metrics
(aspect ratio, skewness, normal consistency), waterplane area,
displaced volume, and automatic refinement suggestions.
"""

from math import hypot
from typing import Literal, List, Tuple

import numpy as np
from pydantic import BaseModel, ConfigDict, Field, field_validator

from digitalmodel.common import validate


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------


class PanelQuad(BaseModel):
    """A single quadrilateral panel defined by 4 vertices."""

    model_config = ConfigDict(revalidate_instances="always")

    vertices: List[List[float]] = Field(
        ...,
        description="4 vertices, each [x, y, z]",
        min_length=4,
        max_length=4,
    )


    @field_validator("vertices", mode="before")
    @classmethod
    def finite_coordinates(cls, vertices):
        """Require four finite real XYZ triples before any float conversion."""
        coords = validate.finite_values("vertices", vertices)
        if coords.shape != (4, 3):
            raise ValueError("vertices must be four XYZ triples")
        return coords.tolist()


class MeshQualityMetrics(BaseModel):
    """Quality metrics for one panel."""

    panel_index: int
    area: float = Field(..., description="Panel area in m^2")
    aspect_ratio: float = Field(..., description="Max edge / min edge")
    skewness: float = Field(
        ...,
        description="Deviation from ideal shape, 0=perfect, 1=degenerate",
    )
    normal: List[float] = Field(..., description="Unit outward normal [nx, ny, nz]")
    normal_consistent: bool = Field(
        default=True,
        description="True if normal points outward (positive z for waterplane panels)",
    )


class MeshSummary(BaseModel):
    """Summary statistics for an entire panel mesh."""

    n_panels: int
    total_area: float
    waterplane_area: float
    displaced_volume: float
    mean_aspect_ratio: float
    max_aspect_ratio: float
    mean_skewness: float
    max_skewness: float
    n_inconsistent_normals: int
    refinement_suggestions: List[str] = Field(default_factory=list)


class GDFMesh(BaseModel):
    """Metric WAMIT GDF mesh with dimensional coordinates in metres."""

    model_config = ConfigDict(revalidate_instances="always")

    header: str = Field(default="OrcaWave GDF mesh")
    ulen: float = Field(default=1.0, description="Characteristic length scale")
    gravity: float = Field(default=9.81)
    isx: Literal[0, 1] = Field(default=0, description="X-symmetry flag (0 or 1)")
    isy: Literal[0, 1] = Field(default=0, description="Y-symmetry flag (0 or 1)")
    panels: List[PanelQuad] = Field(default_factory=list)


    @field_validator("isx", "isy", mode="before")
    @classmethod
    def symmetry_flag(cls, value):
        """Symmetry flags are numeric zero or one."""
        return validate.in_range("symmetry flag", value, 0, 1)

    @field_validator("ulen", "gravity", mode="before")
    @classmethod
    def positive_scale(cls, value, info):
        """Require finite positive ULEN (m) and gravity in [9.7, 9.9] m/s²."""
        # WAMIT 7.5 §6.1 uses GRAV to identify the length unit. Apply this
        # metric-only policy both at construction and after a mesh edit.
        if info.field_name == "gravity":
            return validate.in_range("metric gravity (m/s²)", value, 9.7, 9.9)
        return validate.positive(info.field_name, value)


# ---------------------------------------------------------------------------
# GDF I/O
# ---------------------------------------------------------------------------


def read_gdf(text: str) -> GDFMesh:
    """Parse a WAMIT GDF panel-model file.

    Standard GDF layout::

        header line
        ULEN  GRAVITY
        ISX  ISY
        NPAN
        x1 y1 z1  x2 y2 z2  x3 y3 z3  x4 y4 z4
        ...

    Args:
        text: Metric GDF text with positive ULEN, gravity in [9.7, 9.9] m/s²
            (default 9.81), binary symmetry flags and finite XYZ triples.

    Returns:
        Parsed GDFMesh.
    """
    if not isinstance(text, str):
        raise ValueError("Expected GDF text")
    lines = [line.strip() for line in text.strip().splitlines() if line.strip()]
    if len(lines) < 4:
        raise ValueError("GDF requires four header records")
    header = lines[0]

    parts1 = lines[1].split()
    ulen = float(parts1[0])
    gravity = float(parts1[1]) if len(parts1) > 1 else 9.81

    parts2 = lines[2].split()
    isx = int(parts2[0])
    isy = int(parts2[1]) if len(parts2) > 1 else 0

    npan = int(lines[3])

    if npan < 0:
        raise ValueError("NPAN must be nonnegative")
    # WAMIT 7.5 manual section 6.1: free-format vertex coordinates.
    coords = [
        float(x.replace("D", "E").replace("d", "e"))
        for line in lines[4:]
        for x in line.split()
    ]
    if len(coords) != 12 * npan or not np.all(np.isfinite(coords)):
        raise ValueError("GDF body must contain exactly 12 * NPAN finite coordinates")
    panels = [
        PanelQuad(vertices=np.array(coords[i : i + 12]).reshape(4, 3).tolist())
        for i in range(0, len(coords), 12)
    ]

    return GDFMesh(
        header=header,
        ulen=ulen,
        gravity=gravity,
        isx=isx,
        isy=isy,
        panels=panels,
    )


def write_gdf(mesh: GDFMesh) -> str:
    """Serialize a GDFMesh to WAMIT GDF format string.

    Args:
        mesh: The panel mesh to write.

    Returns:
        GDF file content.
    """
    lines = [mesh.header]
    lines.append(f" {mesh.ulen:.6f}  {mesh.gravity:.4f}")
    lines.append(f" {mesh.isx}  {mesh.isy}")
    lines.append(f" {len(mesh.panels)}")

    for panel in mesh.panels:
        coords = []
        for v in panel.vertices:
            coords.extend(v)
        lines.append("  ".join(f"{c:12.6f}" for c in coords))

    return "\n".join(lines) + "\n"


# ---------------------------------------------------------------------------
# Geometry helpers
# ---------------------------------------------------------------------------


def _triangle_area_and_normal(
    p0: np.ndarray,
    p1: np.ndarray,
    p2: np.ndarray,
) -> Tuple[float, np.ndarray]:
    """Area and unit normal for a triangle."""
    e1 = p1 - p0
    e2 = p2 - p0
    cross = np.cross(e1, e2)
    area = 0.5 * np.linalg.norm(cross)
    normal = cross / max(np.linalg.norm(cross), 1e-30)
    return float(area), normal


def compute_panel_quality(panel: PanelQuad, panel_index: int = 0) -> MeshQualityMetrics:
    """Compute quality metrics for a single quadrilateral panel.

    Args:
        panel: The quadrilateral panel.
        panel_index: Index for identification.

    Returns:
        MeshQualityMetrics for the panel.
    """
    v = [np.array(pt) for pt in panel.vertices]

    # Area: sum of two triangles
    a1, n1 = _triangle_area_and_normal(v[0], v[1], v[2])
    a2, n2 = _triangle_area_and_normal(v[0], v[2], v[3])
    area = a1 + a2
    normal = n1 * a1 + n2 * a2
    norm_len = np.linalg.norm(normal)
    normal = normal / max(norm_len, 1e-30)

    # Edge lengths
    edges = [
        np.linalg.norm(v[1] - v[0]),
        np.linalg.norm(v[2] - v[1]),
        np.linalg.norm(v[3] - v[2]),
        np.linalg.norm(v[0] - v[3]),
    ]
    min_edge = min(edges) if min(edges) > 0 else 1e-30
    max_edge = max(edges)
    aspect_ratio = max_edge / min_edge

    # Skewness: deviation of diagonals from equal length
    d1 = np.linalg.norm(v[2] - v[0])
    d2 = np.linalg.norm(v[3] - v[1])
    max_diag = max(d1, d2, 1e-30)
    skewness = abs(d1 - d2) / max_diag

    # Normal consistency: for submerged panels, normal should point outward
    # Use heuristic: centroid below waterline should have outward normals
    centroid_z = np.mean([v_i[2] for v_i in v])
    # For waterplane panels (z ~ 0), normal should be positive z
    normal_consistent = True
    if abs(centroid_z) < 0.01:
        normal_consistent = normal[2] >= 0

    return MeshQualityMetrics(
        panel_index=panel_index,
        area=area,
        aspect_ratio=aspect_ratio,
        skewness=skewness,
        normal=normal.tolist(),
        normal_consistent=normal_consistent,
    )


# Metric GDF export rounding (up to 0.326 micrometres in WAMIT test05s).
_SYMMETRY_TOL_M = 5e-7


def _quarter_circle_seam(edges):
    """Two opposite discretisations of one horizontal rim (WAMIT moonpool)."""
    first = edges[0][0]
    radius = hypot(*first[:2])
    paths = ([], [])
    for a, b in edges:
        for x, y, z in (a, b):
            if z != first[2] or abs(hypot(x, y) - radius) > _SYMMETRY_TOL_M:
                return False
        # Orient both chains from the x axis to the y axis.
        if a[1] < b[1]:
            paths[0].append((a, b))
        else:
            paths[1].append((b, a))
    for path in paths:
        if len(path) < 2:
            return False
        path.sort(key=lambda edge: edge[0][1])
        if any(left[1] != right[0] for left, right in zip(path, path[1:])):
            return False
    start, end = paths[0][0][0], paths[0][-1][1]
    return (abs(start[1]) <= _SYMMETRY_TOL_M and abs(end[0]) <= _SYMMETRY_TOL_M
            and start == paths[1][0][0] and end == paths[1][-1][1])


def _shells(mesh: GDFMesh, *, allow_boundary: bool):
    """Group finite GDF faces by shared edges, optionally allowing waterline and symmetry edges."""
    if not isinstance(allow_boundary, bool):
        raise ValueError("allow_boundary must be a boolean")
    edges = {}
    neighbours = [set() for _ in mesh.panels]
    for i, panel in enumerate(mesh.panels):
        vertices = [tuple(v) for v in panel.vertices]
        for a, b in zip(vertices, vertices[1:] + vertices[:1]):
            if a == b:  # GDF triangle
                continue
            if (a, b) in edges:
                raise ValueError("Duplicate directed edge or inconsistent normals")
            edges[a, b] = i
    unmatched = []
    for (a, b), i in edges.items():
        if (b, a) in edges:
            neighbours[i].add(edges[b, a])
        elif not (allow_boundary and (
            a[2] == b[2] == 0
            or (mesh.isx and max(abs(a[0]), abs(b[0])) <= _SYMMETRY_TOL_M)
            or (mesh.isy and max(abs(a[1]), abs(b[1])) <= _SYMMETRY_TOL_M)
        )):
            unmatched.append((a, b))
    if unmatched:
        if not (allow_boundary and mesh.isx and mesh.isy and _quarter_circle_seam(unmatched)):
            raise ValueError("Unclosed surface or inconsistent shared-edge normals")
        # The validated rim joins two chord chains of the same shell.
        first = edges[unmatched[0]]
        for edge in unmatched[1:]:
            other = edges[edge]
            neighbours[first].add(other)
            neighbours[other].add(first)

    unseen = set(range(len(mesh.panels)))
    while unseen:
        stack = [unseen.pop()]
        shell = []
        while stack:
            i = stack.pop()
            shell.append(mesh.panels[i])
            for j in neighbours[i] & unseen:
                unseen.remove(j)
                stack.append(j)
        yield shell


def _is_closed_submerged(mesh: GDFMesh) -> bool:
    """Establish zero waterplane only below the C4-WATERLINE 1 mm band."""
    if not mesh.panels or any(
        v[2] >= -0.001 for panel in mesh.panels for v in panel.vertices
    ):
        return False
    try:
        list(_shells(mesh, allow_boundary=True))
    except ValueError:
        return False
    return all(compute_panel_quality(p).area > 0 for p in mesh.panels)


def compute_mesh_summary(mesh: GDFMesh) -> MeshSummary:
    """Compute summary quality metrics for an entire mesh.

    Args:
        mesh: Metric GDF panels with finite XYZ triples, optionally open at
            z=0 or a declared symmetry plane. Each disconnected exterior
            must face outwards. A lone inward mesh retains its signed diagnostic.

    Returns:
        MeshSummary with overall statistics and refinement suggestions.
    """
    # The public models contain mutable lists. Recheck edited coordinates too.
    mesh = GDFMesh.model_validate(mesh)
    metrics = [compute_panel_quality(p, i) for i, p in enumerate(mesh.panels)]

    if not metrics:
        return MeshSummary(
            n_panels=0,
            total_area=0.0,
            waterplane_area=0.0,
            displaced_volume=0.0,
            mean_aspect_ratio=0.0,
            max_aspect_ratio=0.0,
            mean_skewness=0.0,
            max_skewness=0.0,
            n_inconsistent_normals=0,
            refinement_suggestions=["Nonpositive signed volume: empty mesh"],
        )

    for axis, flag in enumerate((mesh.isx, mesh.isy)):
        if flag and any(v[axis] < -_SYMMETRY_TOL_M for p in mesh.panels for v in p.vertices):
            raise ValueError("Coordinates outside declared GDF symmetry half-plane")

    try:
        shells = list(_shells(mesh, allow_boundary=True))
    except ValueError:
        if any(v[2] == 0 for p in mesh.panels for v in p.vertices):
            raise
        # Preserve the missing-waterline diagnostic on incomplete submerged
        # meshes. Scalar producers still require closure.
        shells = [mesh.panels]

    areas = np.array([m.area for m in metrics])
    aspect_ratios = np.array([m.aspect_ratio for m in metrics])
    skewnesses = np.array([m.skewness for m in metrics])

    # Divergence theorem with F=(0,0,z): div(F)=1, V=integral(z*nz dS).
    # Integrate triangles exactly; retain the sign to expose reversed normals.
    vol = 0.0
    waterline_integral = 0.0
    for shell in shells:
        shell_volume = 0.0
        for panel in shell:
            verts = np.asarray(panel.vertices, dtype=float)
            for ids in ((0, 1, 2), (0, 2, 3)):
                tri = verts[list(ids)]
                area_vector = 0.5 * np.cross(tri[1] - tri[0], tri[2] - tri[0])
                shell_volume += tri[:, 2].mean() * area_vector[2]
            # Green's area theorem: the hull top boundary runs opposite the lid.
            # Exclude lids to avoid double counting. Axis closure edges contribute 0.
            if not np.all(np.isclose(verts[:, 2], 0.0, atol=1e-9, rtol=0)):
                for v0, v1 in zip(verts, np.roll(verts, -1, axis=0)):
                    if np.all(np.isclose([v0[2], v1[2]], 0.0, atol=1e-9, rtol=0)):
                        waterline_integral -= 0.5 * (v0[0] * v1[1] - v1[0] * v0[1])
        if len(shells) > 1 and shell_volume <= 0:
            raise ValueError("Each exterior shell requires positive signed volume")
        vol += shell_volume
    wp_area = abs(waterline_integral)

    # Account for symmetry
    sym_factor = 1
    if mesh.isx:
        sym_factor *= 2
    if mesh.isy:
        sym_factor *= 2
    wp_area = validate.finite("waterplane area", wp_area * sym_factor)
    displaced_volume = validate.finite("signed volume", vol * sym_factor)

    n_inconsistent = sum(1 for m in metrics if not m.normal_consistent)

    # Refinement suggestions
    suggestions: List[str] = []
    if wp_area <= 0 and not _is_closed_submerged(mesh):
        suggestions.append(
            "No waterline boundary at z=0: waterplane area is not established"
        )
    if displaced_volume <= 0:
        suggestions.append(
            "Nonpositive signed volume: check outward normals and hull closure"
        )
    if float(aspect_ratios.max()) > 5.0:
        bad = [m.panel_index for m in metrics if m.aspect_ratio > 5.0]
        suggestions.append(
            f"High aspect ratio (>5.0) on {len(bad)} panels: consider splitting"
        )
    if float(skewnesses.max()) > 0.5:
        bad = [m.panel_index for m in metrics if m.skewness > 0.5]
        suggestions.append(
            f"High skewness (>0.5) on {len(bad)} panels: consider reshaping"
        )
    if n_inconsistent > 0:
        suggestions.append(
            f"{n_inconsistent} panels have inconsistent normals: check orientation"
        )
    if len(mesh.panels) < 100:
        suggestions.append(
            "Mesh has fewer than 100 panels: may be too coarse for accurate results"
        )
    if len(mesh.panels) > 5000:
        suggestions.append(
            "Mesh has more than 5000 panels: consider coarsening for efficiency"
        )

    return MeshSummary(
        n_panels=len(mesh.panels),
        total_area=float(areas.sum()) * sym_factor,
        waterplane_area=wp_area,
        displaced_volume=displaced_volume,
        mean_aspect_ratio=float(aspect_ratios.mean()),
        max_aspect_ratio=float(aspect_ratios.max()),
        mean_skewness=float(skewnesses.mean()),
        max_skewness=float(skewnesses.max()),
        n_inconsistent_normals=n_inconsistent,
        refinement_suggestions=suggestions,
    )


def compute_waterplane_area(mesh: GDFMesh) -> float:
    """Calculate waterplane area from oriented waterline edges.

    Args:
        mesh: Outward metric GDF shells with finite XYZ triples, optionally lidless at z=0.

    Returns:
        Waterplane area in m^2 (accounting for symmetry). A closed surface
        wholly below z=-1 mm has zero area (including declared symmetry
        closure); an unavailable waterline raises.
    """
    summary = compute_mesh_summary(mesh)
    if summary.waterplane_area <= 0 and not _is_closed_submerged(mesh):
        raise ValueError("Positive waterplane area requires a waterline boundary at z=0")
    if summary.displaced_volume <= 0:
        raise ValueError("Positive signed volume requires outward normals and hull closure")
    return summary.waterplane_area


def compute_displaced_volume(mesh: GDFMesh) -> float:
    """Calculate displaced volume via the divergence theorem.

    Args:
        mesh: Outward metric GDF shells with finite XYZ triples, optionally lidless at z=0.

    Returns:
        Displaced volume in m^3 (accounting for symmetry).
    """
    summary = compute_mesh_summary(mesh)
    if mesh.panels and summary.waterplane_area <= 0:
        list(_shells(mesh, allow_boundary=True))
    if summary.displaced_volume <= 0:
        raise ValueError("Positive signed volume requires outward normals and hull closure")
    return summary.displaced_volume
