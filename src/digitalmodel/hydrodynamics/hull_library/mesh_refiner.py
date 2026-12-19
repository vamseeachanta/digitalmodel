"""Refine and coarsen hull panel meshes for convergence sensitivity.

ABOUTME: Provides mesh subdivision (refine_mesh), quality metrics, and mesh
family generation for convergence studies in diffraction analysis. Pairs with
coarsen_mesh.py for the coarsening direction.

Algorithm (refine_mesh):
1. For each quad panel [v0, v1, v2, v3], insert edge midpoints and a center.
2. Create 4 sub-quads preserving CCW winding order.
3. Deduplicate vertices via edge midpoint cache + np.unique.
4. Remove degenerate panels (< 3 unique vertices).
5. Repeat for requested number of levels (4^levels panel multiplier).
"""

from __future__ import annotations

import logging
import math
from dataclasses import dataclass
from pathlib import Path

import numpy as np

from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import PanelMesh

logger = logging.getLogger(__name__)

# Explicit panel keys written by mesh_cutouts._assemble; ordinary lists are
# mesh metadata, regardless of whether their length matches the panel count.
_PANEL_CLASSIFICATION_KEYS = ("moonpool_wall", "moonpool_index")


@dataclass(frozen=True)
class MeshQualityMetrics:
    """Quality metrics for a panel mesh."""

    panel_count: int
    vertex_count: int
    min_area: float
    max_area: float
    mean_area: float
    total_area: float
    min_aspect_ratio: float
    max_aspect_ratio: float
    mean_aspect_ratio: float
    degenerate_count: int  # panels with area < 1e-6 m^2


@dataclass
class MeshFamilyMember:
    """A single member of a mesh convergence family."""

    mesh: PanelMesh
    level_name: str  # e.g. "coarse", "medium", "fine", "very_fine"
    factor: float  # density factor relative to source (0.25, 0.5, 1.0, 2.0, 4.0)
    metrics: MeshQualityMetrics
    panel_ratio: float | None = None  # panels divided by source panels, as built


def refine_mesh(mesh: PanelMesh, levels: int = 1) -> PanelMesh:
    """Subdivide each quad panel into 4 sub-quads by inserting midpoints.

    Apply ``levels`` times, welding vertices and removing collapsed children.
    The panel-aligned ``moonpool_wall`` and ``moonpool_index`` lists defined by
    ``mesh_cutouts._assemble`` follow retained children in panel order. Other
    metadata (including cumulative ``cutouts``) is carried unchanged.

    Generated geometry is governed by child edge spacing relative to coordinate
    magnitude (floating-point resolution) and the absolute ten-decimal-place
    welding in ``_subdivide_once``. Children with fewer than three distinct
    vertex indices after welding are removed. For a planar rectangle, each
    level halves both edge lengths and quarters the child area. Resolved
    children can therefore fall below the advisory area threshold documented
    in ``compute_quality_metrics`` and remain in the mesh. Normal computation
    also inherits the small-cross-product fallback in ``PanelMesh``.

    Args:
        mesh: Source panel mesh to refine.
        levels: Number of subdivision levels (each level multiplies panels by 4).

    Returns:
        A new PanelMesh with refined geometry.

    Raises:
        ValueError: If *levels* is less than 1 or classifications do not align.
    """
    if levels < 1:
        raise ValueError(f"levels must be >= 1, got {levels}")

    result = mesh
    for _ in range(levels):
        result = _subdivide_once(result)
    return result


def _subdivide_once(mesh: PanelMesh) -> PanelMesh:
    """Single level of quad subdivision."""
    classifications = {}
    for key in _PANEL_CLASSIFICATION_KEYS:
        if key not in mesh.metadata:
            continue
        try:
            values = np.asarray(mesh.metadata[key])
        except (TypeError, ValueError) as exc:
            raise ValueError(f"{key} must be a panel-aligned sequence") from exc
        if values.shape != (mesh.n_panels,):
            raise ValueError(f"{key} must have one entry per source panel")
        classifications[key] = values.tolist()
    verts = mesh.vertices.copy()
    new_verts_list: list[np.ndarray] = list(verts)
    new_panels: list[list[int]] = []
    parents: list[int] = []

    # Cache for edge midpoints to avoid duplicates.
    # Key: (min_idx, max_idx) -> new vertex index
    edge_cache: dict[tuple[int, int], int] = {}

    def get_midpoint(i: int, j: int) -> int:
        """Get or create edge midpoint vertex."""
        key = (min(i, j), max(i, j))
        if key in edge_cache:
            return edge_cache[key]
        mid = (np.asarray(new_verts_list[i]) + np.asarray(new_verts_list[j])) / 2.0
        idx = len(new_verts_list)
        new_verts_list.append(mid)
        edge_cache[key] = idx
        return idx

    for parent, panel in enumerate(mesh.panels):
        v0, v1, v2, v3 = int(panel[0]), int(panel[1]), int(panel[2]), int(panel[3])

        # Edge midpoints
        m01 = get_midpoint(v0, v1)
        m12 = get_midpoint(v1, v2)
        m23 = get_midpoint(v2, v3)
        m30 = get_midpoint(v3, v0)

        # Center point (average of 4 original vertices)
        center = (
            np.asarray(new_verts_list[v0])
            + np.asarray(new_verts_list[v1])
            + np.asarray(new_verts_list[v2])
            + np.asarray(new_verts_list[v3])
        ) / 4.0
        mc = len(new_verts_list)
        new_verts_list.append(center)

        parents.extend([parent] * 4)
        # 4 sub-quads (preserve CCW winding order)
        new_panels.append([v0, m01, mc, m30])
        new_panels.append([m01, v1, m12, mc])
        new_panels.append([mc, m12, v2, m23])
        new_panels.append([m30, mc, m23, v3])

    vertices = np.array(new_verts_list, dtype=np.float64)
    panels_arr = np.array(new_panels, dtype=np.int32)

    # Deduplicate vertices (round to avoid floating-point duplicates)
    unique_verts, inverse = np.unique(
        np.round(vertices, decimals=10), axis=0, return_inverse=True
    )
    remapped_panels = inverse[panels_arr]

    # Remove degenerate panels (fewer than 3 unique vertices)
    valid: list[np.ndarray] = []
    retained_parents: list[int] = []
    for parent, p in zip(parents, remapped_panels):
        if len(set(int(x) for x in p)) >= 3:
            valid.append(p)
            retained_parents.append(parent)

    valid_panels = (
        np.array(valid, dtype=np.int32)
        if valid
        else np.empty((0, 4), dtype=np.int32)
    )

    return PanelMesh(
        vertices=unique_verts,
        panels=valid_panels,
        normals=None,
        panel_areas=None,
        panel_centers=None,
        name=f"{mesh.name}_refined",
        format_origin=mesh.format_origin,
        symmetry_plane=mesh.symmetry_plane,
        reference_point=list(mesh.reference_point),
        metadata={
            **mesh.metadata,
            **{
                key: [values[p] for p in retained_parents]
                for key, values in classifications.items()
            },
            "refinement_levels": mesh.metadata.get("refinement_levels", 0) + 1,
        },
    )


def compute_quality_metrics(mesh: PanelMesh) -> MeshQualityMetrics:
    """Compute quality metrics for a panel mesh.

    ``degenerate_count`` is the existing absolute advisory count of areas
    strictly below 1e-6 in squared coordinate units (m^2 for metre coordinates).
    It does not remove panels or impose a source-quality acceptance floor.
    Subdivision and uniform scaling change this count as child area scales
    with the square of edge length. Collapse removal is handled separately
    by ``_subdivide_once`` using distinct welded vertex indices; aspect ratio
    statistics alone do not qualify a mesh.

    Args:
        mesh: The panel mesh to analyse.

    Returns:
        MeshQualityMetrics with panel areas, aspect ratios, and degenerate count.
    """
    areas = mesh.panel_areas
    aspect_ratios = _compute_aspect_ratios(mesh)

    return MeshQualityMetrics(
        panel_count=mesh.n_panels,
        vertex_count=mesh.n_vertices,
        min_area=float(np.min(areas)) if len(areas) > 0 else 0.0,
        max_area=float(np.max(areas)) if len(areas) > 0 else 0.0,
        mean_area=float(np.mean(areas)) if len(areas) > 0 else 0.0,
        total_area=float(np.sum(areas)),
        min_aspect_ratio=float(np.min(aspect_ratios)) if len(aspect_ratios) > 0 else 0.0,
        max_aspect_ratio=float(np.max(aspect_ratios)) if len(aspect_ratios) > 0 else 0.0,
        mean_aspect_ratio=float(np.mean(aspect_ratios)) if len(aspect_ratios) > 0 else 0.0,
        degenerate_count=int(np.sum(areas < 1e-6)),
    )


def _compute_aspect_ratios(mesh: PanelMesh) -> np.ndarray:
    """Compute max_edge / min_edge for each panel."""
    ratios = np.zeros(mesh.n_panels, dtype=np.float64)
    for i in range(mesh.n_panels):
        verts = mesh.vertices[mesh.panels[i]]
        edges: list[float] = []
        for j in range(4):
            edge_len = float(np.linalg.norm(verts[(j + 1) % 4] - verts[j]))
            if edge_len > 1e-12:
                edges.append(edge_len)
        if len(edges) >= 2:
            ratios[i] = max(edges) / min(edges)
        else:
            ratios[i] = float("inf")
    return ratios


def generate_mesh_family(
    source_mesh: PanelMesh,
    factors: list[float] | None = None,
) -> list[MeshFamilyMember]:
    """Generate a family of meshes at different density levels.

    Args:
        source_mesh: The base mesh (factor=1.0).
        factors: Density multipliers. Default [0.25, 0.5, 1.0, 2.0, 4.0].
            factor < 1.0 -> coarsen, factor > 1.0 -> refine, factor == 1.0 -> original.
            For classified sources, pass explicit identity/refinement factors
            whenever the defaults would reduce panel count. Below-unity factors
            remain valid if the four-panel target floor leaves the source unchanged.
            Refinement splits each panel into four, so a factor above 1 gives
            the nearest power of 4 (at least 4): factor 2.0 gives 4 times the
            panels. ``MeshFamilyMember.panel_ratio`` and the mesh metadata key
            ``density_factor`` hold the ratio as built; ``factor`` is the
            request (HL-19).

    Returns:
        List of MeshFamilyMember sorted by ascending panel count.

    Raises:
        ValueError: If a factor is not finite and > 0.
        ValueError: If the coarsening target is below the source panel count for
            a mesh with known panel classifications. The coarsening backends do
            not map those fields.
    """
    if factors is None:
        factors = [0.25, 0.5, 1.0, 2.0, 4.0]
    for factor in factors:
        if not (math.isfinite(factor) and factor > 0):
            raise ValueError(f"factors must be finite and > 0, got {factor!r}")

    from digitalmodel.hydrodynamics.hull_library.coarsen_mesh import coarsen_mesh

    level_names = {
        0.25: "very_coarse",
        0.5: "coarse",
        1.0: "medium",
        2.0: "fine",
        4.0: "very_fine",
    }

    family: list[MeshFamilyMember] = []
    base_panels = source_mesh.n_panels

    for factor in sorted(factors):
        if abs(factor - 1.0) < 1e-6:
            # Original mesh
            mesh = PanelMesh(
                vertices=source_mesh.vertices.copy(),
                panels=source_mesh.panels.copy(),
                normals=None,
                panel_areas=None,
                panel_centers=None,
                name=f"{source_mesh.name}_{base_panels}p",
                format_origin=source_mesh.format_origin,
                symmetry_plane=source_mesh.symmetry_plane,
                reference_point=list(source_mesh.reference_point),
                metadata=dict(source_mesh.metadata),
            )
        elif factor < 1.0:
            target_panels = max(4, int(base_panels * factor))
            # Backends omit classifications only when the target reduces the
            # mesh; targets at or above the source count return it unchanged.
            if target_panels < base_panels and any(
                key in source_mesh.metadata for key in _PANEL_CLASSIFICATION_KEYS
            ):
                raise ValueError("Cannot coarsen meshes with panel classifications")
            # Coarsen
            mesh = coarsen_mesh(
                source_mesh, target_panels=target_panels, preserve_features=True
            )
            mesh = PanelMesh(
                vertices=mesh.vertices,
                panels=mesh.panels,
                normals=None,
                panel_areas=None,
                panel_centers=None,
                name=f"{source_mesh.name}_{mesh.n_panels}p",
                format_origin=mesh.format_origin,
                symmetry_plane=mesh.symmetry_plane,
                reference_point=list(mesh.reference_point),
                metadata=dict(mesh.metadata),
            )
        else:
            # Refine: levels = round(log4(factor)), minimum 1
            levels = max(1, round(math.log(factor) / math.log(4)))
            mesh = refine_mesh(source_mesh, levels=levels)
            mesh = PanelMesh(
                vertices=mesh.vertices,
                panels=mesh.panels,
                normals=None,
                panel_areas=None,
                panel_centers=None,
                name=f"{source_mesh.name}_{mesh.n_panels}p",
                format_origin=mesh.format_origin,
                symmetry_plane=mesh.symmetry_plane,
                reference_point=list(mesh.reference_point),
                metadata=dict(mesh.metadata),
            )

        # Each member owns its classification lists, including backend no-ops.
        for key in _PANEL_CLASSIFICATION_KEYS:
            if key in mesh.metadata:
                mesh.metadata[key] = list(mesh.metadata[key])

        panel_ratio = mesh.n_panels / base_panels
        mesh.metadata["density_factor"] = panel_ratio
        level_name = level_names.get(factor, f"x{factor:.1f}")
        metrics = compute_quality_metrics(mesh)

        family.append(
            MeshFamilyMember(
                mesh=mesh,
                level_name=level_name,
                factor=factor,
                metrics=metrics,
                panel_ratio=panel_ratio,
            )
        )

        logger.info(
            "Mesh family %s: %d panels, area range [%.4f, %.4f], "
            "aspect ratio max %.1f",
            level_name,
            metrics.panel_count,
            metrics.min_area,
            metrics.max_area,
            metrics.max_aspect_ratio,
        )

    return sorted(family, key=lambda m: m.metrics.panel_count)


def export_mesh_family(
    family: list[MeshFamilyMember],
    output_dir: Path,
) -> list[Path]:
    """Export unclassified members of a mesh family as GDF files.

    GDFHandler.write serializes geometry and symmetry, without the known
    panel classifications. Reject classified families before writing any files.

    Args:
        family: List of mesh family members to export.
        output_dir: Directory to write GDF files into.

    Returns:
        List of output file paths.

    Raises:
        ValueError: If any member carries known panel classifications.
    """
    if any(
        key in member.mesh.metadata
        for member in family
        for key in _PANEL_CLASSIFICATION_KEYS
    ):
        raise ValueError("GDF family export cannot preserve panel classifications")

    from digitalmodel.hydrodynamics.bemrosetta.mesh.gdf_handler import GDFHandler

    output_dir.mkdir(parents=True, exist_ok=True)
    handler = GDFHandler()
    paths: list[Path] = []

    for member in family:
        filename = f"{member.mesh.name}.gdf"
        path = output_dir / filename
        handler.write(member.mesh, path)
        paths.append(path)
        logger.info("Exported %s: %s", member.level_name, path)

    return paths


def _ratio_text(member: MeshFamilyMember) -> str:
    """Panel ratio as built, or n/a for a member made without it."""
    return "n/a" if member.panel_ratio is None else f"{member.panel_ratio:.2f}"


def convergence_summary(family: list[MeshFamilyMember]) -> str:
    """Generate a text summary table of mesh family for convergence studies.

    Args:
        family: List of mesh family members (should be sorted by panel count).

    Returns:
        Markdown-formatted table string.
    """
    lines = [
        "| Level | Factor | Panel ratio | Panels | Vertices | Min Area | Max Area "
        "| Mean Area | Total Area | Max AR | Degen |",
        "|-------|--------|-------------|--------|----------|----------|----------"
        "|-----------|------------|--------|-------|",
    ]
    for m in family:
        q = m.metrics
        lines.append(
            f"| {m.level_name} | {m.factor:.2f} | {_ratio_text(m)} | {q.panel_count} "
            f"| {q.vertex_count} | {q.min_area:.4f} | {q.max_area:.4f} "
            f"| {q.mean_area:.4f} | {q.total_area:.1f} "
            f"| {q.max_aspect_ratio:.1f} | {q.degenerate_count} |"
        )
    return "\n".join(lines)


__all__ = [
    "MeshQualityMetrics",
    "MeshFamilyMember",
    "refine_mesh",
    "compute_quality_metrics",
    "generate_mesh_family",
    "export_mesh_family",
    "convergence_summary",
]
