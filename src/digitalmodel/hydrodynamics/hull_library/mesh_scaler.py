"""Scale hull panel meshes to target principal dimensions.

ABOUTME: Provides uniform, parametric, and target-dimension scaling for hull
panel meshes used in diffraction analysis. Includes validation of scaled mesh
quality (degenerate panels, aspect ratios, normal consistency) and GDF export.
"""

from __future__ import annotations

import logging
from dataclasses import dataclass
from pathlib import Path

import numpy as np

from digitalmodel.common import validate
from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import (
    MeshFormat,
    PanelMesh,
)

logger = logging.getLogger(__name__)


@dataclass(frozen=True)
class ScaleDimensions:
    """Principal dimensions for scaling."""

    length_m: float
    beam_m: float
    draft_m: float

    def __post_init__(self) -> None:
        # HL-07: NaN fails every comparison, so finiteness is checked first.
        for label in ("length_m", "beam_m", "draft_m"):
            value = getattr(self, label)
            if not np.isfinite(value) or value <= 0:
                raise ValueError(f"{label} must be finite and positive, got {value}")


@dataclass(frozen=True)
class ScaleResult:
    """Result of a scaling operation with validation metrics."""

    mesh: PanelMesh
    scale_factors: tuple[float, float, float]
    source_dims: ScaleDimensions
    target_dims: ScaleDimensions
    validation: dict


def scale_mesh_uniform(mesh: PanelMesh, factor: float) -> PanelMesh:
    """Scale mesh uniformly by a single factor.

    Preserves aspect ratios. All XYZ coordinates multiplied by *factor*.
    Panel topology is unchanged; normals, areas, and centers are recomputed.

    Args:
        mesh: Source panel mesh.
        factor: Uniform scale factor (must be positive).

    Returns:
        New PanelMesh with scaled geometry.

    Raises:
        ValueError: If *factor* is not positive.
    """
    if not np.isfinite(factor) or factor <= 0:
        raise ValueError(
            f"Uniform scale factor must be finite and positive, got {factor}"
        )

    scaled_vertices = mesh.vertices * factor
    ref = [r * factor for r in mesh.reference_point]

    return PanelMesh(
        vertices=scaled_vertices,
        panels=mesh.panels.copy(),
        name=f"{mesh.name}_scaled_{factor:.2f}x",
        format_origin=mesh.format_origin,
        symmetry_plane=mesh.symmetry_plane,
        reference_point=ref,
        metadata={**mesh.metadata, "scale_factor": factor, "scale_type": "uniform"},
    )


def scale_mesh_parametric(
    mesh: PanelMesh, sx: float, sy: float, sz: float
) -> PanelMesh:
    """Scale mesh with independent X/Y/Z factors.

    *sx* scales length (X), *sy* scales beam (Y), *sz* scales draft (Z).
    Panel topology is preserved; normals are recomputed from the new vertex
    positions.

    Args:
        mesh: Source panel mesh.
        sx: Scale factor for the X (longitudinal) axis.
        sy: Scale factor for the Y (transverse) axis.
        sz: Scale factor for the Z (vertical) axis.

    Returns:
        New PanelMesh with parametrically scaled geometry.

    Raises:
        ValueError: If any scale factor is not positive.
    """
    for label, val in [("sx", sx), ("sy", sy), ("sz", sz)]:
        if not np.isfinite(val) or val <= 0:
            raise ValueError(
                f"Scale factor {label} must be finite and positive, got {val}"
            )

    scale_array = np.array([sx, sy, sz], dtype=np.float64)
    scaled_vertices = mesh.vertices * scale_array
    ref = [
        mesh.reference_point[0] * sx,
        mesh.reference_point[1] * sy,
        mesh.reference_point[2] * sz,
    ]

    return PanelMesh(
        vertices=scaled_vertices,
        panels=mesh.panels.copy(),
        name=f"{mesh.name}_scaled_{sx:.2f}x{sy:.2f}x{sz:.2f}",
        format_origin=mesh.format_origin,
        symmetry_plane=mesh.symmetry_plane,
        reference_point=ref,
        metadata={
            **mesh.metadata,
            "scale_factors": (sx, sy, sz),
            "scale_type": "parametric",
        },
    )


def scale_mesh_to_target(
    mesh: PanelMesh,
    source_dims: ScaleDimensions,
    target_dims: ScaleDimensions,
) -> ScaleResult:
    """Scale mesh from source dimensions to target dimensions.

    Computes independent X/Y/Z scale factors from the ratio of target to
    source principal dimensions and applies parametric scaling.

    Args:
        mesh: Source panel mesh.
        source_dims: Current principal dimensions of the mesh.
        target_dims: Desired principal dimensions after scaling.

    Returns:
        ScaleResult containing the scaled mesh, applied factors, and
        validation metrics.
    """
    sx = target_dims.length_m / source_dims.length_m
    sy = target_dims.beam_m / source_dims.beam_m
    sz = target_dims.draft_m / source_dims.draft_m

    scaled = scale_mesh_parametric(mesh, sx, sy, sz)
    validation = validate_scaled_mesh(scaled, target_dims)

    logger.info(
        "Scaled mesh '%s': factors (%.3f, %.3f, %.3f), bbox_ok=%s",
        mesh.name,
        sx,
        sy,
        sz,
        validation["bounding_box_ok"],
    )

    return ScaleResult(
        mesh=scaled,
        scale_factors=(sx, sy, sz),
        source_dims=source_dims,
        target_dims=target_dims,
        validation=validation,
    )


def validate_scaled_mesh(
    mesh: PanelMesh,
    target_dims: ScaleDimensions,
    *,
    waterline_z: float = 0.0,
) -> dict:
    """Validate a scaled mesh against target dimensions.

    Checks performed:

    * **bounding_box_ok** -- actual length, beam and draft each within 1%
      of target (relative difference below 0.01). Length is the X extent.
      Beam is the Y extent, or twice the largest Y for a mesh with a Y
      symmetry plane. Draft is ``waterline_z - z_min``, the depth of the
      lowest vertex below the waterline; a mesh whose lowest vertex is at
      or above the waterline gives a draft <= 0 and fails. The default
      ``waterline_z = 0.0`` assumes the waterline is the plane z = 0.
    * **no_degenerate_panels** -- all panel areas exceed 1e-4 m^2.
    * **normals_consistent** -- every normal points outward: the dot product
      of the normal with the vector from the mesh centroid to the panel
      center exceeds -1e-6. A dot product of zero (normal in the plane
      normal to that vector) therefore passes.
    * **max_aspect_ratio** -- worst panel aspect ratio.
    * **high_aspect_panels** -- count of panels with aspect ratio > 10.

    Args:
        mesh: The scaled panel mesh to validate; a ``PanelMesh``.
        target_dims: The intended principal dimensions. Each of
            ``length_m``, ``beam_m`` and ``draft_m`` must be a real scalar
            (booleans, None, complex, text, dates and timedeltas raise);
            a NaN, infinite or non-positive value is not evaluated and
            gives ``bounding_box_ok = False``.
        waterline_z: Z coordinate of the waterline in the mesh frame, m.
            Any finite real scalar; default 0.0.

    Returns:
        Dict with validation results.

    Raises:
        TypeError: *mesh* is not a ``PanelMesh``, or a target dimension or
            *waterline_z* is not a real scalar.
        ValueError: *waterline_z* is not finite, or *waterline_z* or a
            target dimension is a number too large for a float.
    """
    if not isinstance(mesh, PanelMesh):
        raise TypeError(f"mesh must be a PanelMesh, got {type(mesh).__name__}")
    target_values = {
        label: validate.real(f"target_dims.{label}", getattr(target_dims, label))
        for label in ("length_m", "beam_m", "draft_m")
    }
    waterline = validate.finite("waterline_z", waterline_z)

    bb_min, bb_max = mesh.bounding_box

    actual_length = float(bb_max[0] - bb_min[0])
    actual_draft = float(waterline - bb_min[2])

    # Beam: if symmetric about Y, actual beam = 2 * max_y
    if mesh.symmetry_plane and "y" in (mesh.symmetry_plane or "").lower():
        actual_beam = 2.0 * float(bb_max[1])
    else:
        actual_beam = float(bb_max[1] - bb_min[1])

    tol = 0.01

    def _dim_ok(actual: float, target: float) -> bool:
        # HL-07: a non-finite or non-positive target, or a non-finite
        # actual dimension, is not evaluated and therefore not a pass.
        if not (np.isfinite(target) and target > 0 and np.isfinite(actual)):
            return False
        return abs(actual - target) / target < tol

    length_ok = _dim_ok(actual_length, target_values["length_m"])
    beam_ok = _dim_ok(actual_beam, target_values["beam_m"])
    draft_ok = _dim_ok(actual_draft, target_values["draft_m"])

    # Degenerate panels (an empty mesh has no valid panels: not a pass)
    min_area = 1e-4
    areas = mesh.panel_areas
    has_panels = mesh.n_panels > 0
    no_degenerate = has_panels and bool(np.all(areas > min_area))
    degenerate_count = int(np.sum(areas <= min_area))

    # Panel aspect ratios
    aspect_ratios = _compute_aspect_ratios(mesh)
    max_aspect = float(np.max(aspect_ratios)) if len(aspect_ratios) > 0 else 0.0
    high_aspect = int(np.sum(aspect_ratios > 10.0))

    # Normal consistency: dot(normal, center - centroid) should be > 0
    centroid = np.mean(mesh.panel_centers, axis=0)
    radial = mesh.panel_centers - centroid
    dots = np.sum(mesh.normals * radial, axis=1)
    normals_ok = has_panels and bool(np.all(dots > -1e-6))

    return {
        "bounding_box_ok": length_ok and beam_ok and draft_ok,
        "actual_dims": {
            "length_m": actual_length,
            "beam_m": actual_beam,
            "draft_m": actual_draft,
        },
        "no_degenerate_panels": no_degenerate,
        "degenerate_count": degenerate_count,
        "normals_consistent": normals_ok,
        "max_aspect_ratio": max_aspect,
        "high_aspect_panels": high_aspect,
    }


def _compute_aspect_ratios(mesh: PanelMesh) -> np.ndarray:
    """Compute aspect ratio for each panel (max_edge / min_edge).

    For quad panels the four edge lengths are measured; for triangles
    (indicated by a repeated vertex index) only three edges are used.
    """
    n = mesh.n_panels
    ratios = np.zeros(n, dtype=np.float64)
    n_verts_per_panel = mesh.panels.shape[1]

    for i in range(n):
        panel = mesh.panels[i]
        verts = mesh.vertices[panel]
        edges = []
        for j in range(n_verts_per_panel):
            edge_len = float(
                np.linalg.norm(verts[(j + 1) % n_verts_per_panel] - verts[j])
            )
            if edge_len > 1e-12:
                edges.append(edge_len)
        if len(edges) >= 2:
            ratios[i] = max(edges) / min(edges)
        else:
            ratios[i] = float("inf")

    return ratios


def export_scaled_gdf(mesh: PanelMesh, output_path: Path) -> Path:
    """Export a scaled mesh as a GDF file.

    Uses :class:`GDFHandler` to write WAMIT-compatible output.

    Args:
        mesh: The panel mesh to export.
        output_path: Destination file path.

    Returns:
        The path to the written file.
    """
    from digitalmodel.hydrodynamics.bemrosetta.mesh.gdf_handler import GDFHandler

    handler = GDFHandler()
    result = handler.write(mesh, output_path)
    logger.info("Exported scaled GDF: %s (%d panels)", result, mesh.n_panels)
    return result


__all__ = [
    "ScaleDimensions",
    "ScaleResult",
    "scale_mesh_uniform",
    "scale_mesh_parametric",
    "scale_mesh_to_target",
    "validate_scaled_mesh",
    "export_scaled_gdf",
]
