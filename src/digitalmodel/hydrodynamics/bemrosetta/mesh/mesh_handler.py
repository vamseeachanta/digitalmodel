"""Base mesh handler with common operations.

Provides the abstract base class for mesh format handlers and common
mesh validation and quality assessment functionality.
"""

from abc import abstractmethod
from pathlib import Path
from typing import List

import numpy as np
from loguru import logger

from digitalmodel.common import validate

from ..core.interfaces import MeshHandlerInterface
from ..core.exceptions import MeshError
from ..models import MeshFormat, PanelMesh, MeshQualityReport


# WAMIT 7.5 §6.1 gives GRAV for metres and feet. The GDF writer rounds
# metric gravity to 9.81 by default. NIST defines the foot as 0.3048 m.
_GDF_METRES_PER_UNIT = {9.80665: 1.0, 9.81: 1.0, 32.174: 0.3048}


class BaseMeshHandler(MeshHandlerInterface):
    """Base class for mesh format handlers.

    Provides common mesh validation and quality assessment functionality.
    Subclasses must implement read, write, format_name, and file_extension.
    """

    @property
    @abstractmethod
    def format_name(self) -> str:
        """Name of the mesh format this handler supports."""

    @property
    def file_extension(self) -> str:
        """Primary file extension for this format."""
        extensions = self.supported_extensions
        return extensions[0] if extensions else ""

    @property
    @abstractmethod
    def supported_extensions(self) -> List[str]:
        """List of file extensions this handler supports."""

    @abstractmethod
    def read(self, file_path: Path) -> PanelMesh:
        """Read mesh data from file."""

    @abstractmethod
    def write(self, mesh: PanelMesh, file_path: Path) -> Path:
        """Write mesh data to file."""

    def validate_mesh(self, mesh: PanelMesh, *, check_watertight: bool = False) -> MeshQualityReport:
        """Validate mesh quality and return report.

        The report is invalid (``is_valid`` False, reason in ``errors``) for a
        mesh with no panels, non-finite vertices, degenerate panels, normals
        that are inconsistent or point inward, or stored normals that oppose
        the panel winding (AQ-09). Where the surface has holes the orientation
        cannot be established; that is a warning, not a pass of the check.

        Args:
            mesh: Triangle or quad mesh with finite real XYZ coordinates and
                normals, integer indices and nonnegative finite panel areas.
            check_watertight: Python bool requiring two uses of each edge when true.

        Returns:
            MeshQualityReport with quality metrics, errors and warnings.
        """
        if not isinstance(check_watertight, bool):
            raise TypeError("check_watertight must be a bool")
        unusable = self._unusable_reason(mesh)
        if unusable:
            report = MeshQualityReport(
                n_panels=mesh.n_panels, n_vertices=mesh.n_vertices, quality_score=0.0
            )
            report.add_error(unusable)
            return report

        warnings = []
        errors = []

        # Check for degenerate panels
        n_degenerate = self._count_degenerate_panels(mesh)
        if n_degenerate > 0:
            warnings.append(f"{n_degenerate} degenerate panels found")
            errors.append(f"{n_degenerate} degenerate (zero-area) panels")

        # Check for duplicate vertices
        n_duplicates = self._count_duplicate_vertices(mesh)
        if n_duplicates > 0:
            warnings.append(f"{n_duplicates} duplicate vertices found")

        # Calculate aspect ratios
        aspect_ratio_max = self._calculate_max_aspect_ratio(mesh)
        if aspect_ratio_max > 10:
            warnings.append(f"High aspect ratio panels: {aspect_ratio_max:.1f}")

        # Check normal consistency
        has_consistent_normals, normal_errors, normal_warnings = self._check_orientation(mesh, check_watertight)
        errors.extend(normal_errors)
        warnings.extend(normal_warnings)
        if not has_consistent_normals:
            warnings.append("Inconsistent panel normals detected")

        # Calculate quality score (0-100)
        quality_score = self._calculate_quality_score(
            n_degenerate, n_duplicates, aspect_ratio_max, has_consistent_normals, mesh.n_panels
        )

        return MeshQualityReport(
            is_valid=not errors,
            n_panels=mesh.n_panels,
            n_vertices=mesh.n_vertices,
            total_area=mesh.total_area,
            min_panel_area=float(np.min(mesh.panel_areas)) if mesh.n_panels > 0 else 0.0,
            max_panel_area=float(np.max(mesh.panel_areas)) if mesh.n_panels > 0 else 0.0,
            mean_panel_area=float(np.mean(mesh.panel_areas)) if mesh.n_panels > 0 else 0.0,
            aspect_ratio_max=aspect_ratio_max,
            n_degenerate_panels=n_degenerate,
            n_duplicate_vertices=n_duplicates,
            has_degenerate_panels=n_degenerate > 0,
            has_duplicate_vertices=n_duplicates > 0,
            has_consistent_normals=has_consistent_normals,
            has_inconsistent_normals=not has_consistent_normals,
            quality_score=quality_score,
            errors=errors,
            warnings=warnings,
        )

    @staticmethod
    def _unusable_reason(mesh: PanelMesh) -> str | None:
        """Require finite XYZ vertices and normals, nonnegative areas and valid indices."""
        if mesh.n_panels == 0:
            return "mesh has no panels"
        try:
            vertices = validate.finite_values("vertices", mesh.vertices)
            panels = validate.finite_values("panel indices", mesh.panels)
            areas = validate.non_negative_values("panel areas", mesh.panel_areas)
            normals = validate.finite_values("panel normals", mesh.normals)
        except ValueError as exc:
            raw = np.asarray(mesh.vertices)
            if raw.dtype.kind == "f" and raw.ndim == 2:
                n_bad = int(np.sum(~np.all(np.isfinite(raw), axis=1)))
                if n_bad:
                    return f"{n_bad} vertices have non-finite coordinates"
            return str(exc)
        if vertices.shape != (mesh.n_vertices, 3) or normals.shape != (mesh.n_panels, 3):
            return "vertices and panel normals require three coordinates"
        if areas.shape != (mesh.n_panels,):
            return "expected one area per panel"
        if (
            panels.ndim != 2 or panels.shape[1] not in (3, 4)
            or mesh.panels.dtype.kind not in "iu" or np.any(panels[:, :3] < 0)
            or np.any(panels < -1) or np.any(panels >= mesh.n_vertices)
        ):
            return "invalid triangle or quadrilateral vertex indices"
        if np.any((np.linalg.norm(normals, axis=1) == 0) & (areas >= 1e-10)):
            return "zero-length panel normal"
        return None

    def _check_orientation(self, mesh: PanelMesh, check_watertight: bool) -> tuple[bool, list[str], list[str]]:
        """Return (consistent, errors, warnings) for the panel orientation.

        Takes a checked mesh and a Boolean watertightness flag.
        The winding and the sign of the enclosed volume decide, through
        ``GeometryQualityChecker.check_normals``. Coincident vertices are merged
        first, so that a mesh stored panel by panel still shares its edges.
        Where the surface has holes the volume is undefined and the centre-point
        heuristic is reported instead.
        """
        from digitalmodel.hydrodynamics.diffraction.geometry_quality import (
            GeometryQualityChecker,
        )

        extent = float(np.max(np.ptp(mesh.vertices, axis=0)))
        _, merged = np.unique(
            np.round(mesh.vertices / (1e-6 * max(extent, 1e-12))), axis=0, return_inverse=True
        )
        merged = merged.reshape(-1)
        nodes = np.zeros((int(merged.max()) + 1, 3))
        nodes[merged] = mesh.vertices
        panels = [merged[[i for i in panel if i >= 0]] for panel in mesh.panels]
        # Degenerate panels are reported separately and have no orientation.
        panels = [
            p for p, area in zip(panels, mesh.panel_areas) if len(p) >= 3 and area >= 1e-10
        ]
        if not panels:
            return False, ["no panel has a normal; orientation not evaluated"], []

        # Count actual edge uses even when two patches subdivide a rim differently.
        edges = {}
        for i, panel in enumerate(panels):
            for a, b in zip(panel, np.roll(panel, 1)):
                edges.setdefault(tuple(sorted((a, b))), []).append(i)
        errors = []
        warnings = []
        if check_watertight:
            count = sum(len(faces) != 2 for faces in edges.values())
            if count:
                errors.append(f"{count} open edges or non-manifold edges (not watertight)")

        neighbors = [set() for _ in panels]
        # A moonpool wall and hull can share rim vertices but no complete
        # edge. Join their open boundaries for orientation only. Closed
        # bodies touching at a point still get separate volume checks.
        boundary_faces = {}
        for edge, (first, *others) in edges.items():
            if not others:
                others = [boundary_faces.setdefault(v, first) for v in edge]
            neighbors[first].update(others)
            for other in others:
                neighbors[other].add(first)
        checker = GeometryQualityChecker()
        unseen = set(range(len(panels)))
        while unseen:
            pending = [unseen.pop()]
            surface = []
            while pending:
                i = pending.pop()
                new = neighbors[i] & unseen
                unseen.difference_update(new)
                pending.extend(new)
                face = panels[i]
                # The geometry checker represents triangles as collapsed quads.
                surface.append(np.append(face, face[-1]) if len(face) == 3 else face)
            # Scale volume and boundary tolerances to this surface only.
            referenced, inverse = np.unique(surface, return_inverse=True)
            ok, issues = checker.check_normals(nodes[referenced], inverse.reshape(-1, 4))
            (warnings if ok else errors).extend(issues)
        consistent = not errors and (not warnings or self._check_normal_consistency(mesh))

        opposed = self._count_opposed_normals(mesh)
        if opposed:
            consistent = False
            errors.append(f"{opposed} stored panel normals oppose the panel winding")
        return consistent, errors, warnings

    @staticmethod
    def _count_opposed_normals(mesh: PanelMesh) -> int:
        """Count stored normals that point against the winding of their panel."""
        winding = PanelMesh(vertices=mesh.vertices, panels=mesh.panels).normals
        dots = np.einsum("ij,ij->i", np.asarray(mesh.normals, dtype=float), winding)
        return int(np.sum(dots[np.asarray(mesh.panel_areas) >= 1e-10] < 0.0))

    def _count_degenerate_panels(self, mesh: PanelMesh) -> int:
        """Count panels with zero or near-zero area.

        Args:
            mesh: PanelMesh to analyze.

        Returns:
            Number of degenerate panels.
        """
        threshold = 1e-10
        return int(np.sum(mesh.panel_areas < threshold))

    def _count_duplicate_vertices(self, mesh: PanelMesh, tolerance: float = 1e-6) -> int:
        """Count duplicate vertices within tolerance.

        Args:
            mesh: PanelMesh to analyze.
            tolerance: Distance threshold for considering vertices duplicate.

        Returns:
            Number of duplicate vertex pairs.
        """
        try:
            from scipy.spatial import KDTree
            tree = KDTree(mesh.vertices)
            pairs = tree.query_pairs(tolerance)
            return len(pairs)
        except ImportError:
            # Fallback if scipy not available - O(n^2) brute force
            logger.warning("scipy not available, using slow duplicate detection")
            n_duplicates = 0
            for i in range(len(mesh.vertices)):
                for j in range(i + 1, len(mesh.vertices)):
                    if np.linalg.norm(mesh.vertices[i] - mesh.vertices[j]) < tolerance:
                        n_duplicates += 1
            return n_duplicates

    def _calculate_max_aspect_ratio(self, mesh: PanelMesh) -> float:
        """Calculate maximum panel aspect ratio.

        Aspect ratio is defined as the ratio of longest to shortest edge.

        Args:
            mesh: PanelMesh to analyze.

        Returns:
            Maximum aspect ratio across all panels.
        """
        max_ratio = 1.0

        for panel in mesh.panels:
            v_indices = [idx for idx in panel if idx >= 0]
            if len(v_indices) < 3:
                continue

            pts = mesh.vertices[v_indices]

            # Calculate edge lengths
            edges = []
            for j in range(len(pts)):
                edge = np.linalg.norm(pts[(j + 1) % len(pts)] - pts[j])
                edges.append(edge)

            min_edge = min(edges)
            if min_edge > 1e-10:
                ratio = max(edges) / min_edge
                max_ratio = max(max_ratio, ratio)

        return max_ratio

    def _check_normal_consistency(self, mesh: PanelMesh) -> bool:
        """Check if all normals point consistently outward.

        Uses a simplified heuristic: assumes the mesh center is inside,
        so normals should point away from the center.

        Args:
            mesh: PanelMesh to analyze.

        Returns:
            True if normals are consistent, False otherwise.
        """
        if mesh.n_panels == 0:
            return True

        # Calculate center of mesh
        center = np.mean(mesh.vertices, axis=0)

        inconsistent_count = 0
        for i, panel_center in enumerate(mesh.panel_centers):
            # Vector from mesh center to panel center
            to_panel = panel_center - center

            # Check if normal points outward (dot product > 0)
            dot = np.dot(mesh.normals[i], to_panel)
            # Allow some inconsistency for complex geometries
            if dot < -0.1:
                inconsistent_count += 1

        # Allow up to 10% inconsistent normals for complex meshes
        return inconsistent_count < max(1, mesh.n_panels * 0.1)

    def _calculate_quality_score(
        self,
        n_degenerate: int,
        n_duplicates: int,
        aspect_ratio: float,
        consistent_normals: bool,
        n_panels: int
    ) -> float:
        """Calculate overall mesh quality score (0-100).

        Args:
            n_degenerate: Number of degenerate panels.
            n_duplicates: Number of duplicate vertex pairs.
            aspect_ratio: Maximum panel aspect ratio.
            consistent_normals: Whether normals are consistent.
            n_panels: Total number of panels.

        Returns:
            Quality score from 0 (worst) to 100 (best).
        """
        score = 100.0

        # Penalize degenerate panels
        if n_panels > 0:
            score -= min(30, (n_degenerate / n_panels) * 100)

        # Penalize duplicates
        score -= min(20, n_duplicates * 2)

        # Penalize high aspect ratio
        if aspect_ratio > 5:
            score -= min(20, (aspect_ratio - 5) * 2)

        # Penalize inconsistent normals
        if not consistent_normals:
            score -= 20

        return max(0, score)


def convert_mesh(
    input_file: Path,
    output_file: Path,
    input_format: str | None = None,
    output_format: str | None = None
) -> Path:
    """Convert a GDF, DAT or STL mesh, using metres for DAT and STL output.

    GDF input retains its own units until a metric writer accepts its GRAV.

    Args:
        input_file: Path to input mesh file.
        output_file: Path for output mesh file.
        input_format: Override input format detection (gdf, dat, stl).
        output_format: Override output format detection (gdf, dat, stl).

    Returns:
        Path to the written output file.

    Raises:
        MeshError: If format is unsupported or file operations fail.
    """
    from .gdf_handler import GDFHandler
    from .dat_handler import DATHandler
    from .stl_handler import STLHandler

    input_file = Path(input_file)
    output_file = Path(output_file)

    # Detect input format
    if input_format is None:
        input_format = input_file.suffix.lower().lstrip('.')

    # Detect output format
    if output_format is None:
        output_format = output_file.suffix.lower().lstrip('.')

    # Get handlers
    handlers = {
        'gdf': GDFHandler,
        'dat': DATHandler,
        'stl': STLHandler,
    }

    if input_format not in handlers:
        raise MeshError(f"Unsupported input format: {input_format}")
    if output_format not in handlers:
        raise MeshError(f"Unsupported output format: {output_format}")

    # Read and write
    input_handler = handlers[input_format]()
    output_handler = handlers[output_format]()

    logger.info(f"Converting {input_file} ({input_format}) -> {output_file} ({output_format})")

    return output_handler.write(input_handler.read(input_file), output_file)


def _expanded_mesh_in_metres(mesh: PanelMesh) -> PanelMesh:
    """Expand a finite triangle/quad mesh with optional x, y or xy symmetry.

    GDF requires positive ULEN and a recognised GRAV. ULEN is the reference
    length for nondimensional results, never a multiplier for coordinates.
    Other mesh coordinates are assumed to be in metres.
    """
    if mesh.symmetry_plane not in (None, "x", "y", "xy"):
        raise MeshError("Expected symmetry x, y, xy or None")
    reason = BaseMeshHandler._unusable_reason(mesh)
    if reason:
        raise MeshError(reason)
    vertices, panels = mesh.vertices.astype(float, copy=False), mesh.panels
    if mesh.format_origin is MeshFormat.GDF:
        try:
            validate.positive("GDF ULEN", mesh.metadata.get("ulen"))
            gravity = validate.positive("GDF GRAV", mesh.metadata.get("grav"))
        except (TypeError, ValueError) as exc:
            raise MeshError(str(exc)) from exc
        if gravity not in _GDF_METRES_PER_UNIT:
            raise MeshError(f"Cannot determine GDF length units from GRAV={gravity}")
        vertices = vertices * _GDF_METRES_PER_UNIT[gravity]
    for axis, label in enumerate("xy"):
        if label not in (mesh.symmetry_plane or ""):
            continue
        reflected = vertices.copy()
        reflected[:, axis] *= -1
        # Reuse seam nodes. Reverse winding to compensate for reflection.
        off_plane = vertices[:, axis] != 0
        indices = np.arange(len(vertices))
        indices[off_plane] = len(vertices) + np.arange(off_plane.sum())
        mirror = []
        for panel in panels:
            face = panel[panel >= 0]
            if off_plane[face].any():
                # Fix the fan origin so a warped quad keeps its 0–2 diagonal.
                mirrored = indices[face]
                mirrored[1:] = mirrored[:0:-1]
                mirror.append([*mirrored, *([-1] * (len(panel) - len(face)))])
        vertices = np.vstack((vertices, reflected[off_plane]))
        if mirror:
            panels = np.vstack((panels, mirror))
    return PanelMesh(vertices=vertices, panels=panels, name=mesh.name)
