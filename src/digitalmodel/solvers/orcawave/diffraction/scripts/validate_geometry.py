#!/usr/bin/env python3
# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""
Geometry Validation Script for tug_30m_1 Vessel
Validates STL and OBJ mesh files for OrcaWave analysis
"""

import os
import sys
import struct
import logging
from math import hypot
from pathlib import Path
from typing import Dict, List, Tuple, Optional
import numpy as np
from dataclasses import dataclass
from concurrent.futures import ProcessPoolExecutor, as_completed
import time

from digitalmodel.common.validate import finite_values

# Setup logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)

@dataclass
class MeshStatistics:
    """Container for mesh statistics"""
    filename: str
    format: str
    num_vertices: int
    num_faces: int
    num_edges: int
    bbox_min: np.ndarray
    bbox_max: np.ndarray
    volume: Optional[float]
    surface_area: float
    is_watertight: bool
    has_duplicate_vertices: bool
    has_degenerate_faces: bool
    max_aspect_ratio: float
    min_panel_area: float
    max_panel_area: float
    centroid: np.ndarray
    waterline_area: Optional[float] = None
    # Issue 2738, row S084: `volume` is the absolute signed volume, so the
    # winding is reported here, per closed shell (faces connected through
    # shared edges; shells touching only at a vertex stay separate):
    # "outward" or "inward" when every shell has that sign; "mixed" when
    # shells differ (for example one reversed demi-hull, or an inner void
    # shell); "inconsistent" when a directed edge repeats; "undetermined"
    # when the surface is open (the usual OrcaWave panel mesh, cut at the
    # waterline) or a shell's volume is zero within rounding.
    orientation: str = "undetermined"


def _shell_volume_signs(vertices, faces, vertex_ids):
    """Return the set of signed-volume signs (1, -1 or 0) of each shell.

    Inputs are the validated finite (n, 3) float vertices, (m, 3) integer
    faces and welded vertex ids of `_compute_mesh_statistics`. Shells are
    the edge-connected components of the welded faces (union-find over
    faces joined by a shared undirected edge; a shared vertex alone does
    not join two shells). Each shell's
    volume V = sum(r0 . (e1 x e2)) / 6 is summed about the mean c of its
    triangle corners (r0 = v0 - c). Translation leaves a closed shell's
    volume unchanged (CGAL 6.0, Polygon_mesh_processing::volume).
    A shell counts as zero when |V| <= 64 * eps * sum(scale) / 6.
    The local tolerance uses the larger of (|r0| + |c|) * |e1 x e2|
    and the sum of the absolute products in each determinant. The |c|
    term accounts for coordinate rounding far from the origin.
    """
    parent = list(range(len(faces)))

    def find(node):
        while parent[node] != node:
            parent[node] = parent[parent[node]]
            node = parent[node]
        return node

    # Faces join a shell only through a shared undirected welded edge, so two
    # closed shells that touch at one vertex stay two shells. A closed shell
    # is always edge-connected, so no genuine shell is split.
    welded = vertex_ids[faces]
    first_face_of_edge = {}
    for face_id, (a, b, c) in enumerate(welded.tolist()):
        for edge in ((a, b), (b, c), (c, a)):
            key = (edge[0], edge[1]) if edge[0] < edge[1] else (edge[1], edge[0])
            other = first_face_of_edge.setdefault(key, face_id)
            root, other_root = find(face_id), find(other)
            if other_root != root:
                parent[other_root] = root
    shells = {}
    for face_id, face in enumerate(faces):
        shells.setdefault(find(face_id), []).append(face)
    signs = set()
    for shell_faces in shells.values():
        triangles = vertices[np.asarray(shell_faces)]
        reference = triangles.reshape(-1, 3).mean(axis=0)
        r0 = triangles[:, 0] - reference
        e1 = triangles[:, 1] - triangles[:, 0]
        e2 = triangles[:, 2] - triangles[:, 0]
        # Keep both products of each cross component. For nearly parallel
        # edges their difference alone hides cancellation (see Shewchuk,
        # orient3d, determinant permanent).
        j, k = [1, 2, 0], [2, 0, 1]
        forward = e1[:, j] * e2[:, k]
        backward = e1[:, k] * e2[:, j]
        cross = forward - backward
        total = np.einsum("ij,ij->i", r0, cross).sum() / 6.0
        permanent = (abs(r0) * (abs(forward) + abs(backward))).sum(axis=1)
        scale = ((np.hypot.reduce(r0, axis=1) + hypot(*reference))
                 * np.hypot.reduce(cross, axis=1))
        bound = 64 * np.finfo(float).eps * np.maximum(scale, permanent).sum() / 6.0
        if not np.isfinite(total) or not np.isfinite(bound):
            raise ValueError("vertices exceed the range for shell volume")
        signs.add(0 if abs(total) <= bound else int(np.sign(total)))
    return signs


def _waterplane_area(vertices, faces):
    """Integrate closed section loops at z=0, including decks at the surface."""
    from shapely import MultiLineString, build_area

    segments = []
    for triangle in vertices[faces]:
        below = triangle[:, 2] < 0
        if below.all() or not below.any():
            continue
        points = []
        for i in range(3):
            if below[i] == below[i - 1]:
                continue
            # Always interpolate in the same order on a shared edge.
            low, high = (triangle[i], triangle[i-1]) if below[i] else (triangle[i-1], triangle[i])
            points.append(high[:2] + (low[:2] - high[:2]) * high[2] / (high[2] - low[2]))
        if not np.array_equal(*points):
            segments.append(points)
    if not segments:
        return 0.0
    lines = MultiLineString(segments)
    if not lines.boundary.is_empty:
        return None
    return build_area(lines).area


class GeometryValidator:
    """Validates geometry files for OrcaWave analysis"""
    
    def __init__(self, geometry_path: str):
        self.geometry_path = Path(geometry_path)
        self.results = {}
        
    def validate_all(self, parallel: bool = True) -> Dict[str, MeshStatistics]:
        """Validate every requested file, optionally in parallel.

        Reject missing inputs before work and publish results only after all
        files parse successfully. Presence alone does not qualify mesh validity.
        """

        geometry_files = {
            "tug_30m_1_0.25 Mesh_Ascii.stl": "stl_ascii",
            "tug_30m_1_0.25 Mesh_Binary.stl": "stl_binary",
            "tug_30m_1_0.25 Mesh_Binary.obj": "obj"
        }

        # Source: docs/agent-pack.md, section 5, G0-GEOMETRY (revision 6, 2026).
        # Clear stale results and reject omissions before parsing or pool creation.
        self.results = {}
        missing = [name for name in geometry_files
                   if not (self.geometry_path / name).is_file()]
        if len(missing) == len(geometry_files):
            raise FileNotFoundError("No requested geometry files found")
        if missing:
            raise FileNotFoundError("Missing requested geometry: " + ", ".join(missing))

        logger.info(f"Validating {len(geometry_files)} geometry files...")
        logger.info(f"Geometry path: {self.geometry_path}")

        results = {}
        if parallel:
            # Worker startup may fail during construction or lazy submission.
            try:
                executor = ProcessPoolExecutor(max_workers=3)
            except OSError:
                logger.warning("Process pool unavailable; validating sequentially")
                parallel = False
        if parallel:
            with executor:
                try:
                    futures = {
                        executor.submit(self.validate_file, self.geometry_path / name, kind): name
                        for name, kind in geometry_files.items()
                    }
                except OSError:
                    # Startup can fail before the manager thread exists, when
                    # shutdown alone cannot reap workers. Snapshot before exit
                    # clears this registry; older Python has no public abort API.
                    workers = tuple((getattr(executor, "_processes", None) or {}).values())
                    for worker in workers:
                        worker.terminate()
                    for worker in workers:
                        worker.join()
                    logger.warning("Process pool submission failed; validating sequentially")
                    parallel = False
                else:
                    # Keep worker/parser errors outside the startup fallback.
                    for future in as_completed(futures):
                        results[futures[future]] = future.result()
        if not parallel:
            for name, kind in geometry_files.items():
                results[name] = self.validate_file(self.geometry_path / name, kind)
        self.results = results
        return self.results

    def validate_file(self, filepath: Path, format_type: str) -> MeshStatistics:
        """Validate a single geometry file"""
        
        logger.info(f"Processing: {filepath.name}")
        
        if format_type == "stl_ascii":
            return self._validate_stl_ascii(filepath)
        elif format_type == "stl_binary":
            return self._validate_stl_binary(filepath)
        elif format_type == "obj":
            return self._validate_obj(filepath)
        else:
            raise ValueError(f"Unknown format type: {format_type}")
    
    def _validate_stl_binary(self, filepath: Path) -> MeshStatistics:
        """Validate binary STL file"""
        
        vertices = []
        faces = []
        normals = []
        
        with open(filepath, 'rb') as f:
            # Read header (80 bytes)
            header = f.read(80)
            
            # Read number of triangles
            num_triangles = struct.unpack('<I', f.read(4))[0]
            
            for i in range(num_triangles):
                # Read normal vector (3 floats)
                normal = struct.unpack('<fff', f.read(12))
                normals.append(normal)
                
                # Read vertices (3 vertices × 3 coordinates)
                triangle_vertices = []
                for j in range(3):
                    vertex = struct.unpack('<fff', f.read(12))
                    triangle_vertices.append(vertex)
                vertices.extend(triangle_vertices)
                
                # Read attribute byte count (2 bytes)
                if len(f.read(2)) != 2:  # Existing STL attribute-byte contract.
                    raise ValueError("Truncated STL attribute bytes")
                
                # Create face (indices)
                base_idx = i * 3
                faces.append([base_idx, base_idx + 1, base_idx + 2])
        
        vertices = np.array(vertices)
        faces = np.array(faces, dtype=object)
        
        return self._compute_mesh_statistics(
            filepath.name, "stl_binary", vertices, faces
        )
    
    def _validate_stl_ascii(self, filepath: Path) -> MeshStatistics:
        """Validate ASCII STL file"""
        
        vertices = []
        faces = []
        current_triangle = []
        
        with open(filepath, 'r') as f:
            for line in f:
                line = line.strip()
                if line.startswith('vertex'):
                    coords = line.split()[1:]
                    vertex = [float(c) for c in coords]
                    current_triangle.append(vertex)
                    
                    if len(current_triangle) == 3:
                        base_idx = len(vertices)
                        vertices.extend(current_triangle)
                        faces.append([base_idx, base_idx + 1, base_idx + 2])
                        current_triangle = []
        
        if current_triangle:
            raise ValueError("Incomplete ASCII STL triangle")

        vertices = np.array(vertices)
        faces = np.array(faces, dtype=object)
        
        return self._compute_mesh_statistics(
            filepath.name, "stl_ascii", vertices, faces
        )
    
    def _validate_obj(self, filepath: Path) -> MeshStatistics:
        """Validate OBJ file"""
        
        vertices = []
        faces = []
        
        with open(filepath, 'r') as f:
            for line in f:
                line = line.strip()
                if line.startswith('v '):
                    coords = line.split()[1:]
                    vertex = [float(c) for c in coords]
                    vertices.append(vertex)
                elif line.startswith('f '):
                    # Handle face indices (OBJ uses 1-based indexing)
                    indices = []
                    for token in line.split()[1:]:
                        # Handle v/vt/vn format
                        idx = int(token.split('/')[0]) - 1
                        indices.append(idx)
                    faces.append(indices)
        
        vertices = np.array(vertices)
        faces = np.array(faces, dtype=object)
        
        return self._compute_mesh_statistics(
            filepath.name, "obj", vertices, faces
        )
    
    def _compute_mesh_statistics(
        self, filename: str, format_type: str, 
        vertices: np.ndarray, faces: np.ndarray
    ) -> MeshStatistics:
        """Compute comprehensive mesh statistics"""
        
        # Triangle contract: existing STL readers and G4-CLOSURE fixture.
        # Refuses NaN, infinity, boolean, complex, masked and time values.
        vertices = finite_values("vertices", vertices)
        if vertices.ndim != 2 or vertices.shape[1] != 3 or not len(vertices):
            raise ValueError("Expected nonempty finite three-coordinate vertices")
        if not len(faces):
            raise ValueError("Expected nonempty triangular faces")
        for face in faces:
            if len(face) != 3 or any(
                not isinstance(index, (int, np.integer))
                # bool subclasses int; np.timedelta64 subclasses np.integer.
                or isinstance(index, (bool, np.timedelta64))
                or index < 0 or index >= len(vertices) for index in face
            ):
                raise ValueError("Expected triangular faces with valid integer indices")
        faces = np.asarray(faces, dtype=int)

        # Basic counts
        num_vertices = len(vertices)
        num_faces = len(faces)
        # Exact coordinate welding supports STL's repeated vertex records.
        # Source: hydrodynamics/diffraction/geometry_quality.py,
        # GeometryQualityChecker.check_watertightness: two panels per edge.
        # No positional tolerance or physical acceptance limit is inferred.
        _, vertex_ids = np.unique(vertices, axis=0, return_inverse=True)
        vertex_ids = vertex_ids.reshape(-1)
        edge_counts = {}
        directed_edges = set()
        consistent_winding = True
        unique_faces = set()
        duplicate_faces = False
        for face in vertex_ids[faces]:
            key = tuple(sorted(face))
            duplicate_faces |= key in unique_faces
            unique_faces.add(key)
            for a, b in zip(face, np.roll(face, -1)):
                # A consistently wound closed surface traverses each edge
                # once in each direction.
                consistent_winding &= (a, b) not in directed_edges
                directed_edges.add((a, b))
                edge = tuple(sorted((a, b)))
                edge_counts[edge] = edge_counts.get(edge, 0) + 1
        num_edges = len(edge_counts)
        
        # Bounding box
        bbox_min = vertices.min(axis=0)
        bbox_max = vertices.max(axis=0)
        
        # Centroid
        centroid = vertices.mean(axis=0)
        
        # Volume and surface area
        volume = 0.0
        surface_area = 0.0
        min_area = float('inf')
        max_area = 0.0
        max_aspect = 0.0
        
        for face in faces:
            if len(face) >= 3:
                v0, v1, v2 = vertices[face[0]], vertices[face[1]], vertices[face[2]]
                
                # Triangle area from the cross product. hypot avoids
                # overflowing or underflowing the squared components.
                edge1 = v1 - v0
                edge2 = v2 - v0
                cross = np.cross(edge1, edge2)
                area = 0.5 * hypot(*cross)
                surface_area += area
                
                min_area = min(min_area, area)
                max_area = max(max_area, area)
                
                # Volume contribution (signed volume)
                volume += np.dot(v0, cross) / 6.0
                
                # Aspect ratio
                edges = [
                    hypot(*edge1),
                    hypot(*(v2 - v1)),
                    hypot(*edge2),
                ]
                # Issue 2738, row S083: a zero-length edge makes the edge
                # ratio unbounded, so the face reports infinity instead of
                # being skipped behind the other faces' maximum.
                aspect = (max(edges) / min(edges) if min(edges) > 0
                          else float('inf'))
                max_aspect = max(max_aspect, aspect)
        
        if not np.isfinite([volume, surface_area, *centroid]).all():
            raise ValueError("vertices exceed the range for mesh statistics")
        volume = abs(volume)
        
        # Duplicate vertices in topology context (issue 2738, row S085).
        # STL stores coordinates per facet, so repeated records are the
        # format's encoding of shared vertices; they are welded above. In an
        # indexed format a position referenced through two or more indices is
        # an unwelded seam. Unreferenced records do not affect connectivity.
        if format_type in ("stl_ascii", "stl_binary"):
            has_duplicates = False
        else:
            referenced = np.unique(faces.reshape(-1))
            has_duplicates = (
                len(np.unique(vertex_ids[referenced])) < len(referenced)
            )
        
        # Check for degenerate faces (zero area)
        has_degenerate = min_area < 1e-10
        
        # G4-CLOSURE: edge closure is independent of signed-volume magnitude.
        # Edge incidence criterion is cited above; this is not solver qualification.
        is_watertight = bool(
            edge_counts and not duplicate_faces and min_area > 0
            and all(a != b and count == 2 for (a, b), count in edge_counts.items())
        )
        
        # S084: the sign of the divergence-theorem volume gives the winding
        # only for a closed, consistently wound surface, and only per shell:
        # disjoint shells share no edge, so a reversed shell would otherwise
        # be subtracted from the net volume and hidden.
        if not is_watertight:
            orientation = "undetermined"
        elif not consistent_winding:
            orientation = "inconsistent"
            volume = None
        else:
            signs = _shell_volume_signs(vertices, faces, vertex_ids)
            if 0 in signs:
                orientation = "undetermined"
            elif signs == {1}:
                orientation = "outward"
            elif signs == {-1}:
                orientation = "inward"
            else:
                orientation = "mixed"

        waterline_area = _waterplane_area(vertices, faces)

        return MeshStatistics(
            filename=filename,
            format=format_type,
            num_vertices=num_vertices,
            num_faces=num_faces,
            num_edges=num_edges,
            bbox_min=bbox_min,
            bbox_max=bbox_max,
            volume=volume,
            surface_area=surface_area,
            is_watertight=is_watertight,
            has_duplicate_vertices=has_duplicates,
            has_degenerate_faces=has_degenerate,
            max_aspect_ratio=max_aspect,
            min_panel_area=min_area,
            max_panel_area=max_area,
            centroid=centroid,
            waterline_area=waterline_area,
            orientation=orientation,
        )
    
    def generate_report(self) -> str:
        """Generate validation report"""
        
        report = []
        report.append("=" * 80)
        report.append("GEOMETRY VALIDATION REPORT - TUG_30M_1 VESSEL")
        report.append("=" * 80)
        report.append("")
        
        # Recommendation
        best_format = self._recommend_format()
        report.append(f"RECOMMENDED FORMAT: {best_format}")
        report.append("")
        
        # Detailed statistics for each file
        for filename, stats in self.results.items():
            report.append(f"\nFile: {filename}")
            report.append("-" * 40)
            report.append(f"Format: {stats.format}")
            report.append(f"Vertices: {stats.num_vertices:,}")
            report.append(f"Faces: {stats.num_faces:,}")
            report.append("Volume: not established (inconsistent winding)" if stats.volume is None
                          else f"Volume: {stats.volume:.2f} m³")
            report.append(f"Surface Area: {stats.surface_area:.2f} m²")
            report.append(f"Watertight: {'yes' if stats.is_watertight else 'no'}")
            report.append(f"Orientation: {stats.orientation}")
            report.append(
                f"Duplicates: {'has duplicates' if stats.has_duplicate_vertices else 'no duplicates'}"
            )
            report.append(
                f"Degenerate Faces: {'has degenerate' if stats.has_degenerate_faces else 'no degenerate'}"
            )
            report.append(f"Max Aspect Ratio: {stats.max_aspect_ratio:.2f}")
            report.append(f"Panel Area Range: {stats.min_panel_area:.4f} - {stats.max_panel_area:.2f} m²")
            report.append(f"Bounding Box: [{stats.bbox_min[0]:.1f}, {stats.bbox_max[0]:.1f}] × "
                         f"[{stats.bbox_min[1]:.1f}, {stats.bbox_max[1]:.1f}] × "
                         f"[{stats.bbox_min[2]:.1f}, {stats.bbox_max[2]:.1f}] m")
            report.append(f"Centroid: ({stats.centroid[0]:.2f}, {stats.centroid[1]:.2f}, {stats.centroid[2]:.2f}) m")
            if stats.waterline_area is not None:
                report.append(f"Waterline Area: {stats.waterline_area:.2f} m²")
            
            # Quality assessment
            quality_score = self._assess_quality(stats)
            report.append(f"Quality Score: {quality_score}/10")
            report.append("")
        
        report.append("=" * 80)
        report.append("VALIDATION COMPLETE")
        report.append("=" * 80)
        
        return "\n".join(report)
    
    def _recommend_format(self) -> str:
        """Recommend best format based on validation results"""
        
        scores = {}
        for filename, stats in self.results.items():
            if stats.orientation in ("inconsistent", "mixed"):
                continue
            score = self._assess_quality(stats)

            # Bonus for binary STL (efficiency)
            if "Binary.stl" in filename:
                score += 1
            
            scores[filename] = score
        
        if scores:
            best = max(scores, key=scores.get)
            return best
        return "No valid geometry found"
    
    def _assess_quality(self, stats: MeshStatistics) -> float:
        """Assess mesh quality (0-10 scale)"""
        
        if stats.orientation in ("inconsistent", "mixed"):
            return 0.0
        score = 10.0
        
        # Penalties
        if not stats.is_watertight:
            score -= 3.0
        if stats.has_duplicate_vertices:
            score -= 1.0
        if stats.has_degenerate_faces:
            score -= 2.0
        if stats.max_aspect_ratio > 5.0:
            score -= 1.0
        if stats.max_aspect_ratio > 10.0:
            score -= 1.0
        if stats.min_panel_area < 0.001:
            score -= 1.0
        
        return max(0, score)
    
    def save_report(self, output_path: str):
        """Save validation report to file"""
        
        report = self.generate_report()
        output_file = Path(output_path)
        output_file.parent.mkdir(parents=True, exist_ok=True)
        
        with open(output_file, 'w') as f:
            f.write(report)
        
        logger.info(f"Report saved to: {output_file}")

def main():
    """Main execution function"""
    
    import argparse
    
    parser = argparse.ArgumentParser(
        description="Validate geometry files for OrcaWave analysis"
    )
    parser.add_argument(
        '--path', '-p',
        help='Path to geometry files directory',
        default=None
    )
    parser.add_argument(
        '--vessel', '-v',
        help='Vessel name for output organization',
        default='generic_vessel'
    )
    parser.add_argument(
        '--no-parallel',
        action='store_true',
        help='Disable parallel validation'
    )
    
    args = parser.parse_args()
    
    # Determine geometry path
    if args.path:
        GEOMETRY_PATH = Path(args.path)
    else:
        # Default to specs location relative to repository root
        repo_root = None
        for parent in [Path(__file__).resolve()] + list(Path(__file__).resolve().parents):
            if (parent / "pyproject.toml").exists() or (parent / ".git").exists():
                repo_root = parent
                break
        if repo_root is None:
            repo_root = Path(__file__).resolve().parents[6]
        GEOMETRY_PATH = repo_root / "specs" / "modules" / "orcawave" / "diffraction-analysis" / "inputs" / "geometry"
    
    # Make path absolute if relative
    if not GEOMETRY_PATH.is_absolute():
        GEOMETRY_PATH = Path.cwd() / GEOMETRY_PATH
    
    OUTPUT_DIR = Path(__file__).parent.parent / "results" / args.vessel / "validation"
    
    # Create output directory
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    
    # Check if geometry path exists
    if not GEOMETRY_PATH.exists():
        logger.error(f"Geometry path does not exist: {GEOMETRY_PATH}")
        logger.info("Please provide a valid path using --path argument")
        return 1
    
    # Run validation
    logger.info(f"Starting geometry validation for {args.vessel}...")
    logger.info(f"Geometry path: {GEOMETRY_PATH}")
    start_time = time.time()
    
    validator = GeometryValidator(str(GEOMETRY_PATH))
    
    try:
        # Validate all geometries in parallel
        results = validator.validate_all(parallel=not args.no_parallel)
        
        # Generate and display report
        report = validator.generate_report()
        print("\n" + report)
        
        # Save report
        timestamp = time.strftime("%Y%m%d_%H%M%S")
        report_file = OUTPUT_DIR / f"validation_report_{timestamp}.txt"
        validator.save_report(report_file)
        
        # Save detailed results as JSON
        import json
        json_file = OUTPUT_DIR / f"validation_results_{timestamp}.json"
        
        # Convert numpy arrays to lists for JSON serialization
        json_results = {}
        for filename, stats in results.items():
            json_results[filename] = {
                'format': stats.format,
                'num_vertices': stats.num_vertices,
                'num_faces': stats.num_faces,
                'volume': None if stats.volume is None else float(stats.volume),
                'surface_area': float(stats.surface_area),
                'is_watertight': bool(stats.is_watertight),
                'orientation': stats.orientation,
                # Unbounded ratio (S083) is written as null, not Infinity.
                'max_aspect_ratio': (float(stats.max_aspect_ratio)
                                     if np.isfinite(stats.max_aspect_ratio)
                                     else None),
                'quality_score': validator._assess_quality(stats)
            }
        
        with open(json_file, 'w') as f:
            json.dump(json_results, f, indent=2)
        
        logger.info(f"JSON results saved to: {json_file}")
        
    except Exception as e:
        logger.error(f"Validation failed: {e}")
        return 1
    
    elapsed = time.time() - start_time
    logger.info(f"Validation completed in {elapsed:.2f} seconds")
    
    return 0

if __name__ == "__main__":
    sys.exit(main())
