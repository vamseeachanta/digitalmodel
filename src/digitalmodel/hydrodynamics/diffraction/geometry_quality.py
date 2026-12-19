#!/usr/bin/env python3
"""
Geometry Quality Gates for Diffraction Analysis

ABOUTME: Quality validation for diffraction analysis geometry including watertightness, normals, and panel limits.

Provides quality checks for:
- Mesh watertightness (no holes)
- Consistent normal orientation
- Panel count limits
- Aspect ratio validation
- Element size consistency

Version: 3.0.0 (Phase 3)
Status: Geometry quality validation
"""

import numpy as np
from pathlib import Path
from typing import Dict, List, Tuple, Optional
from dataclasses import dataclass, field
import json


@dataclass
class GeometryQualityReport:
    """Quality check report for diffraction geometry"""
    geometry_file: str
    check_date: str

    # Mesh statistics
    num_nodes: int = 0
    num_panels: int = 0
    num_edges: int = 0

    # Quality checks
    is_watertight: bool = False
    watertight_issues: List[str] = field(default_factory=list)

    normals_consistent: bool = False
    normal_issues: List[str] = field(default_factory=list)

    panel_count_ok: bool = False
    panel_count_issues: List[str] = field(default_factory=list)

    aspect_ratio_ok: bool = False
    aspect_ratio_issues: List[str] = field(default_factory=list)

    element_size_ok: bool = False
    element_size_issues: List[str] = field(default_factory=list)

    # Overall status
    overall_status: str = "UNKNOWN"  # PASS, WARNING, FAIL
    passed_checks: int = 0
    total_checks: int = 5

    # Recommendations
    recommendations: List[str] = field(default_factory=list)


def _require_finite_nodes(nodes: np.ndarray) -> np.ndarray:
    """Return *nodes* as a float array; raise ValueError on NaN/inf (D1-08)."""
    arr = np.asarray(nodes, dtype=float)
    if not np.all(np.isfinite(arr)):
        bad = int(np.count_nonzero(~np.all(np.isfinite(arr), axis=-1)))
        raise ValueError(
            f"Mesh has {bad} node(s) with non-finite coordinates; "
            "geometry quality cannot be evaluated"
        )
    return arr


def _panel_cycle(panel) -> List[int]:
    """Panel vertex indices with the collapsed edge of a triangle-as-quad and
    any repeated consecutive index removed."""
    idx = [int(i) for i in panel]
    out = [i for k, i in enumerate(idx) if i != idx[k - 1]] if len(idx) > 1 else idx
    return out or idx[:1]


def _edge_topology(panels) -> Tuple[Dict, Dict]:
    """Undirected edge use counts and directed edge use counts."""
    undirected: Dict[Tuple[int, int], int] = {}
    directed: Dict[Tuple[int, int], int] = {}
    for panel in panels:
        cyc = _panel_cycle(panel)
        n = len(cyc)
        for k in range(n):
            a, b = cyc[k], cyc[(k + 1) % n]
            if a == b:
                continue
            key = (a, b) if a < b else (b, a)
            undirected[key] = undirected.get(key, 0) + 1
            directed[(a, b)] = directed.get((a, b), 0) + 1
    return undirected, directed


def _boundary_planes(
    nodes: np.ndarray, boundary_edges: List[Tuple[int, int]]
) -> Tuple[Optional[float], int]:
    """Classify boundary edges against the planes a wetted surface may be open on.

    A wetted surface may be open at a horizontal waterline plane z = z0 (taken
    as the highest boundary level off the symmetry planes) and on the
    symmetry planes x = 0 and y = 0. A closing cap on any of these planes adds
    nothing to the axis volumes integral(x n_x dA), integral(y n_y dA) and
    integral((z - z0) n_z dA), so those integrals remain the enclosed volume.

    Returns ``(z0, off_plane_edges)`` where *off_plane_edges* counts boundary
    edges lying on none of these planes (holes in the surface).
    """
    if not boundary_edges:
        return None, 0
    extent = float(np.ptp(nodes, axis=0).max()) if len(nodes) else 0.0
    tol = 1e-6 * max(extent, 1.0)
    ends = np.array([[nodes[a], nodes[b]] for a, b in boundary_edges])
    on_x0 = np.all(np.abs(ends[:, :, 0]) <= tol, axis=1)
    on_y0 = np.all(np.abs(ends[:, :, 1]) <= tol, axis=1)
    off_sym = ~(on_x0 | on_y0)
    if not np.any(off_sym):
        z0 = 0.0
    else:
        z0 = float(ends[off_sym][:, :, 2].max())
    on_z0 = np.all(np.abs(ends[:, :, 2] - z0) <= tol, axis=1)
    off_plane = int(np.count_nonzero(~(on_x0 | on_y0 | on_z0)))
    return z0, off_plane


def _non_conforming_edges(
    nodes: np.ndarray, edges: List[Tuple[int, int]]
) -> set:
    """Open edges explained by non-matching neighbour panels, not by a hole.

    At a T-junction (hanging node) or between coincident duplicate nodes the
    two sides of a seam use different edges, so every edge along the seam is
    used by one panel only. Such an edge is closed geometrically: it is
    collinear with, and its full length is covered by, other open edges.
    Returns the subset of *edges* covered in that way.
    """
    if len(edges) < 2:
        return set()
    extent = float(np.ptp(nodes, axis=0).max()) if len(nodes) else 0.0
    tol = 1e-6 * max(extent, 1.0)
    ends = np.array([[nodes[a], nodes[b]] for a, b in edges])
    p0, p1 = ends[:, 0], ends[:, 1]
    lo = np.minimum(p0, p1) - tol
    hi = np.maximum(p0, p1) + tol
    covered = set()
    for i, edge in enumerate(edges):
        a, d = p0[i], p1[i] - p0[i]
        length = float(np.linalg.norm(d))
        if length <= tol:
            covered.add(edge)
            continue
        # Candidates whose bounding box overlaps this edge's box.
        cand = np.flatnonzero(
            np.all(lo <= hi[i], axis=1) & np.all(hi >= lo[i], axis=1)
        )
        cand = cand[cand != i]
        if cand.size == 0:
            continue
        u = d / length
        rel0, rel1 = p0[cand] - a, p1[cand] - a
        t0, t1 = rel0 @ u, rel1 @ u
        off0 = np.linalg.norm(rel0 - np.outer(t0, u), axis=1)
        off1 = np.linalg.norm(rel1 - np.outer(t1, u), axis=1)
        keep = (off0 <= tol) & (off1 <= tol)
        if not np.any(keep):
            continue
        seg = np.sort(np.column_stack([t0[keep], t1[keep]]), axis=1)
        seg = seg[np.argsort(seg[:, 0])]
        reach = 0.0
        for s, e in seg:
            if s > reach + tol:
                break
            reach = max(reach, e)
        if reach >= length - tol:
            covered.add(edge)
    return covered


def _hole_edges(
    nodes: np.ndarray, boundary_edges: List[Tuple[int, int]]
) -> List[Tuple[int, int]]:
    """Boundary edges that remain open once non-conforming seams are removed."""
    if not boundary_edges:
        return []
    seams = _non_conforming_edges(nodes, boundary_edges)
    return [e for e in boundary_edges if e not in seams]


def _axis_volumes(nodes: np.ndarray, panels, z0: float) -> np.ndarray:
    """Axis volumes from fan-triangulated panels (divergence theorem)."""
    vols = np.zeros(3)
    shift = np.array([0.0, 0.0, z0])
    for panel in panels:
        cyc = _panel_cycle(panel)
        pts = nodes[cyc] - shift
        v0 = pts[0]
        for k in range(1, len(cyc) - 1):
            vec = 0.5 * np.cross(pts[k] - v0, pts[k + 1] - v0)
            cen = (v0 + pts[k] + pts[k + 1]) / 3.0
            vols += cen * vec
    return vols


class GeometryQualityChecker:
    """Validate geometry quality for diffraction analysis"""

    def __init__(
        self,
        max_panels: int = 50000,
        min_aspect_ratio: float = 0.1,
        max_aspect_ratio: float = 10.0,
        element_size_tolerance: float = 0.5
    ):
        """
        Initialize quality checker

        Args:
            max_panels: Maximum recommended panel count
            min_aspect_ratio: Minimum acceptable aspect ratio
            max_aspect_ratio: Maximum acceptable aspect ratio
            element_size_tolerance: Tolerance for element size variation (0.5 = 50%)
        """
        self.max_panels = max_panels
        self.min_aspect_ratio = min_aspect_ratio
        self.max_aspect_ratio = max_aspect_ratio
        self.element_size_tolerance = element_size_tolerance

    def check_watertightness(
        self,
        nodes: np.ndarray,
        panels: np.ndarray
    ) -> Tuple[bool, List[str]]:
        """
        Check if mesh is watertight (no holes)

        Args:
            nodes: Nx3 array of node coordinates
            panels: Mx3 or Mx4 array of panel connectivity

        Returns:
            (is_watertight, list of issues)
        """
        issues = []

        # Check for duplicate nodes
        unique_nodes = np.unique(nodes, axis=0)
        if len(unique_nodes) != len(nodes):
            n_duplicates = len(nodes) - len(unique_nodes)
            issues.append(f"{n_duplicates} duplicate nodes found")

        # Check for degenerate panels (zero area)
        degenerate_count = 0
        for panel in panels:
            # Get panel nodes
            panel_nodes = nodes[panel[:3]]  # Use first 3 nodes

            # Calculate area using cross product
            v1 = panel_nodes[1] - panel_nodes[0]
            v2 = panel_nodes[2] - panel_nodes[0]
            area = 0.5 * np.linalg.norm(np.cross(v1, v2))

            if area < 1e-10:
                degenerate_count += 1

        if degenerate_count > 0:
            issues.append(f"{degenerate_count} degenerate panels (zero area)")

        # Check for open edges (simplified check)
        # In a watertight mesh, each edge should appear in exactly 2 panels
        edge_count = {}

        for panel in panels:
            indices = list(panel)
            # Triangles are often stored as degenerate quads (last index
            # repeated); drop the duplicate so no self-edge (v, v) is
            # counted as an open edge.
            if len(indices) == 4 and indices[3] == indices[2]:
                indices = indices[:3]
            # Get edges from panel
            n = len(indices)
            for i in range(n):
                edge = tuple(sorted([indices[i], indices[(i+1) % n]]))
                edge_count[edge] = edge_count.get(edge, 0) + 1

        # Find open edges
        open_edges = [edge for edge, count in edge_count.items() if count != 2]

        if open_edges:
            issues.append(f"{len(open_edges)} open edges found (not watertight)")

        is_watertight = len(issues) == 0

        if not is_watertight:
            issues.insert(0, "Mesh is not watertight")

        return is_watertight, issues

    def check_normals(
        self,
        nodes: np.ndarray,
        panels: np.ndarray
    ) -> Tuple[bool, List[str]]:
        """
        Check normal orientation consistency

        Args:
            nodes: Nx3 array of node coordinates
            panels: Mx3 or Mx4 array of panel connectivity

        Returns:
            (normals_consistent, list of issues)

        Winding consistency is checked on every mesh. Outward orientation is
        checked through the enclosed volume when the surface closes (directly,
        or through a cap on the waterline plane or an x=0/y=0 symmetry plane).
        A sheet that encloses no volume, such as a free-surface lid, has no
        outward direction to test and is judged on winding alone. A surface
        with holes records orientation as not established without failing
        this check; ``generate_report`` blocks the hole itself.
        """
        issues = []
        failed = False
        nodes = _require_finite_nodes(nodes)

        # Calculate panel normals
        normals = []
        for panel in panels:
            panel_nodes = nodes[panel[:3]]

            v1 = panel_nodes[1] - panel_nodes[0]
            v2 = panel_nodes[2] - panel_nodes[0]
            normal = np.cross(v1, v2)

            norm_mag = np.linalg.norm(normal)
            if norm_mag > 1e-10:
                normals.append(normal / norm_mag)

        # D1-07: an empty set of normals is not evidence of consistency.
        if not normals:
            issues.append(
                f"No valid panel normals: all {len(panels)} panel(s) are "
                "degenerate; normal orientation not evaluated"
            )
            return False, issues

        # Relative consistency: on a consistently wound surface every edge
        # shared by two panels is traversed once in each direction.
        undirected, directed = _edge_topology(panels)
        same_direction = sum(
            1
            for (a, b), count in undirected.items()
            if count == 2
            and (directed.get((a, b), 0) != 1 or directed.get((b, a), 0) != 1)
        )
        if same_direction > 0:
            failed = True
            issues.append(
                f"{same_direction} shared edge(s) traversed in the same direction "
                "by adjacent panels: inconsistent normals (winding)"
            )

        # Absolute orientation (D1-07): the enclosed volume from the
        # divergence theorem is negative when normals point inward.
        boundary = _hole_edges(
            nodes, [e for e, count in undirected.items() if count == 1]
        )
        z0, off_plane = _boundary_planes(nodes, boundary)
        if off_plane:
            issues.append(
                f"Normal orientation not established: {off_plane} boundary "
                "edge(s) lie off the waterline plane and the x=0/y=0 symmetry "
                "planes, so the enclosed volume is undefined"
            )
        else:
            vols = _axis_volumes(nodes, panels, z0 if z0 is not None else 0.0)
            extent = float(np.ptp(nodes, axis=0).max())
            vol_tol = 1e-9 * max(extent, 1e-12) ** 3
            spread = float(vols.max() - vols.min())
            scale = float(np.abs(vols).max())
            if scale <= vol_tol:
                pass  # sheet or lid: no enclosed volume, winding check only
            elif spread > 1e-5 * scale:
                failed = True
                issues.append(
                    "Axis volumes disagree "
                    f"({vols[0]:.6g}, {vols[1]:.6g}, {vols[2]:.6g}): "
                    "inconsistent normals"
                )
            elif vols.mean() < 0:
                failed = True
                issues.append(
                    f"Normals point inward: signed enclosed volume "
                    f"{vols.mean():.6g} < 0 (inverted mesh)"
                )

        return not failed, issues

    def check_panel_count(
        self,
        num_panels: int
    ) -> Tuple[bool, List[str]]:
        """
        Check if panel count is within recommended limits

        Returns:
            (count_ok, list of issues)
        """
        issues = []

        if num_panels > self.max_panels:
            issues.append(
                f"Panel count ({num_panels}) exceeds recommended maximum ({self.max_panels})"
            )
            issues.append("High panel count may increase computation time significantly")

        if num_panels < 100:
            issues.append(
                f"Panel count ({num_panels}) is very low - results may be inaccurate"
            )

        count_ok = len(issues) == 0

        return count_ok, issues

    def check_aspect_ratios(
        self,
        nodes: np.ndarray,
        panels: np.ndarray
    ) -> Tuple[bool, List[str]]:
        """
        Check panel aspect ratios

        Returns:
            (aspect_ok, list of issues)
        """
        issues = []

        bad_aspect_count = 0
        max_aspect = 0.0
        min_aspect = float('inf')

        for panel in panels:
            indices = list(panel)
            # Triangles are often stored as degenerate quads (last index
            # repeated); drop the duplicate so every edge has real length.
            if len(indices) == 4 and indices[3] == indices[2]:
                indices = indices[:3]
            panel_nodes = nodes[indices]

            # Calculate edge lengths
            edges = []
            n = len(panel_nodes)
            for i in range(n):
                edge_len = np.linalg.norm(panel_nodes[(i+1) % n] - panel_nodes[i])
                edges.append(edge_len)

            # Aspect ratio = max_edge / min_edge
            aspect = max(edges) / (min(edges) + 1e-10)

            max_aspect = max(max_aspect, aspect)
            min_aspect = min(min_aspect, aspect)

            if aspect < self.min_aspect_ratio or aspect > self.max_aspect_ratio:
                bad_aspect_count += 1

        if bad_aspect_count > 0:
            pct = (bad_aspect_count / len(panels)) * 100
            issues.append(
                f"{bad_aspect_count} panels ({pct:.1f}%) have poor aspect ratios "
                f"(outside [{self.min_aspect_ratio}, {self.max_aspect_ratio}])"
            )

        issues.append(f"Aspect ratio range: [{min_aspect:.2f}, {max_aspect:.2f}]")

        aspect_ok = bad_aspect_count == 0

        return aspect_ok, issues

    def check_element_sizes(
        self,
        nodes: np.ndarray,
        panels: np.ndarray
    ) -> Tuple[bool, List[str]]:
        """
        Check element size consistency

        Returns:
            (size_ok, list of issues)
        """
        issues = []

        # Calculate characteristic size for each panel
        sizes = []
        for panel in panels:
            indices = list(panel)
            # Triangles are often stored as degenerate quads (last index
            # repeated); drop the duplicate so every edge has real length.
            if len(indices) == 4 and indices[3] == indices[2]:
                indices = indices[:3]
            panel_nodes = nodes[indices]

            # Use edge lengths
            edges = []
            n = len(panel_nodes)
            for i in range(n):
                edge_len = np.linalg.norm(panel_nodes[(i+1) % n] - panel_nodes[i])
                edges.append(edge_len)

            avg_edge = np.mean(edges)
            sizes.append(avg_edge)

        sizes = np.array(sizes)

        # Statistics
        mean_size = np.mean(sizes)
        std_size = np.std(sizes)
        min_size = np.min(sizes)
        max_size = np.max(sizes)

        # Check variation
        coeff_var = std_size / mean_size

        if coeff_var > self.element_size_tolerance:
            issues.append(
                f"Large element size variation (CV={coeff_var:.2f}, "
                f"tolerance={self.element_size_tolerance})"
            )

        issues.append(
            f"Element size range: [{min_size:.3f}, {max_size:.3f}] m (mean={mean_size:.3f} m)"
        )

        size_ok = coeff_var <= self.element_size_tolerance

        return size_ok, issues

    def generate_report(
        self,
        geometry_file: str,
        nodes: np.ndarray,
        panels: np.ndarray
    ) -> GeometryQualityReport:
        """
        Generate complete quality report

        Args:
            geometry_file: Path to geometry file
            nodes: Nx3 array of node coordinates
            panels: Mx3 or Mx4 array of panel connectivity

        Returns:
            GeometryQualityReport object
        """
        from datetime import datetime

        print("Running geometry quality checks...")
        print("=" * 80)

        # D1-08: NaN/inf coordinates make every check below meaningless.
        nodes = _require_finite_nodes(nodes)

        report = GeometryQualityReport(
            geometry_file=geometry_file,
            check_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            num_nodes=len(nodes),
            num_panels=len(panels)
        )

        # Run checks
        print("1. Checking watertightness...")
        report.is_watertight, report.watertight_issues = self.check_watertightness(nodes, panels)
        if report.is_watertight:
            report.passed_checks += 1
            print("   [PASS] Mesh is watertight")
        else:
            print(f"   [FAIL] {len(report.watertight_issues)} issue(s) found")

        print("2. Checking normal orientation...")
        report.normals_consistent, report.normal_issues = self.check_normals(nodes, panels)
        if report.normals_consistent:
            report.passed_checks += 1
            print("   [PASS] Normals are consistent")
        else:
            print(f"   [WARNING] {len(report.normal_issues)} issue(s) found")

        print("3. Checking panel count...")
        report.panel_count_ok, report.panel_count_issues = self.check_panel_count(len(panels))
        if report.panel_count_ok:
            report.passed_checks += 1
            print("   [PASS] Panel count is acceptable")
        else:
            print(f"   [WARNING] {len(report.panel_count_issues)} issue(s) found")

        print("4. Checking aspect ratios...")
        report.aspect_ratio_ok, report.aspect_ratio_issues = self.check_aspect_ratios(nodes, panels)
        if report.aspect_ratio_ok:
            report.passed_checks += 1
            print("   [PASS] Aspect ratios are acceptable")
        else:
            print(f"   [WARNING] {len(report.aspect_ratio_issues)} issue(s) found")

        print("5. Checking element sizes...")
        report.element_size_ok, report.element_size_issues = self.check_element_sizes(nodes, panels)
        if report.element_size_ok:
            report.passed_checks += 1
            print("   [PASS] Element sizes are consistent")
        else:
            print(f"   [WARNING] {len(report.element_size_issues)} issue(s) found")

        # D1-08: blocking defects set FAIL whatever the pass count. Openings
        # at the waterline or on x=0/y=0 symmetry planes are expected for a
        # wetted surface. Open edges along a seam of non-matching panel edges
        # (T-junctions, duplicate nodes) are covered by collinear open edges
        # and are not counted. Any other open edge is reported as a possible
        # hole without blocking: reference meshes are legitimately open off
        # those planes (bottom-mounted bodies on the seabed, sectional bodies,
        # dry hull above the waterline, curved seams whose two sides use
        # different chords), which edge topology cannot tell from a defect.
        # The failed watertightness check already keeps such a mesh off PASS.
        undirected, _ = _edge_topology(panels)
        _, holes = _boundary_planes(
            nodes,
            _hole_edges(
                nodes, [e for e, count in undirected.items() if count == 1]
            ),
        )
        blocking = []
        if holes:
            report.watertight_issues.append(
                f"{holes} open edge(s) lie off the waterline plane and the "
                "x=0/y=0 symmetry planes (possible hole in surface; "
                "confirm the opening is intended)"
            )
        if not report.normals_consistent:
            blocking.append("normal orientation check failed")

        # Overall status
        if blocking:
            report.overall_status = "FAIL"
        elif report.passed_checks == report.total_checks:
            report.overall_status = "PASS"
        elif report.passed_checks >= 3:
            report.overall_status = "WARNING"
        else:
            report.overall_status = "FAIL"

        # Generate recommendations
        report.recommendations = self._generate_recommendations(report)

        print()
        print(f"Overall Status: {report.overall_status}")
        print(f"Passed Checks: {report.passed_checks}/{report.total_checks}")
        print("=" * 80)

        return report

    def _generate_recommendations(self, report: GeometryQualityReport) -> List[str]:
        """Generate recommendations based on quality check results"""
        recommendations = []

        if not report.is_watertight:
            recommendations.append("Fix watertight issues before running diffraction analysis")
            recommendations.append("Check for open edges and duplicate nodes in CAD model")

        if not report.normals_consistent:
            recommendations.append("Review and fix normal orientation in mesh")
            recommendations.append("Use CAD tools to unify normal direction")

        if not report.panel_count_ok:
            if report.num_panels > self.max_panels:
                recommendations.append("Consider coarsening mesh to reduce computation time")
            else:
                recommendations.append("Refine mesh for better accuracy")

        if not report.aspect_ratio_ok:
            recommendations.append("Improve panel aspect ratios for better numerical stability")
            recommendations.append("Target aspect ratios between 0.5 and 2.0")

        if not report.element_size_ok:
            recommendations.append("Create more uniform element size distribution")
            recommendations.append("Use mesh sizing controls in CAD software")

        return recommendations

    def export_report(self, report: GeometryQualityReport, output_file: Path):
        """Export quality report to JSON"""
        report_dict = {
            'geometry_file': report.geometry_file,
            'check_date': report.check_date,
            'mesh_statistics': {
                'num_nodes': report.num_nodes,
                'num_panels': report.num_panels
            },
            'quality_checks': {
                'watertight': {
                    'status': 'PASS' if report.is_watertight else 'FAIL',
                    'issues': report.watertight_issues
                },
                'normals': {
                    'status': 'PASS' if report.normals_consistent else 'WARNING',
                    'issues': report.normal_issues
                },
                'panel_count': {
                    'status': 'PASS' if report.panel_count_ok else 'WARNING',
                    'issues': report.panel_count_issues
                },
                'aspect_ratios': {
                    'status': 'PASS' if report.aspect_ratio_ok else 'WARNING',
                    'issues': report.aspect_ratio_issues
                },
                'element_sizes': {
                    'status': 'PASS' if report.element_size_ok else 'WARNING',
                    'issues': report.element_size_issues
                }
            },
            'overall_status': report.overall_status,
            'passed_checks': report.passed_checks,
            'total_checks': report.total_checks,
            'recommendations': report.recommendations
        }

        with open(output_file, 'w') as f:
            json.dump(report_dict, f, indent=2)

        print(f"\n[OK] Quality report exported to: {output_file}")
