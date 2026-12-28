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
from collections import Counter
from pathlib import Path
from typing import Dict, List, Tuple, Optional
from dataclasses import dataclass, field
import json

from digitalmodel.common import validate


# Historical screening values only. No engineering acceptance source is held.
SCREENING_DEFAULTS = {
    "max_panels": 50000,
    "min_aspect_ratio": 0.1,
    "max_aspect_ratio": 10.0,
    "element_size_tolerance": 0.5,
}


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
    total_checks: int = 6
    degenerate_panel_count: int = 0
    degenerate_issues: List[str] = field(default_factory=list)
    panel_count_low_status: str = "NOT_EVALUATED"
    screening_thresholds: dict = field(default_factory=dict)

    # Recommendations
    recommendations: List[str] = field(default_factory=list)


def _require_finite_nodes(nodes: np.ndarray) -> np.ndarray:
    """Require an N by 3 array of finite real coordinates (D1-08)."""
    try:
        arr = validate.finite_values("nodes", nodes)
    except ValueError as exc:
        raise ValueError("Mesh has non-finite or invalid node coordinates") from exc
    if arr.ndim != 2 or arr.shape[1] != 3:
        raise ValueError("Mesh nodes must be coordinate triples")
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

    Takes finite real node triples and pairs of their zero-based integer indices.
    Returns ``(z0, off_plane_edges)`` with the number of edges off all planes.
    A closed surface or one closed by symmetry alone has no waterline cap.
    """
    nodes = _require_finite_nodes(nodes)
    validate.non_negative_values("Boundary indices", boundary_edges)
    edges = np.asarray(boundary_edges)
    if edges.size == 0:
        return None, 0
    if (edges.dtype.kind not in "iu" or edges.ndim != 2
            or edges.shape[1] != 2 or np.any(edges >= len(nodes))):
        raise ValueError("Expected pairs of zero-based node indices")
    extent = float(np.ptp(nodes, axis=0).max())
    tol = 1e-6 * max(extent, 1.0)
    ends = nodes[edges]
    on_x0 = np.all(np.abs(ends[:, :, 0]) <= tol, axis=1)
    on_y0 = np.all(np.abs(ends[:, :, 1]) <= tol, axis=1)
    off_sym = ~(on_x0 | on_y0)
    if not np.any(off_sym):
        return None, 0
    z0 = float(ends[off_sym][:, :, 2].max())
    on_z0 = np.all(np.abs(ends[:, :, 2] - z0) <= tol, axis=1)
    off_plane = int(np.count_nonzero(~(on_x0 | on_y0 | on_z0)))
    return z0, off_plane


def _surfaces(panels):
    """Group panels by shared edges. Contact at a vertex alone is insufficient."""
    panels = np.asarray(panels)
    owner = {}
    adjacent = [[] for _ in panels]
    for i, panel in enumerate(panels):
        cycle = _panel_cycle(panel)
        for a, b in zip(cycle, cycle[1:] + cycle[:1]):
            j = owner.setdefault((min(a, b), max(a, b)), i)
            if i != j:
                adjacent[i].append(j)
                adjacent[j].append(i)
    remaining = set(range(len(panels)))
    while remaining:
        group = [remaining.pop()]
        for i in group:
            for j in adjacent[i]:
                if j in remaining:
                    remaining.remove(j)
                    group.append(j)
        yield panels[group]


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
        max_panels: Optional[int] = None,
        min_aspect_ratio: Optional[float] = None,
        max_aspect_ratio: Optional[float] = None,
        element_size_tolerance: Optional[float] = None,
        *,
        min_panels: Optional[int] = None,
    ):
        """Set advisory screens. The low panel count screen requires a caller limit."""
        self.screening_thresholds = {}
        for name, value in (
            ("min_panels", min_panels),
            ("max_panels", max_panels),
            ("min_aspect_ratio", min_aspect_ratio),
            ("max_aspect_ratio", max_aspect_ratio),
            ("element_size_tolerance", element_size_tolerance),
        ):
            basis = "caller policy"
            if value is None:
                value = SCREENING_DEFAULTS.get(name)
                basis = "no source" if value is not None else "not supplied"
            elif name.endswith("panels"):
                if type(value) is not int or value < 1:
                    raise ValueError(f"{name} must be a positive integer")
            elif isinstance(value, bool) or not np.isfinite(value) or value < 0:
                raise ValueError(f"{name} must be finite and non-negative")
            setattr(self, name, value)
            self.screening_thresholds[name] = {"value": value, "basis": basis}
        if min_panels is not None and min_panels > self.max_panels:
            raise ValueError("min_panels exceeds max_panels")
        if self.min_aspect_ratio > self.max_aspect_ratio or self.max_aspect_ratio < 1:
            raise ValueError("invalid aspect ratio limits")

    @staticmethod
    def check_degenerate_panels(nodes, panels) -> Tuple[int, List[str]]:
        """Vector area is half the cross product of the two quad diagonals.

        Require finite coordinate triples and three or four zero-based
        integer indices per panel, each within the node array.
        For triangles the fourth vertex coincides with the third. The existing
        1e-10 numerical zero test applies to the complete panel area.
        """
        nodes = _require_finite_nodes(nodes)
        validate.non_negative_values("Panel indices", panels)
        if not len(panels):
            return 0, []
        indices = np.asarray(panels)
        if (indices.dtype.kind not in "iu" or indices.ndim != 2
                or indices.shape[1] not in (3, 4)
                or np.any(indices >= len(nodes))):
            raise ValueError("Panel indices must be zero-based integers within the node array")
        vertices = nodes[indices]
        diagonals = np.cross(
            vertices[:, 2] - vertices[:, 0], vertices[:, -1] - vertices[:, 1]
        )
        areas = 0.5 * np.linalg.norm(diagonals, axis=1)
        count = int(np.count_nonzero(areas < 1e-10))
        return count, [f"{count} degenerate panels (zero area)"] if count else []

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

        _, degenerate_issues = self.check_degenerate_panels(nodes, panels)
        issues.extend(degenerate_issues)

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
            nodes: Nx3 array of finite real node coordinates
            panels: Mx3 or Mx4 array of zero-based integer node indices

        Returns:
            (normals_consistent, list of issues)

        Winding consistency is checked on every mesh. Outward orientation is
        checked through the enclosed volume when the surface closes (directly,
        or through a horizontal cap or an x=0/y=0 symmetry plane). The cap
        contributes zero to the axis integrals even at a bottom opening.
        A sheet that encloses no volume, such as a free-surface lid, has no
        outward direction to test and is judged on winding alone. A surface
        with holes records orientation as not established without failing
        this check. Possible holes are reported as warnings.
        """
        issues = []
        failed = False
        nodes = _require_finite_nodes(nodes)

        # Check the complete panel. The first three quad vertices alone
        # can be collinear even when the fourth encloses nonzero area.
        count, _ = self.check_degenerate_panels(nodes, panels)
        if count == len(panels):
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

        # Signed volumes from disconnected hulls must never cancel.
        boundary_degree = Counter(
            node for edge, count in undirected.items() if count == 1 for node in edge
        )
        for surface in _surfaces(panels):
            edges = undirected if len(surface) == len(panels) else _edge_topology(surface)[0]
            boundary = [e for e, count in edges.items() if count == 1]
            z0, off_plane = _boundary_planes(nodes, boundary)
            vertices = nodes[np.unique(surface)]
            # A non-matching seam (e.g. a moonpool wall meeting the hull)
            # can share vertices without sharing edges. Branching at multiple
            # vertices leaves no independent cap. A single point is contact.
            if z0 is not None and len({
                node for edge in boundary for node in edge if boundary_degree[node] > 2
            }) > 1:
                issues.append("Normal orientation not established: branching boundary")
                continue
            if off_plane:
                issues.append(
                    f"Normal orientation not established: {off_plane} boundary "
                    "edge(s) lie off the waterline plane and the x=0/y=0 symmetry "
                    "planes, so the enclosed volume is undefined"
                )
                continue
            vols = _axis_volumes(nodes, surface, z0 if z0 is not None else 0.0)
            extent = float(np.ptp(vertices, axis=0).max())
            vol_tol = 1e-9 * max(extent, 1e-12) ** 3
            spread = float(vols.max() - vols.min())
            scale = float(np.abs(vols).max())
            if scale <= vol_tol:
                continue  # sheet or lid: no enclosed volume, winding check only
            if spread > 1e-5 * scale:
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
                f"Panel count ({num_panels}) exceeds screening maximum ({self.max_panels})"
            )
            issues.append("High panel count may increase computation time significantly")

        if self.min_panels is not None and num_panels < self.min_panels:
            issues.append(
                f"Panel count ({num_panels}) is very low (caller minimum {self.min_panels})"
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
        coeff_var = std_size / mean_size if mean_size else float("inf")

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
        Generate a quality report from finite coordinates and integer panels.

        Args:
            geometry_file: Path to geometry file
            nodes: Nx3 array of finite real node coordinates
            panels: Mx3 or Mx4 array of zero-based indices into nodes.
                BEMRosetta pads triangles with -1 in the fourth column only.

        Returns:
            GeometryQualityReport object
        """
        from datetime import datetime

        print("Running geometry quality checks...")
        print("=" * 80)

        # D1-08: NaN/inf coordinates make every check below meaningless.
        nodes = _require_finite_nodes(nodes)

        # Translate the reader's padding to a collapsed edge once, before
        # any topology, indexing or area checks. Keep the source mesh intact.
        if (isinstance(panels, np.ndarray) and panels.dtype.kind == "i"
                and panels.ndim == 2 and panels.shape[1] == 4):
            triangles = panels[:, 3] == -1
            if triangles.any():
                panels = panels.copy()
                panels[triangles, 3] = panels[triangles, 2]

        report = GeometryQualityReport(
            geometry_file=geometry_file,
            check_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            num_nodes=len(nodes),
            num_panels=len(panels),
            screening_thresholds=self.screening_thresholds.copy(),
        )

        if self.min_panels is not None:
            report.panel_count_low_status = (
                "PASS" if len(panels) >= self.min_panels else "WARNING"
            )
        report.degenerate_panel_count, report.degenerate_issues = (
            self.check_degenerate_panels(nodes, panels)
        )
        if report.degenerate_panel_count:
            print(f"   [FAIL] {report.degenerate_issues[0]}")
        else:
            report.passed_checks += 1

        # Run checks
        print("1. Checking watertightness...")
        report.is_watertight, report.watertight_issues = self.check_watertightness(nodes, panels)
        if report.is_watertight:
            report.passed_checks += 1
            print("   [PASS] Mesh is watertight")
        else:
            print(f"   [WARNING] {len(report.watertight_issues)} issue(s) found")

        print("2. Checking normal orientation...")
        report.normals_consistent, report.normal_issues = self.check_normals(nodes, panels)
        if report.normals_consistent:
            report.passed_checks += 1
            print("   [PASS] Normals are consistent")
        else:
            print(f"   [FAIL] {len(report.normal_issues)} issue(s) found (blocking)")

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
        # wetted surface. Other open edges are reported as a possible hole
        # but do not block (review finding 2): reference meshes in this
        # repository are legitimately open elsewhere (seabed plane of a
        # bottom-mounted body, section cuts of sectional bodies, panel edges
        # that do not share vertices), which edge matching cannot tell from
        # a hole.
        undirected, _ = _edge_topology(panels)
        _, holes = _boundary_planes(
            nodes, [e for e, count in undirected.items() if count == 1]
        )
        if holes:
            report.watertight_issues.append(
                f"{holes} open edge(s) lie off the waterline plane and the "
                "x=0/y=0 symmetry planes (possible hole in surface; not "
                "blocking: a seabed plane, section cut or non-matching panel "
                "edges also give this)"
            )
        # Preserve the independent winding and inversion checks (#4979).
        if report.degenerate_panel_count or not report.normals_consistent:
            report.overall_status = "FAIL"
        elif report.passed_checks == report.total_checks:
            report.overall_status = "PASS"
        else:
            report.overall_status = "WARNING"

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
            'panel_count_low_status': report.panel_count_low_status,
            'screening_thresholds': report.screening_thresholds,
            'quality_checks': {
                'degenerate_panels': {
                    'status': 'FAIL' if report.degenerate_panel_count else 'PASS',
                    'count': report.degenerate_panel_count,
                    'issues': report.degenerate_issues,
                },
                'watertight': {
                    'status': 'PASS' if report.is_watertight else 'WARNING',
                    'issues': report.watertight_issues
                },
                'normals': {
                    'status': 'PASS' if report.normals_consistent else 'FAIL',  # blocking (#5438)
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
