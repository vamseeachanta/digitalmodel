"""Pre-solve mesh quality gates for diffraction packaging (#608).

Bridges ``MeshPipeline`` (mesh loading) and ``GeometryQualityChecker``
(quality analysis) into a gate with a calibrated blocking policy:

- ``FAIL`` (fewer than 3 of 5 checks pass, or a blocking defect: failed
  normal orientation, or an open edge off the waterline and the x=0/y=0
  symmetry planes) **blocks** solve/package generation — the geometry is
  unusable. Non-finite node coordinates raise ``ValueError``.
- ``WARNING`` is reported but never blocks. Calibration note: legitimate
  diffraction hull meshes are open at the waterline, so the watertightness
  check fails them by design; small meshes also trip the panel-count check.
  Such meshes score WARNING and must pass through.

Reports are written machine-readably to ``mesh_quality_report.json`` in the
package directory and surfaced human-readably by the CLI.
"""

from __future__ import annotations

import contextlib
import io
import json
from dataclasses import asdict, dataclass, field
from pathlib import Path

from digitalmodel.hydrodynamics.diffraction.geometry_quality import (
    GeometryQualityChecker,
    GeometryQualityReport,
)

QUALITY_REPORT_FILENAME = "mesh_quality_report.json"

# Quality checks apply to panel meshes the pipeline can load. Solver-native
# auxiliary formats have no panel topology; .fdf free-surface zones get a
# structural check only (#4641).
_CHECKABLE_EXTENSIONS = {".gdf", ".dat", ".stl"}
_AUXILIARY_EXTENSIONS = {".fdf", ".csf"}


class MeshQualityError(ValueError):
    """A mesh failed blocking quality gates; solve/packaging must not proceed."""


@dataclass
class QualityGateResult:
    """Outcome of the quality gate for a single mesh."""

    label: str
    mesh: str
    status: str  # PASS / WARNING / FAIL / SKIPPED
    blocking: list[str] = field(default_factory=list)
    warnings: list[str] = field(default_factory=list)
    report: GeometryQualityReport | None = None
    curvature: dict | None = None

    def to_dict(self) -> dict:
        data = {
            "label": self.label,
            "mesh": self.mesh,
            "status": self.status,
            "blocking": self.blocking,
            "warnings": self.warnings,
        }
        if self.report is not None:
            data["report"] = asdict(self.report)
        if self.curvature is not None:
            data["curvature"] = self.curvature
        return data


def curvature_gate_issues(
    mesh, hull_type: str | None = None, lref: float | None = None
) -> tuple[list[str], list[str], dict | None]:
    """HullProd curvature gate (#2170 D4): returns (blocking, warnings, signature).

    Blocking: HullProd mesh curvature reliability ``poor`` (sliver triangles,
    non-manifold edges, disconnected components, extreme valence) -- these make
    a panel mesh unusable for diffraction as surely as inverted normals.
    Warning only: monohull saddle area fraction above the hull-type threshold.
    No-op (empty lists, None) when the optional ``hullprod`` extra is absent or
    the screen itself fails; the gate never blocks on its own errors.
    """
    from digitalmodel.hydrodynamics.hull_library.curvature_screen import (
        hullprod_available,
        screen_panel_mesh,
    )

    if not hullprod_available():
        return [], [], None
    try:
        result = screen_panel_mesh(
            mesh, lref=lref, hull_type=hull_type, keep_fields=False
        )
    except Exception as exc:  # noqa: BLE001 - advisory gate must not block on itself
        return [], [f"curvature screen skipped: {exc}"], None

    sig = result.signature
    blocking: list[str] = []
    warnings: list[str] = []
    if sig.reliability == "poor":
        blocking.append(
            "curvature reliability POOR (HullProd mesh diagnostics: slivers, "
            "non-manifold edges or disconnected components); repair the mesh"
        )
    saddle = sig.saddle_warning()
    if saddle:
        warnings.append(saddle)
    return blocking, warnings, sig.model_dump(mode="json")


def _gdf_structural_issues(mesh_path: Path) -> list[str]:
    """WAMIT-GDF structural validity per OrcaWave's strict reader (#740).

    The format allows exactly ONE free-text header line; then line 2 must be
    ``ULEN GRAV`` (two floats), line 3 ``ISX ISY`` (two ints), line 4 the
    panel count (one int). OrcaWave rejects deviations with
    "Unrecognised header" at solve time; failing here moves that error to
    preflight. BEMRosetta's tolerant reader is NOT the arbiter.
    """
    issues: list[str] = []
    try:
        lines = mesh_path.read_text(errors="replace").splitlines()
    except OSError as error:
        return [f"GDF file unreadable: {error}"]
    if len(lines) < 4:
        return ["GDF file has fewer than 4 lines (header, ULEN GRAV, ISX ISY, NPAN)"]

    def _parses(line: str, caster, count: int) -> bool:
        parts = line.split()
        if len(parts) < count:
            return False
        try:
            for part in parts[:count]:
                caster(part)
        except ValueError:
            return False
        return True

    if not _parses(lines[1], float, 2):
        issues.append(
            "GDF line 2 must be 'ULEN GRAV' (two floats); got "
            f"{lines[1]!r}. OrcaWave allows only one header line - extra "
            "leading comment lines are rejected with 'Unrecognised header'."
        )
    if not _parses(lines[2], int, 2):
        issues.append(
            f"GDF line 3 must be 'ISX ISY' (two integers); got {lines[2]!r}."
        )
    if not _parses(lines[3], int, 1):
        issues.append(
            f"GDF line 4 must be the panel count (integer); got {lines[3]!r}."
        )
    return issues


def _fields_parse(line: str, *casters) -> bool:
    """True if the first fields of *line* convert with *casters*, in order."""
    parts = line.split()
    if len(parts) < len(casters):
        return False
    try:
        for caster, part in zip(casters, parts):
            caster(part)
    except ValueError:
        return False
    return True


def _fdf_structural_issues(mesh_path: Path) -> list[str]:
    """Structural validity of a WAMIT-style ``.fdf`` free-surface zone (#4641).

    Checks field order, field type, NPF >= 1 and record count only. The order
    and types come from the labels in the committed L00 validation fixtures,
    not from a cited manual clause: title; RINNER; NPF NTCL; NAL DELR NCIRE
    NGSP; then NPF records of 8 values. A record may span lines, and text after
    a complete record (``end of panel N``) is a comment.
    """
    try:
        lines = mesh_path.read_text(encoding="utf-8", errors="replace").splitlines()
    except OSError as error:
        return [f"FDF file unreadable: {error}"]
    if len(lines) < 4:
        return [
            "FDF file has fewer than 4 lines "
            "(title, RINNER, NPF NTCL, NAL DELR NCIRE NGSP)"
        ]

    issues: list[str] = []
    if not _fields_parse(lines[1], float):
        issues.append(f"FDF line 2 must be 'RINNER' (float); got {lines[1]!r}.")
    if not _fields_parse(lines[2], int, int):
        issues.append(
            f"FDF line 3 must be 'NPF NTCL' (two integers); got {lines[2]!r}."
        )
    if not _fields_parse(lines[3], int, float, int, int):
        issues.append(
            "FDF line 4 must be 'NAL DELR NCIRE NGSP' "
            f"(integer, float, integer, integer); got {lines[3]!r}."
        )
    if issues:
        return issues

    n_panels = int(lines[2].split()[0])
    if n_panels < 1:
        return [f"FDF declares NPF = {n_panels}; at least 1 panel is required."]

    n_values = 0
    for line in lines[4:]:
        for token in line.split():
            try:
                float(token)
            except ValueError:
                if n_values % 8:
                    return [
                        f"FDF panel record {n_values // 8 + 1} holds a "
                        f"non-numeric value: {token!r}."
                    ]
                break  # trailing comment after a complete record
            n_values += 1
            if n_values == 8 * n_panels:
                return []
    return [
        f"FDF declares NPF = {n_panels} panel records but holds "
        f"{n_values // 8} complete record(s) of 8 values."
    ]


def _collect_issues(report: GeometryQualityReport) -> list[str]:
    return (
        list(report.watertight_issues)
        + list(report.normal_issues)
        + list(report.panel_count_issues)
        + list(report.aspect_ratio_issues)
        + list(report.element_size_issues)
    )


def _gdf_orientation_issues(mesh_path: Path) -> tuple[list[str], list[str]]:
    """Return (blocking, warnings) from the panel winding of a GDF mesh.

    The geometry quality checker tests only consistency of normals with their
    mean, so a fully inverted mesh scores the same as an outward one (D2-09).
    The divergence-theorem assessment in ``mesh_orientation`` is applied to
    the symmetry-expanded mesh. Panels that the assessment identifies as
    inverted on a single connected, manifold component block the gate.
    When orientation is not established (several components, non-manifold
    edges or disagreeing axis volumes) a warning is reported instead.
    """
    from digitalmodel.hydrodynamics.diffraction.mesh_orientation import (
        orientation_report,
    )
    from digitalmodel.hydrodynamics.diffraction.mesh_preflight import (
        FLAGS,
        expand_sector,
        read_gdf_mesh,
        validate_symmetry,
    )

    try:
        mesh = read_gdf_mesh(mesh_path)
        declared = next(
            (k for k, v in FLAGS.items() if v == tuple(mesh.symmetry_flags)),
            None,
        )
        if declared is None:
            raise ValueError(
                f"unsupported symmetry flags {mesh.symmetry_flags}")
        validate_symmetry(mesh.symmetry_flags, declared, mesh.vertices,
                          mesh.panels)
        report = orientation_report(expand_sector(mesh))
    except (ValueError, IndexError) as exc:
        return [], [
            f"{mesh_path.name}: panel orientation not established: {exc}"
        ]
    if report.outward and not report.inverted_panels:
        return [], []
    if (report.inverted_panels and report.components == 1
            and report.non_manifold_edges == 0):
        n_panels = len(mesh.panels) * (
            2 ** sum(int(f) for f in mesh.symmetry_flags))
        return [
            f"{mesh_path.name}: {len(report.inverted_panels)} of {n_panels} "
            f"panels are wound inward ({report.describe()}); normals must "
            "point out of the body into the fluid"
        ], []
    return [], [
        f"{mesh_path.name}: panel orientation not established: "
        f"{report.describe()}"
    ]


def run_mesh_quality_gate(
    mesh_path: Path,
    label: str = "mesh",
    *,
    curvature: bool = True,
    hull_type: str | None = None,
    lref: float | None = None,
) -> QualityGateResult:
    """Run the geometry quality checks on one mesh file.

    Control surfaces (``.csf``) are SKIPPED, and so is an ``.fdf`` free-surface
    zone after its structural check, which FAILs an invalid file. Any other
    format without a reader is a FAIL (D2-24). A mesh the reader cannot load is
    a FAIL that names the file (#4641). The checker's console narration
    is suppressed; callers present the result themselves.

    With ``curvature=True`` (default) and the optional ``hullprod`` extra
    installed, the HullProd curvature gate (#2170 D4) also runs: POOR mesh
    reliability blocks, a monohull saddle fraction above the hull-type
    threshold warns. ``hull_type`` enables the saddle threshold; ``lref``
    (typically Lpp) makes the stored signature comparable across hulls.
    """
    mesh_path = Path(mesh_path)
    if mesh_path.suffix.lower() == ".fdf":
        structural = _fdf_structural_issues(mesh_path)
        if structural:
            return QualityGateResult(
                label=label,
                mesh=mesh_path.name,
                status="FAIL",
                blocking=structural,
            )
    if mesh_path.suffix.lower() in _AUXILIARY_EXTENSIONS:
        return QualityGateResult(
            label=label, mesh=mesh_path.name, status="SKIPPED"
        )
    if mesh_path.suffix.lower() not in _CHECKABLE_EXTENSIONS:
        return QualityGateResult(
            label=label,
            mesh=mesh_path.name,
            status="FAIL",
            blocking=[
                f"{mesh_path.name}: no quality check reads this mesh format; "
                f"supported: {', '.join(sorted(_CHECKABLE_EXTENSIONS))}"
            ],
        )

    # Solver-strict structural check first: BEMRosetta's readers are
    # tolerant of malformations that OrcaWave hard-rejects (#740), so a
    # structurally invalid file is a certain solver failure -> blocking.
    if mesh_path.suffix.lower() == ".gdf":
        structural = _gdf_structural_issues(mesh_path)
        if structural:
            return QualityGateResult(
                label=label,
                mesh=mesh_path.name,
                status="FAIL",
                blocking=structural,
            )

    from digitalmodel.hydrodynamics.bemrosetta.core.exceptions import MeshError
    from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline

    try:
        mesh = MeshPipeline().load(mesh_path)
    except MeshError as exc:
        return QualityGateResult(
            label=label,
            mesh=mesh_path.name,
            status="FAIL",
            blocking=[
                f"{mesh_path.name}: mesh file could not be read: {exc.message}"
            ],
        )
    checker = GeometryQualityChecker()
    with contextlib.redirect_stdout(io.StringIO()):
        report = checker.generate_report(
            str(mesh_path), mesh.vertices, mesh.panels
        )

    issues = _collect_issues(report)
    orient_blocking: list[str] = []
    orient_warnings: list[str] = []
    if mesh_path.suffix.lower() == ".gdf":
        orient_blocking, orient_warnings = _gdf_orientation_issues(mesh_path)
    curv_blocking: list[str] = []
    curv_warnings: list[str] = []
    signature: dict | None = None
    if curvature:
        curv_blocking, curv_warnings, signature = curvature_gate_issues(
            mesh, hull_type=hull_type, lref=lref
        )

    curv_blocking = orient_blocking + curv_blocking
    curv_warnings = orient_warnings + curv_warnings
    if report.overall_status == "FAIL" or curv_blocking:
        return QualityGateResult(
            label=label,
            mesh=mesh_path.name,
            status="FAIL",
            blocking=(issues if report.overall_status == "FAIL" else [])
            + curv_blocking,
            warnings=curv_warnings,
            report=report,
            curvature=signature,
        )
    warnings = issues if report.overall_status == "WARNING" else []
    warnings = warnings + curv_warnings
    status = report.overall_status
    if status == "PASS" and curv_warnings:
        status = "WARNING"
    return QualityGateResult(
        label=label,
        mesh=mesh_path.name,
        status=status,
        warnings=warnings,
        report=report,
        curvature=signature,
    )


def enforce_quality_gates(
    results: list[QualityGateResult], output_dir: Path | None = None
) -> list[str]:
    """Write the machine-readable report and raise on any blocking FAIL.

    Returns the non-blocking warning lines (one per warning, prefixed with
    the mesh label) for the caller to surface.
    """
    if output_dir is not None and any(r.status != "SKIPPED" for r in results):
        report_path = Path(output_dir) / QUALITY_REPORT_FILENAME
        report_path.write_text(
            json.dumps(
                [r.to_dict() for r in results],
                indent=2,
                # the checker stores numpy scalars (np.bool_, np.float64)
                default=lambda o: o.item() if hasattr(o, "item") else str(o),
            )
        )

    failed = [r for r in results if r.status == "FAIL"]
    if failed:
        lines = [
            f"{r.label} ('{r.mesh}'): {issue}"
            for r in failed
            for issue in r.blocking
        ]
        raise MeshQualityError(
            "Mesh quality gates failed (geometry unusable for diffraction):\n  "
            + "\n  ".join(lines)
            + f"\nFull report: {QUALITY_REPORT_FILENAME} in the output directory."
        )

    return [
        f"{r.label} ('{r.mesh}') quality {r.status}: {w}"
        for r in results
        for w in r.warnings
    ]
