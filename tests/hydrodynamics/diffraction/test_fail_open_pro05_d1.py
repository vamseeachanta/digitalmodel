"""Fail-closed regressions for issue #4979, group D1 (PRO-05).

Each test reproduces one HIGH finding (D1-01 ... D1-10) with a small synthetic
input and asserts that the analysis raises or flags the defect instead of
returning a plausible result.
"""

from __future__ import annotations

import contextlib
import io
import os
import sys
import time
import types
from math import pi
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.aqwa_ah1_parser import parse_ah1
from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend
from digitalmodel.hydrodynamics.diffraction.aqwa_batch_runner import (
    AQWABatchConfig,
    AQWABatchJobConfig,
    AQWABatchRunner,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_converter import AQWAConverter
from digitalmodel.hydrodynamics.diffraction.aqwa_lis_parser import AQWALISParser
from digitalmodel.hydrodynamics.diffraction.aqwa_result_extractor import (
    AQWAResultExtractor,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
    AQWARunConfig,
    AQWARunner,
    AQWARunResult,
    AQWARunStatus,
)
from digitalmodel.hydrodynamics.diffraction.geometry_quality import (
    GeometryQualityChecker,
)
from digitalmodel.hydrodynamics.diffraction.input_schemas import VesselInertia

FREQS = (0.2, 0.3, 0.4)
SHIP_RAOS_SPEC = Path(__file__).parent / "fixtures" / "spec_ship_raos.yml"


# ---------------------------------------------------------------------------
# Synthetic AQWA listing
# ---------------------------------------------------------------------------


def _lis_text(heading_blocks=((0.0, 1.0), (90.0, 1.0))) -> str:
    """Listing with added mass, damping and one RAO block per heading.

    As in AQWA output, the direction is printed on the first row of a block.
    """
    coeffs = " ".join(f"{k + 1:.4E}" for k in range(12))
    lines = []
    for name in ("ADDED MASS", "DAMPING"):
        lines.append(f"{name}-VARIATION WITH WAVE PERIOD/FREQUENCY")
        lines += [f"  {2 * pi / f:.3f}   {f:.3f}  {coeffs}" for f in FREQS]
    lines.append("R.A.O.S-VARIATION WITH WAVE PERIOD/FREQUENCY")
    for heading, amp in heading_blocks:
        for j, f in enumerate(FREQS):
            pairs = " ".join(f"{amp:.4f} 0.00" for _ in range(6))
            direction = f"{heading:8.2f}" if j == 0 else " " * 8
            lines.append(f"  {2 * pi / f:.3f}   {f:.3f} {direction}   {pairs}")
    return "\n".join(lines)


# ---------------------------------------------------------------------------
# D1-01
# ---------------------------------------------------------------------------


def test_d1_01_rejected_direction_row_does_not_reassign_continuation_rows(tmp_path):
    """A 225 deg block (outside the accepted range) must not overwrite 0 deg."""
    lis = tmp_path / "x.LIS"
    lis.write_text(_lis_text(((0.0, 1.0), (225.0, 9.0))))
    with pytest.raises(ValueError, match="direction row"):
        AQWALISParser(lis).parse_all(expected_frequency_count=3)


# ---------------------------------------------------------------------------
# D1-02
# ---------------------------------------------------------------------------

_ROW = "1.0 2.0 3.0 4.0 5.0 6.0"


def _ah1(*, general=True, truncate_force_phase=False) -> str:
    matrix = ["1 1 1 " + _ROW] + [_ROW] * 5
    lines = ["* test", "1 1 1", "0.0", "0.5"]
    if general:
        lines += ["GENERAL", "1 100.0 1025.0 9.81 0 0"]
    lines += ["ADDEDMASS", *matrix, "DAMPING", *matrix, "FORCERAO"]
    lines += ["1 1 1 " + _ROW, "10 20 30" if truncate_force_phase else _ROW]
    return "\n".join(lines) + "\n"


@pytest.mark.parametrize(
    "text",
    [
        # Declares 2 headings and 3 frequencies, supplies 1 and 2, half a matrix.
        "\n".join(
            ["* t", "1 2 3", "0.0", "0.2 0.4", "ADDEDMASS", "1 1 1 " + _ROW, _ROW, _ROW]
        ),
        _ah1(general=False),
        _ah1(truncate_force_phase=True),
    ],
    ids=["short-counts-and-matrix", "missing-general", "short-forcerao-row"],
)
def test_d1_02_truncated_ah1_is_not_zero_filled(tmp_path, text):
    path = tmp_path / "t.AH1"
    path.write_text(text)
    with pytest.raises(ValueError):
        parse_ah1(path)


# ---------------------------------------------------------------------------
# AQWA runner helpers (D1-03 .. D1-05)
# ---------------------------------------------------------------------------


def _runner(out: Path, *, writes: str | None = None, strict=True) -> AQWARunner:
    """Runner with a stubbed solver that exits 0 and optionally writes a file."""
    runner = AQWARunner(AQWARunConfig(output_dir=out, validation_strict=strict))
    runner._result = AQWARunResult(
        status=AQWARunStatus.PREPARING, output_dir=out, spec_name="vessel"
    )
    runner._result.input_file = out / "vessel.dat"
    runner._detect_executable = lambda: Path("/bin/true")

    def _invoke(**_kwargs):
        if writes is not None:
            (out / "vessel.LIS").write_text(writes)
        return 0, "", ""

    runner._invoke_solver = _invoke
    return runner


# ---------------------------------------------------------------------------
# D1-03
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "writes",
    [None, "not an AQWA listing\n"],
    ids=["no-output", "unextractable-output"],
)
def test_d1_03_zero_exit_without_results_is_not_completed(tmp_path, writes):
    result = _runner(tmp_path, writes=writes, strict=True).execute()
    assert result.status == AQWARunStatus.FAILED
    assert result.diffraction_results is None
    assert result.error_message


# ---------------------------------------------------------------------------
# D1-04
# ---------------------------------------------------------------------------


def test_d1_04_stale_listing_is_not_captured_as_current_results(tmp_path):
    (tmp_path / "OLD_RUN.LIS").write_text(_lis_text())
    stale_same_name = tmp_path / "vessel.LIS"
    stale_same_name.write_text(_lis_text())
    old = time.time() - 3600
    os.utime(stale_same_name, (old, old))

    result = _runner(tmp_path, writes=None, strict=False).execute()

    assert result.status == AQWARunStatus.FAILED
    assert result.lis_file is None
    assert result.diffraction_results is None


def test_d1_04_extractor_and_converter_refuse_a_foreign_listing(tmp_path):
    (tmp_path / "OLD_RUN.LIS").write_text(_lis_text())
    run = AQWARunResult(
        status=AQWARunStatus.COMPLETED, output_dir=tmp_path, spec_name="vessel"
    )
    run.input_file = tmp_path / "vessel.dat"
    extraction = AQWAResultExtractor(water_depth=100.0).extract(run)
    assert extraction.success is False
    assert extraction.results is None

    (tmp_path / "OTHER_RUN.LIS").write_text(_lis_text())
    with pytest.raises(ValueError, match="Ambiguous"):
        AQWAConverter(tmp_path, "vessel")


def test_d1_04_captured_listing_under_relative_output_dir_is_found(
    tmp_path, monkeypatch
):
    # The runner captures output_dir / name; with a relative output_dir the
    # captured path already carries that prefix and must not gain it twice.
    monkeypatch.chdir(tmp_path)
    out = Path("output")
    out.mkdir()
    (out / "vessel.LIS").write_text(_lis_text(), encoding="utf-8")
    run = AQWARunResult(
        status=AQWARunStatus.COMPLETED, output_dir=out, spec_name="vessel"
    )
    run.lis_file = out / "vessel.LIS"
    selected, reason = AQWAResultExtractor(water_depth=100.0)._select_lis_file(run)
    assert reason is None
    assert selected == out / "vessel.LIS"

    bare = AQWARunResult(
        status=AQWARunStatus.COMPLETED, output_dir=out, spec_name="vessel"
    )
    bare.lis_file = Path("vessel.LIS")
    selected, reason = AQWAResultExtractor(water_depth=100.0)._select_lis_file(bare)
    assert reason is None
    assert selected == out / "vessel.LIS"


# ---------------------------------------------------------------------------
# D1-05
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "status",
    [
        AQWARunStatus.CANCELLED,
        AQWARunStatus.DRY_RUN,
        AQWARunStatus.PENDING,
        AQWARunStatus.RUNNING,
    ],
)
def test_d1_05_extractor_requires_completed_run(tmp_path, status):
    (tmp_path / "x.LIS").write_text(_lis_text())
    extraction = AQWAResultExtractor(water_depth=100.0).extract(
        AQWARunResult(status=status, output_dir=tmp_path, spec_name="x")
    )
    assert extraction.success is False
    assert extraction.results is None


def test_d1_05_batch_dry_run_does_not_extract_directory_listing(tmp_path):
    out = tmp_path / "job"
    out.mkdir()
    (out / "x.LIS").write_text(_lis_text())
    runner = AQWABatchRunner(
        AQWABatchConfig(
            jobs=[
                AQWABatchJobConfig(
                    spec_path=SHIP_RAOS_SPEC, output_dir=out, dry_run=True
                )
            ],
            base_output_dir=tmp_path,
            run_config=AQWARunConfig(dry_run=True),
        )
    )
    result = runner._process_single_job(runner._config.jobs[0])
    assert result.status == "dry_run"
    assert result.diffraction_results is None


# ---------------------------------------------------------------------------
# Geometry quality (D1-07, D1-08)
# ---------------------------------------------------------------------------


def _box(n=5, drop=()):
    """Closed unit cube of n x n quads per face, outward winding."""
    index: dict = {}
    pts: list = []
    panels: list = []

    def nid(p):
        key = tuple(np.round(p, 9))
        if key not in index:
            index[key] = len(pts)
            pts.append(p)
        return index[key]

    grid = np.linspace(0.0, 1.0, n + 1)
    for axis in range(3):
        u, v = [a for a in range(3) if a != axis]
        for side in (0, 1):
            for i in range(n):
                for j in range(n):
                    if (axis, side, i, j) in drop:
                        continue
                    quad = []
                    for a, b in ((i, j), (i + 1, j), (i + 1, j + 1), (i, j + 1)):
                        p = np.zeros(3)
                        p[axis], p[u], p[v] = side, grid[a], grid[b]
                        quad.append(nid(p))
                    corners = np.array([pts[q] for q in quad])
                    normal = np.cross(corners[1] - corners[0], corners[2] - corners[0])
                    if normal[axis] * (1 if side else -1) < 0:
                        quad = quad[::-1]
                    panels.append(quad)
    return np.array(pts), np.array(panels)


def _report(nodes, panels):
    with contextlib.redirect_stdout(io.StringIO()):
        return GeometryQualityChecker().generate_report("box", nodes, panels)


def test_d1_07_inverted_and_degenerate_meshes_do_not_pass_normals():
    nodes, panels = _box()
    assert _report(nodes, panels).overall_status == "PASS"  # reference

    ok, issues = GeometryQualityChecker().check_normals(nodes, panels[:, ::-1])
    assert ok is False
    assert any("inward" in i for i in issues)
    assert _report(nodes, panels[:, ::-1]).overall_status == "FAIL"

    ok, issues = GeometryQualityChecker().check_normals(
        np.zeros((4, 3)), np.array([[0, 1, 2, 3]])
    )
    assert ok is False
    assert issues


def test_d1_08_blocking_geometry_defects_fail_overall_status():
    nodes, panels = _box()

    mixed = panels.copy()
    mixed[::2] = mixed[::2, ::-1]
    assert _report(nodes, mixed).overall_status == "FAIL"

    # One interior panel removed from the x = 1 face: a hole, not a waterline.
    # Off-plane openings are reported but do not block (reference meshes are
    # legitimately open off those planes); the mesh still cannot PASS.
    hole_nodes, hole_panels = _box(drop={(0, 1, 1, 1)})
    hole = _report(hole_nodes, hole_panels)
    assert hole.overall_status == "WARNING"
    assert not hole.is_watertight
    assert any("possible hole" in i for i in hole.watertight_issues)
    # Through a hole the enclosed volume is undefined: orientation is
    # recorded as not established instead of being passed.
    assert any("not established" in i for i in hole.normal_issues)

    bad = nodes.copy()
    bad[0] = np.nan
    with pytest.raises(ValueError, match="non-finite"):
        _report(bad, panels)


def _box_with_hanging_nodes():
    """Unit cube of single quads whose x = 1 face is split 2 x 2.

    The split face meets its four neighbours along T-junctions: each seam is
    one long edge on one side and two half edges on the other, so all of them
    are open edges of a surface that is geometrically closed.
    """
    nodes, panels = _box(n=1)
    face = [k for k, q in enumerate(panels) if np.all(nodes[q][:, 0] == 1.0)]
    assert len(face) == 1
    pts = [tuple(p) for p in nodes]

    def nid(p):
        p = tuple(float(c) for c in p)
        if p not in pts:
            pts.append(p)
        return pts.index(p)

    keep = [q.tolist() for k, q in enumerate(panels) if k != face[0]]
    for y0 in (0.0, 0.5):
        for z0 in (0.0, 0.5):
            quad = [nid((1.0, y, z)) for y, z in (
                (y0, z0), (y0 + 0.5, z0), (y0 + 0.5, z0 + 0.5), (y0, z0 + 0.5)
            )]
            keep.append(quad)  # (+y, +z) order: outward +x normal
    return np.array(pts), np.array(keep)


def test_d1_08_hanging_node_seams_are_not_holes():
    nodes, panels = _box_with_hanging_nodes()
    report = _report(nodes, panels)
    assert report.overall_status == "WARNING"  # open edges, no block
    assert not any("hole" in i for i in report.watertight_issues)
    ok, issues = GeometryQualityChecker().check_normals(nodes, panels)
    assert ok is True
    assert not any("not established" in i for i in issues)
    # Orientation is evaluated through the seams, so inversion still blocks.
    ok, issues = GeometryQualityChecker().check_normals(nodes, panels[:, ::-1])
    assert ok is False
    assert any("inward" in i for i in issues)
    assert _report(nodes, panels[:, ::-1]).overall_status == "FAIL"


REPO_ROOT = Path(__file__).parents[3]

# Reference meshes that are WARNING on main and were turned into FAIL by the
# first off-plane open-edge rule: curved seams with different chords on each
# side (2.7, 2.9), a bottom-mounted cylinder open on the seabed (3.1), a hull
# open at a deck above the waterline (L01), a sectional pontoon open at its
# cut planes (L04, L05).
MUST_NOT_BLOCK_MESHES = [
    "docs/domains/orcawave/L00_validation_wamit/2.7/OrcaWave v11.0 files/PyramidZC08.gdf",
    "docs/domains/orcawave/L00_validation_wamit/2.7/Wamit v7.3 files/PyramidZC08.gdf",
    "docs/domains/orcawave/L00_validation_wamit/2.7/benchmark/spec_orcawave/pyramid_zc08.gdf",
    "docs/domains/orcawave/L00_validation_wamit/2.9/OrcaWave v11.0 files/OWBody.gdf",
    "docs/domains/orcawave/L00_validation_wamit/2.9/Wamit v7.3 files/no damping lid/test02.gdf",
    "docs/domains/orcawave/L00_validation_wamit/2.9/Wamit v7.3 files/with damping lid/test02a.gdf",
    "docs/domains/orcawave/L00_validation_wamit/2.9/benchmark/spec_orcawave/val_moonpool_body.gdf",
    "docs/domains/orcawave/L00_validation_wamit/3.1/OrcaWave v11.0 files/BMC.gdf",
    "docs/domains/orcawave/L00_validation_wamit/3.1/Wamit v6.4S files/bmc.gdf",
    "docs/domains/orcawave/L00_validation_wamit/3.1/benchmark/BMC.gdf",
    "docs/domains/orcawave/L00_validation_wamit/3.1/benchmark/spec_orcawave/val_bmc.gdf",
    "docs/domains/orcawave/examples/L01_default_vessel/L01 Vessel mesh.gdf",
    "docs/domains/orcawave/examples/L04 Sectional bodies/L04 Pontoon.gdf",
    "docs/domains/orcawave/examples/L05 Panel pressures/L05 Pontoon.gdf",
]


@pytest.mark.parametrize(
    "rel", MUST_NOT_BLOCK_MESHES, ids=[Path(r).name for r in MUST_NOT_BLOCK_MESHES]
)
def test_d1_08_reference_meshes_open_off_plane_are_not_blocked(rel):
    from digitalmodel.hydrodynamics.diffraction.quality_gates import (
        run_mesh_quality_gate,
    )

    mesh = REPO_ROOT / rel
    if not mesh.is_file():
        pytest.skip(f"reference mesh not present: {rel}")
    result = run_mesh_quality_gate(mesh, curvature=False)
    assert result.status != "FAIL", result.blocking
    assert result.report.overall_status != "FAIL"
    assert not result.report.is_watertight  # openings are still reported


# ---------------------------------------------------------------------------
# D1-09
# ---------------------------------------------------------------------------


@pytest.fixture
def stub_capytaine(monkeypatch):
    """BEM stub returning only hydrostatic stiffness (no displaced volume)."""
    stiffness = np.zeros((6, 6))
    stiffness[2, 2] = 1025.0 * 9.81 * 100.0
    solver = types.ModuleType("digitalmodel.hydrodynamics.capytaine.solver")
    solver.run_bem_analysis = lambda *a, **k: types.SimpleNamespace(
        hydrostatic_stiffness=stiffness
    )
    models = types.ModuleType("digitalmodel.hydrodynamics.capytaine.models")
    for name in ("BodyConfig", "MeshConfig", "WaveConditions"):
        setattr(models, name, lambda *a, **k: None)
    models.MeshFormat = types.SimpleNamespace(AUTO="auto")
    monkeypatch.setitem(sys.modules, solver.__name__, solver)
    monkeypatch.setitem(sys.modules, models.__name__, models)


def test_d1_09_validate_mesh_does_not_pass_unevaluated_or_unbounded_checks(
    tmp_path, stub_capytaine
):
    from digitalmodel.hydrodynamics.diffraction.deck_validation import validate_mesh

    mesh = tmp_path / "m.gdf"
    mesh.write_text("x")

    out = validate_mesh(mesh, expected_waterplane_m2=100.0, expected_mass_t=9.0e4)
    assert out["checks"]["floats_at_expected_mass"] is None
    assert out["passed"] is False

    for tol in (float("inf"), float("nan"), -0.1):
        with pytest.raises(ValueError, match="tol"):
            validate_mesh(mesh, expected_waterplane_m2=10.0, tol=tol)
    with pytest.raises(ValueError, match="expected_waterplane_m2"):
        validate_mesh(mesh, expected_waterplane_m2=0.0)


# ---------------------------------------------------------------------------
# D1-10
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "tensor",
    [{"Ixx": 5e9, "iyy": 7e9, "Izz_": 8e9}, {}, {"Ixx": 5e9, "Iyy": 7e9}],
    ids=["misspelled-keys", "empty", "missing-izz"],
)
def test_d1_10_incomplete_inertia_tensor_is_rejected(tensor):
    with pytest.raises(ValueError, match="inertia_tensor"):
        VesselInertia(mass=1e7, centre_of_gravity=[0, 0, 0], inertia_tensor=tensor)

    # The deck writer also refuses a tensor that bypassed schema validation.
    unvalidated = VesselInertia.model_construct(
        mass=1e7, centre_of_gravity=[0, 0, 0], inertia_tensor=tensor
    )
    with pytest.raises(ValueError, match="inertia_tensor"):
        AQWABackend._compute_inertia(unvalidated)
