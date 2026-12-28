# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Solver-free diagnostics specified by agent-pack section 5 (G0/G4/G5)."""

import ast
import importlib.util
import logging
import multiprocessing
import subprocess
import sys
from collections import Counter
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

PACKAGE = Path(__file__).resolve().parents[4] / "src/digitalmodel/solvers/orcawave"


def load_helper(name, relative_path):
    """Load only the audited helper, without unrelated solver initializers."""
    spec = importlib.util.spec_from_file_location(name, PACKAGE / relative_path)
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


orchestrator = load_helper("pack_orchestrator", "diffraction/orchestrator.py")
OrcaFlexConverter = load_helper(
    "pack_converter", "diffraction/scripts/convert_to_orcaflex.py"
).OrcaFlexConverter
geometry = load_helper(
    "pack_geometry", "diffraction/scripts/validate_geometry.py"
)
GeometryValidator = geometry.GeometryValidator


@pytest.fixture
def workflow(tmp_path):
    config = tmp_path / "config.yml"
    config.write_text("analysis: {}\n", encoding="utf-8")
    result = orchestrator.OrcaWaveOrchestrator(config_path=str(config))
    result.results_dir = tmp_path / "results"
    result.vessel_name = "synthetic"
    result._create_output_directories()
    return result


def test_g0_syntax():
    paths = sorted(PACKAGE.rglob("*.py"))
    assert paths
    for path in paths:
        tree = ast.parse(path.read_text(encoding="utf-8-sig"), filename=str(path))
        assert isinstance(tree, ast.Module)


def test_g0_geometry_rejects_empty_directory(tmp_path):
    """Pack section 5, G0-GEOMETRY (revision 2, 2026): absence must raise."""
    with pytest.raises((FileNotFoundError, ValueError)):
        GeometryValidator(str(tmp_path)).validate_all(parallel=False)


@pytest.mark.parametrize("parallel", [False, True])
@pytest.mark.parametrize("contents", ["empty", "missing", "unrelated"])
def test_g0_geometry_absence_refused_before_work(tmp_path, monkeypatch, parallel, contents):
    """G0-GEOMETRY, pack section 5 (revision 2, 2026), not a mesh threshold.

    Independently constructed input sets contain no requested regular files;
    therefore validation must raise without parsing or starting a worker pool.
    A prior result cannot turn missing current input into a successful return.
    """
    geometry_path = tmp_path / "missing" if contents == "missing" else tmp_path
    if contents == "unrelated":
        (tmp_path / "unrequested.obj").touch()
    validator = GeometryValidator(str(geometry_path))
    validator.results["previous.obj"] = object()

    def unexpected_work(*args, **kwargs):
        pytest.fail("missing geometry reached validation or worker creation")

    monkeypatch.setattr(validator, "validate_file", unexpected_work)
    monkeypatch.setattr(geometry, "ProcessPoolExecutor", unexpected_work)
    with pytest.raises(FileNotFoundError, match="No requested geometry files"):
        validator.validate_all(parallel=parallel)


@pytest.fixture
def requested_geometry():
    """Read the legacy filename registry without duplicating dataset identifiers."""
    tree = ast.parse(Path(geometry.__file__).read_text(encoding="utf-8"))
    method = next(node for node in ast.walk(tree)
                  if isinstance(node, ast.FunctionDef) and node.name == "validate_all")
    registry = next(node.value for node in ast.walk(method)
                    if isinstance(node, ast.Assign)
                    and any(isinstance(target, ast.Name) and target.id == "geometry_files"
                            for target in node.targets))
    return ast.literal_eval(registry)


@pytest.mark.parametrize("parallel", [False, True])
def test_g0_geometry_directories_are_not_input_files(
    tmp_path, requested_geometry, parallel, monkeypatch
):
    """G0-GEOMETRY requires files; matching directory names contain no mesh."""
    for name in requested_geometry:
        (tmp_path / name).mkdir()

    def unexpected_pool(*args, **kwargs):
        pytest.fail("directories reached worker creation")

    monkeypatch.setattr(geometry, "ProcessPoolExecutor", unexpected_pool)
    with pytest.raises(FileNotFoundError, match="No requested geometry files"):
        GeometryValidator(str(tmp_path)).validate_all(parallel=parallel)


@pytest.mark.parametrize("fallback", [False, True])
def test_g0_geometry_present_input_keeps_dispatch_contract(
    tmp_path, requested_geometry, monkeypatch, fallback
):
    """Dispatch identity is checked by a sentinel, without qualifying mesh parsing.

    Every requested regular file is present. A failed process-pool start must
    still retry sequentially without changing dispatch order or format.
    """
    for filename in requested_geometry:
        (tmp_path / filename).touch()
    expected = object()
    calls = []
    validator = GeometryValidator(str(tmp_path))

    def validate(path, kind):
        calls.append((path, kind))
        return expected

    def unavailable_pool(*args, **kwargs):
        raise PermissionError("synthetic process-pool restriction")

    monkeypatch.setattr(validator, "validate_file", validate)
    monkeypatch.setattr(geometry, "ProcessPoolExecutor", unavailable_pool)
    assert validator.validate_all(parallel=fallback) == {
        name: expected for name in requested_geometry
    }
    assert calls == [(tmp_path / name, kind)
                     for name, kind in requested_geometry.items()]


@pytest.mark.parametrize("excel_present", [False, True])
def test_g0_components_empty_csv_rejected(tmp_path, excel_present):
    (tmp_path / "csv_outputs").mkdir()
    if excel_present:
        # Selection must refuse the empty CSV source, not silently switch formats.
        (tmp_path / "results.xlsx").write_bytes(b"unread synthetic workbook")
    converter = OrcaFlexConverter(str(tmp_path), str(tmp_path / "out"))
    with pytest.raises(FileNotFoundError, match="No CSV results"):
        converter.load_orcawave_results()
    assert converter.vessel_data is None
    assert not list(converter.output_dir.iterdir())


def test_g0_components_direct_csv_rejected(tmp_path):
    converter = OrcaFlexConverter(str(tmp_path), str(tmp_path / "out"))
    with pytest.raises(FileNotFoundError, match="No CSV results"):
        converter._load_from_csv(tmp_path)


def test_g0_components_properties_only_csv_rejected(tmp_path):
    csv_dir = tmp_path / "csv_outputs"
    csv_dir.mkdir()
    properties = ["displacement", "cog_x", "cog_y", "cog_z", "cob_x",
                  "cob_y", "cob_z", "waterplane_area", "metacentric_height"]
    (csv_dir / "vessel_properties.csv").write_text(
        "property,value\n" + "".join(f"{key},1\n" for key in properties),
        encoding="utf-8",
    )
    converter = OrcaFlexConverter(str(tmp_path), str(tmp_path / "out"))
    with pytest.raises(FileNotFoundError, match="No CSV results"):
        converter.load_orcawave_results()
    assert converter.vessel_data is None
    assert not list(converter.output_dir.iterdir())


@pytest.mark.parametrize("files", [
    {"unrelated.csv"},
    {"frequencies.csv", "directions.csv"},
    {"directions.csv", "added_mass_11.csv"},
    {"frequencies.csv", "added_mass_11.csv"},
    {"frequencies.csv", "directions.csv", "added_mass_unused.csv"},
])
def test_g0_components_missing_sources_rejected_before_allocation(tmp_path, monkeypatch, files):
    contents = {"frequencies.csv": "frequency\n0.5\n",
                "directions.csv": "direction\n30\n"}
    for name in files:
        (tmp_path / name).write_text(contents.get(name, "value\n1\n"), encoding="utf-8")

    def unexpected_allocation(*args, **kwargs):
        pytest.fail("coefficient allocation preceded source validation")

    monkeypatch.setattr(np, "zeros", unexpected_allocation)
    converter = OrcaFlexConverter(str(tmp_path), str(tmp_path / "out"))
    with pytest.raises(FileNotFoundError, match="No CSV results"):
        converter._load_from_csv(tmp_path)


@pytest.mark.parametrize("value", [0.0, 7.25])
@pytest.mark.parametrize("family", ["added_mass", "damping", "excitation_force"])
def test_nonempty_csv_values_are_preserved(tmp_path, value, family):
    """Nonempty legacy input is readable; this does not qualify missing channels."""
    (tmp_path / "frequencies.csv").write_text("frequency\n0.5\n", encoding="utf-8")
    (tmp_path / "directions.csv").write_text("direction\n30\n", encoding="utf-8")
    component = "1" if family == "excitation_force" else "11"
    content = f"real,imag\n{value},0\n" if family == "excitation_force" else f"value\n{value}\n"
    (tmp_path / f"{family}_{component}.csv").write_text(content, encoding="utf-8")
    result = OrcaFlexConverter(str(tmp_path), str(tmp_path / "out"))._load_from_csv(tmp_path)
    np.testing.assert_array_equal(result.frequencies, [0.5])
    np.testing.assert_array_equal(result.directions, [30])
    assert getattr(result, family).flat[0] == value


def test_g0_components_phase3_refuses_empty_output(workflow, monkeypatch, caplog):
    real_run = subprocess.run
    calls = []

    def converter_only(command, **kwargs):
        assert Path(command[1]) == workflow.scripts_dir / "convert_to_orcaflex.py"
        # Only the solver-free Python converter may run, with captured output.
        kwargs["creationflags"] = getattr(subprocess, "CREATE_NO_WINDOW", 0)
        result = real_run(command, **kwargs)
        calls.append(result)
        return result

    monkeypatch.setattr(orchestrator.subprocess, "run", converter_only)
    with caplog.at_level(logging.ERROR):
        success = workflow._phase3_results_processing()
    assert calls
    assert calls[0].returncode == 1
    assert (workflow.results_dir / "csv_outputs").is_dir()
    assert not success
    assert workflow.workflow_state["results_converted"] is False
    assert "No CSV results" in caplog.text
    assert not list((workflow.results_dir / "orcaflex").iterdir())


@pytest.mark.parametrize("source", ["hdf5", "csv", "excel"])
def test_format_selection_preserved(tmp_path, monkeypatch, source):
    converter = OrcaFlexConverter(str(tmp_path), str(tmp_path / "out"))
    expected = object()
    if source == "hdf5":
        (tmp_path / "results.h5").touch()
        (tmp_path / "csv_outputs").mkdir()
    elif source == "csv":
        csv_dir = tmp_path / "csv_outputs"
        csv_dir.mkdir()
        (csv_dir / "frequencies.csv").write_text("frequency\n0.5\n", encoding="utf-8")
        (csv_dir / "directions.csv").write_text("direction\n30\n", encoding="utf-8")
        (csv_dir / "added_mass_11.csv").write_text("value\n7.25\n", encoding="utf-8")
    (tmp_path / "results.xlsx").touch()
    monkeypatch.setattr(converter, f"_load_from_{source}", lambda path: expected)
    for other in {"hdf5", "csv", "excel"} - {source}:
        monkeypatch.setattr(converter, f"_load_from_{other}",
                            lambda path: pytest.fail("lower-priority format selected"))
    assert converter.load_orcawave_results() is expected


@pytest.fixture
def open_triangle():
    return np.eye(3), np.array([[0, 1, 2]])


@pytest.fixture
def open_triangle_stats(tmp_path, open_triangle):
    vertices, faces = open_triangle
    return GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic.obj", "obj", vertices, faces
    )


def test_g4_open_triangle_preconditions(open_triangle, open_triangle_stats):
    _, faces = open_triangle
    edges = Counter(tuple(sorted((face[i], face[(i + 1) % 3])))
                    for face in faces for i in range(3))
    assert sum(count == 1 for count in edges.values()) == 3
    assert open_triangle_stats.volume == pytest.approx(1 / 6)


def test_g4_closure_rejects_open_triangle(open_triangle_stats):
    assert not open_triangle_stats.is_watertight


def test_g5_incomplete_results_precondition(workflow):
    assert workflow._check_data_completeness() is False


def test_g5_state_refuses_incomplete_results(workflow):
    success = workflow._phase4_quality_assurance()
    assert (success, workflow.workflow_state["quality_checked"]) == (False, False)


# Synthetic topology expands the open-triangle fixture above, from issue 2738.
# Counts here describe connectivity, not engineering tolerances.
@pytest.fixture
def tetrahedron():
    vertices = np.vstack((np.zeros(3), np.eye(3)))
    faces = np.array([[0, 2, 1], [0, 1, 3], [0, 3, 2], [1, 2, 3]])
    return vertices, faces


@pytest.mark.parametrize("separate_vertices", [False, True])
def test_closed_tetrahedron_topology(tmp_path, tetrahedron, separate_vertices):
    vertices, faces = tetrahedron
    if separate_vertices:
        # STL represents each triangle with its own coordinate records.
        vertices = vertices[faces].reshape(-1, 3)
        faces = np.arange(len(vertices)).reshape(-1, 3)
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices, faces
    )
    assert stats.is_watertight
    assert stats.num_edges == 6  # Six distinct edges of the fixture tetrahedron.


# S085: a repeated position is a duplicate only in topological context.
# STL repeats coordinates per facet by format; an indexed mesh that reaches one
# position through two referenced indices has an unwelded seam.
@pytest.mark.parametrize("format_type,separate_vertices,extra_record,expected", [
    ("stl_ascii", True, False, False),
    ("stl_binary", True, False, False),
    ("obj", False, False, False),
    ("obj", True, False, True),
    ("obj", False, True, False),  # Unreferenced repeated record.
])
def test_duplicate_vertices_use_topology_context(
    tmp_path, tetrahedron, format_type, separate_vertices, extra_record, expected
):
    vertices, faces = tetrahedron
    if separate_vertices:
        vertices = vertices[faces].reshape(-1, 3)
        faces = np.arange(len(vertices)).reshape(-1, 3)
    if extra_record:
        vertices = np.vstack((vertices, vertices[0]))
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", format_type, vertices, faces
    )
    assert stats.has_duplicate_vertices is expected
    assert stats.is_watertight  # Welded closure is unchanged by the encoding.


# S083: an edge ratio with a zero-length edge is unbounded. The face must
# report an infinite aspect ratio, never the maximum of the other faces.
@pytest.mark.parametrize("bad_face", [[0, 0, 1], [1, 2, 2], [3, 3, 3]])
@pytest.mark.parametrize("index_type", [int, np.int32])
def test_zero_length_edge_aspect_ratio_unbounded(
    tmp_path, tetrahedron, bad_face, index_type
):
    vertices, faces = tetrahedron
    validator = GeometryValidator(str(tmp_path))
    closed = validator._compute_mesh_statistics("synthetic", "obj", vertices, faces)
    # Fixture faces: edges 1, 1, sqrt(2) and one equilateral face, sqrt(2) each.
    assert closed.max_aspect_ratio == pytest.approx(np.sqrt(2.0))
    faces = np.vstack((faces, bad_face)).astype(index_type)
    stats = validator._compute_mesh_statistics("synthetic", "obj", vertices, faces)
    assert stats.max_aspect_ratio == np.inf
    assert stats.has_degenerate_faces
    assert validator._assess_quality(stats) < validator._assess_quality(closed)


# S084: the reported volume is the absolute signed volume, so orientation is
# reported separately from directed-edge incidence and the signed volume sign.
@pytest.mark.parametrize("case,expected", [
    ("as_built", "outward"),
    ("reversed", "inward"),
    ("one_flipped", "inconsistent"),
    ("hole", "undetermined"),
])
@pytest.mark.parametrize("separate_vertices", [False, True])
@pytest.mark.parametrize("index_type", [int, np.int32])
def test_orientation_reported_beside_absolute_volume(
    tmp_path, tetrahedron, case, expected, separate_vertices, index_type
):
    vertices, faces = tetrahedron
    if case == "reversed":
        faces = faces[:, ::-1]
    elif case == "one_flipped":
        faces = np.vstack((faces[:-1], faces[-1][::-1]))
    elif case == "hole":
        faces = faces[:-1]
    if separate_vertices:
        vertices = vertices[faces].reshape(-1, 3)
        faces = np.arange(len(vertices)).reshape(-1, 3)
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "stl_binary", vertices, faces.astype(index_type)
    )
    assert stats.orientation == expected
    if case in ("as_built", "reversed"):
        # Unit right tetrahedron: volume 1/6 whichever way the faces wind.
        assert stats.volume == pytest.approx(1.0 / 6.0)
        assert stats.is_watertight


def box(length, width, height, offset=(0.0, 0.0, 0.0), reverse=False):
    """Closed box, faces wound outward (or inward when reversed)."""
    corners = np.array([[x, y, z] for z in (0, height) for y in (0, width)
                        for x in (0, length)], dtype=float) + offset
    faces = np.array([
        [0, 2, 3], [0, 3, 1], [4, 5, 7], [4, 7, 6],  # bottom, top
        [0, 1, 5], [0, 5, 4], [2, 6, 7], [2, 7, 3],  # y = 0, y = width
        [0, 4, 6], [0, 6, 2], [1, 3, 7], [1, 7, 5],  # x = 0, x = length
    ])
    return corners, faces[:, ::-1] if reverse else faces


def two_shells(first, second):
    """One mesh holding two disjoint closed shells."""
    (v1, f1), (v2, f2) = first, second
    return np.vstack((v1, v2)), np.vstack((f1, f2 + len(v1)))


# S084, multiple shells: disjoint shells share no edge, so each shell's sign
# is checked; a reversed shell must not hide behind the net volume.
@pytest.mark.parametrize("second,reverse_first,reverse_second,expected,volume", [
    # Catamaran: two 30 x 4 x 3 m hulls, 360 m3 each.
    ("demi_hull", False, False, "outward", 720.0),
    ("demi_hull", True, True, "inward", 720.0),
    ("demi_hull", False, True, "mixed", 0.0),  # 360 - 360
    # Hull 30 x 4 x 3 = 360 m3 plus a 2.5 x 1 x 1 = 2.5 m3 skeg.
    ("skeg", False, False, "outward", 362.5),
    ("skeg", False, True, "mixed", 357.5),  # 360 - 2.5
    ("skeg", True, False, "mixed", 357.5),  # |-360 + 2.5|
    # The 2.5 m3 box below hull corner (0, 0, 0), sharing that one welded
    # vertex but no edge: still two shells.
    ("corner_box", False, False, "outward", 362.5),
    ("corner_box", False, True, "mixed", 357.5),  # 360 - 2.5
    ("corner_box", True, False, "mixed", 357.5),  # |-360 + 2.5|
])
@pytest.mark.parametrize("separate_vertices", [False, True])
def test_orientation_checked_per_shell(
    tmp_path, second, reverse_first, reverse_second, expected, volume,
    separate_vertices,
):
    hull = box(30.0, 4.0, 3.0, reverse=reverse_first)
    if second == "demi_hull":
        other = box(30.0, 4.0, 3.0, (0.1, 10.3, -2.7), reverse_second)
    elif second == "skeg":
        other = box(2.5, 1.0, 1.0, (10.0, 1.5, -1.0), reverse_second)
    else:
        other = box(2.5, 1.0, 1.0, (-2.5, -1.0, -1.0), reverse_second)
    vertices, faces = two_shells(hull, other)
    if separate_vertices:
        vertices = vertices[faces].reshape(-1, 3)
        faces = np.arange(len(vertices)).reshape(-1, 3)
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "stl_binary", vertices, faces
    )
    assert stats.is_watertight
    assert stats.orientation == expected
    assert stats.volume == pytest.approx(volume, abs=1e-9)


# S084: two unit tetrahedra that share only the origin vertex. Shells join
# through a shared edge, not a shared vertex, so each sign is checked.
@pytest.mark.parametrize("reverse_second,expected,volume", [
    (False, "outward", 1.0 / 3.0),  # 1/6 + 1/6
    (True, "mixed", 0.0),  # 1/6 - 1/6
])
def test_orientation_shells_touching_at_vertex(
    tmp_path, tetrahedron, reverse_second, expected, volume
):
    vertices, faces = tetrahedron
    # Point reflection keeps the origin and flips the winding, so the copy's
    # faces are reversed to stay outward; its vertices 1-3 become 4-6.
    mirrored = -vertices[1:]
    second = faces[:, ::-1].copy()
    second[second > 0] += len(vertices) - 1
    if reverse_second:
        second = second[:, ::-1]
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", np.vstack((vertices, mirrored)),
        np.vstack((faces, second)),
    )
    assert stats.is_watertight
    assert stats.orientation == expected
    assert stats.volume == pytest.approx(volume, abs=1e-12)


# S084: |r0| and |c| are both about sqrt(15² + 5²). The two large sides
# contribute 4 * 300 to the sum of cross magnitudes. The volume bound is
# therefore about 64 * eps * 2 * sqrt(250) * 1200 / 6 = 8.99e-11 m³.
@pytest.mark.parametrize("height,expected", [
    (1e-9, "outward"), (1e-12, "outward"), (2e-13, "undetermined"),
])
def test_thin_box_at_origin_outward(tmp_path, height, expected):
    vertices, faces = box(30.0, 10.0, height)
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices, faces
    )
    assert stats.volume == pytest.approx(300 * height, rel=1e-12, abs=0)
    assert stats.orientation == expected


def test_coplanar_slivers_have_no_orientation(tmp_path, tetrahedron):
    # All four points are exact binary combinations of two vectors, so
    # the determinant is zero. Nearly parallel edges lose cross-product
    # precision even though the longest/shortest edge ratio is near three.
    a = np.array([100000001, 200000003, 300000007])
    b = np.array([1, 2, 4])
    vertices = np.array([0 * a, a, 2 * a + b, 3 * a + b]) / 2**28
    _, faces = tetrahedron
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices, faces
    )
    assert stats.is_watertight and not stats.has_degenerate_faces
    assert stats.orientation == "undetermined"


@pytest.mark.parametrize("side", [1e-100, 1e100])
def test_orientation_at_extreme_scales(tmp_path, tetrahedron, side):
    vertices, faces = tetrahedron
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices * side, faces
    )
    # Three right triangles and one equilateral triangle of side sqrt(2) * side.
    area = (3 + np.sqrt(3)) * side**2 / 2
    assert stats.surface_area == pytest.approx(area, rel=1e-12, abs=0)
    assert stats.volume == pytest.approx(side**3 / 6, rel=1e-12, abs=0)
    assert stats.is_watertight
    assert stats.orientation == "outward"


def test_unrepresentable_mesh_statistics_rejected(tmp_path, tetrahedron):
    vertices, faces = tetrahedron
    with np.errstate(over="ignore", invalid="ignore"), pytest.raises(ValueError, match="vertices"):
        GeometryValidator(str(tmp_path))._compute_mesh_statistics(
            "synthetic", "obj", vertices * 1e200, faces[:-1]
        )


# S084, zero volume: a closed "flat pillow" (one quad, two triangles a side)
# on tilted planes has zero true volume; the rounding sign must not decide.
# At offset 1e4 the pillow sits far from the origin; without the |c| term of
# the bound 14 of these 40 read outward or inward.
@pytest.mark.parametrize("offset", [0.0, 1e4])
@pytest.mark.parametrize("seed", range(40))
def test_zero_volume_closed_surface_undetermined(tmp_path, seed, offset):
    rng = np.random.default_rng(seed)
    square = np.array([[0, 0], [1, 0], [1, 1], [0, 1]], dtype=float)
    axes, _ = np.linalg.qr(rng.normal(size=(3, 3)))
    vertices = square @ axes[:2] * rng.uniform(1, 50) + rng.normal(scale=20, size=3)
    vertices = vertices + offset
    faces = np.array([[0, 1, 2], [0, 2, 3], [0, 3, 1], [1, 3, 2]])
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices, faces
    )
    assert stats.is_watertight
    assert stats.orientation == "undetermined"


# S084, open surface: the removed face touches no origin vertex, so the
# undetermined label comes from the closure test, not the zero-volume test.
@pytest.mark.parametrize("removed", range(4))
def test_open_surface_orientation_undetermined(tmp_path, tetrahedron, removed):
    vertices, faces = tetrahedron
    vertices = vertices + (5.0, -3.0, 2.0)
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices, np.delete(faces, removed, axis=0)
    )
    assert not stats.is_watertight
    assert stats.volume > 0  # The open sum is nonzero about the origin.
    assert stats.orientation == "undetermined"


@pytest.mark.parametrize("dtype", [np.int32, np.float32, np.longdouble])
def test_numeric_vertex_types_accepted(tmp_path, tetrahedron, dtype):
    vertices, faces = tetrahedron
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices.astype(dtype), faces.astype(np.int32)
    )
    # Only face (1, 2, 3) contributes: (1, 0, 0) . (1, 1, 1) / 6 = 1/6.
    assert stats.volume == pytest.approx(1.0 / 6.0)
    assert stats.orientation == "outward"


def _write_tug_files(directory, vertices, faces):
    """Write the three tug_30m_1 files that validate_all requests."""
    import struct
    triangles = vertices[faces]
    lines = ["solid t"]
    for tri in triangles:
        lines += ["facet normal 0 0 0", "outer loop"]
        lines += ["vertex %r %r %r" % tuple(map(float, point)) for point in tri]
        lines += ["endloop", "endfacet"]
    (directory / "tug_30m_1_0.25 Mesh_Ascii.stl").write_text("\n".join(lines))
    data = b"\0" * 80 + struct.pack("<I", len(triangles))
    for tri in triangles:
        data += struct.pack("<12fH", 0, 0, 0, *tri.reshape(-1), 0)
    (directory / "tug_30m_1_0.25 Mesh_Binary.stl").write_bytes(data)
    obj = ["v %r %r %r" % tuple(map(float, point)) for point in vertices]
    obj += ["f %d %d %d" % tuple(face + 1) for face in faces]
    (directory / "tug_30m_1_0.25 Mesh_Binary.obj").write_text("\n".join(obj))


@pytest.mark.parametrize("reverse,expected", [(False, "outward"), (True, "inward")])
def test_orientation_in_report_and_json(tmp_path, monkeypatch, reverse, expected):
    import json
    vertices, faces = box(30.0, 10.0, 6.0, reverse=reverse)
    geometry_dir = tmp_path / "geometry"
    geometry_dir.mkdir()
    _write_tug_files(geometry_dir, vertices, faces)
    # main() writes beside the script; point it at tmp_path instead.
    monkeypatch.setattr(geometry, "__file__", str(tmp_path / "a" / "b" / "x.py"))
    monkeypatch.setattr(sys, "argv", ["x", "--path", str(geometry_dir),
                                      "--no-parallel"])
    assert geometry.main() == 0
    results_dir = tmp_path / "a" / "results" / "generic_vessel" / "validation"
    (json_file,) = results_dir.glob("validation_results_*.json")
    results = json.loads(json_file.read_text())
    assert len(results) == 3
    for entry in results.values():
        assert entry["orientation"] == expected
        assert entry["volume"] == pytest.approx(1800.0)  # 30 * 10 * 6
    (report_file,) = results_dir.glob("validation_report_*.txt")
    assert report_file.read_text().count(f"Orientation: {expected}") == 3


@pytest.mark.parametrize("vertex_fault", [
    "nan", "inf", "boolean", "complex", "masked", "missing_column",
    "none", "timedelta", "datetime", "text",
])
def test_unusual_vertex_values_rejected(tmp_path, tetrahedron, vertex_fault):
    vertices, faces = tetrahedron
    if vertex_fault == "nan":
        vertices = vertices.copy()
        vertices[1, 0] = np.nan
    elif vertex_fault == "inf":
        vertices = vertices.copy()
        vertices[1, 0] = np.inf
    elif vertex_fault == "boolean":
        vertices = vertices.astype(bool)
    elif vertex_fault == "complex":
        vertices = vertices + 1j
    elif vertex_fault == "masked":
        vertices = np.ma.masked_array(vertices, mask=np.eye(4, 3, dtype=bool))
    elif vertex_fault == "none":
        vertices = vertices.astype(object)
        vertices[1, 0] = None
    elif vertex_fault == "timedelta":
        vertices = vertices.astype("timedelta64[s]")
    elif vertex_fault == "datetime":
        vertices = vertices.astype("datetime64[D]")
    elif vertex_fault == "text":
        vertices = [["0", "0", "0"], ["1,0", "0", "0"], ["0", "1", "0"],
                    ["0", "0", "1"]]
    else:
        vertices = vertices[:, :2]
    with pytest.raises((TypeError, ValueError)):
        GeometryValidator(str(tmp_path))._compute_mesh_statistics(
            "synthetic", "obj", vertices, faces
        )


@pytest.mark.parametrize("index", [True, np.True_, 1.0, None, np.timedelta64(1)])
def test_non_integer_face_indices_rejected(tmp_path, tetrahedron, index):
    vertices, faces = tetrahedron
    faces = [list(face) for face in faces]
    faces[0][1] = index
    with pytest.raises(ValueError):
        GeometryValidator(str(tmp_path))._compute_mesh_statistics(
            "synthetic", "obj", vertices, faces
        )


@pytest.mark.parametrize("defect", ["hole", "duplicate", "nonmanifold"])
def test_topology_defects_are_not_closed(tmp_path, tetrahedron, defect):
    vertices, faces = tetrahedron
    if defect == "hole":
        faces = faces[:-1]
    elif defect == "duplicate":
        faces = np.array([faces[0], faces[0][::-1]])
    else:
        # A second tetrahedron shares the base face, with a mirrored apex.
        # Distinct triangles give excessive incidence without duplicate faces.
        vertices = np.vstack((vertices, -vertices[-1]))
        faces = np.vstack((faces, [[0, 1, 4], [1, 2, 4], [2, 0, 4]]))
        edges = Counter(tuple(sorted((face[i], face[(i + 1) % 3])))
                        for face in faces for i in range(3))
        assert set(edges.values()) == {2, 3}
        assert len({tuple(sorted(face)) for face in faces}) == len(faces)
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices, faces
    )
    assert not stats.is_watertight


@pytest.mark.parametrize("bad_faces", [[], [[0, 1]], [[0, 1, 2, 3]],
                                       [[-1, 1, 2]], [[0, 1, 4]]])
def test_unsupported_connectivity_rejected(tmp_path, tetrahedron, bad_faces):
    vertices, _ = tetrahedron
    with pytest.raises(ValueError):
        GeometryValidator(str(tmp_path))._compute_mesh_statistics(
            "synthetic", "obj", vertices, np.array(bad_faces)
        )


@pytest.mark.parametrize("parallel", [False, True])
def test_geometry_discovery_clears_stale_results(tmp_path, parallel):
    validator = GeometryValidator(str(tmp_path))
    validator.results["stale"] = object()
    with pytest.raises(FileNotFoundError):
        validator.validate_all(parallel=parallel)
    assert validator.results == {}


@pytest.mark.parametrize("prior", [False, True])
@pytest.mark.parametrize("passed", [False, True])
def test_quality_state_matches_checks(workflow, monkeypatch, prior, passed):
    workflow.workflow_state["quality_checked"] = prior
    monkeypatch.setattr(workflow, "_run_quality_checks", lambda: passed)
    assert workflow._phase4_quality_assurance() is passed
    assert workflow.workflow_state["quality_checked"] is passed


def test_quality_exception_clears_stale_success(workflow, monkeypatch):
    workflow.workflow_state["quality_checked"] = True

    def fail():
        raise ValueError("synthetic invalid results")

    monkeypatch.setattr(workflow, "_run_quality_checks", fail)
    with pytest.raises(ValueError, match="synthetic invalid results"):
        workflow._phase4_quality_assurance()
    assert workflow.workflow_state["quality_checked"] is False


@pytest.mark.parametrize("method", ["_check_reciprocity", "_check_energy_conservation",
                                   "_check_asymptotes", "_generate_visualizations"])
def test_uncomputed_checks_never_pass(workflow, method, caplog):
    with caplog.at_level(logging.WARNING):
        assert getattr(workflow, method)() is False
    assert "NOT_EVALUATED" in caplog.text


@pytest.mark.parametrize("value", [np.nan, np.inf, -np.inf])
def test_nonfinite_geometry_rejected(tmp_path, tetrahedron, value):
    vertices, faces = tetrahedron
    vertices[0, 0] = value
    with pytest.raises(ValueError, match="finite"):
        GeometryValidator(str(tmp_path))._compute_mesh_statistics(
            "synthetic", "obj", vertices, faces
        )


def test_ascii_stl_partial_triangle_rejected(tmp_path):
    source = tmp_path / "synthetic.stl"
    source.write_text("vertex 1 0 0\n", encoding="utf-8")
    with pytest.raises(ValueError, match="Incomplete"):
        GeometryValidator(str(tmp_path)).validate_file(source, "stl_ascii")


def test_binary_stl_missing_attribute_rejected(tmp_path):
    import struct

    # Record sizes/encoding come from _validate_stl_binary's existing reader.
    source = tmp_path / "synthetic.stl"
    source.write_bytes(bytes(80) + struct.pack("<I", 1) + bytes(48))
    with pytest.raises(ValueError, match="Truncated"):
        GeometryValidator(str(tmp_path)).validate_file(source, "stl_binary")


@pytest.mark.parametrize("parallel", [False, True])
@pytest.mark.parametrize("fail", [False, True])
def test_geometry_results_are_transactional(tmp_path, monkeypatch, parallel, fail):
    module = sys.modules[GeometryValidator.__module__]
    validator = GeometryValidator(str(tmp_path))
    validator.results["stale"] = object()
    calls = []

    # Exercise the legacy request set without duplicating identifying filenames.
    monkeypatch.setattr(Path, "is_file", lambda path: True)

    def parse(path, kind):
        calls.append(kind)
        if fail and kind == "obj":
            raise ValueError("synthetic parse failure")
        return kind

    class Future:
        def __init__(self, function, args):
            self.function, self.args = function, args

        def result(self):
            return self.function(*self.args)

    class Pool:
        def __init__(self, **kwargs):
            pass

        def __enter__(self):
            return self

        def __exit__(self, *args):
            return False

        def submit(self, function, *args):
            return Future(function, args)

    monkeypatch.setattr(validator, "validate_file", parse)
    monkeypatch.setattr(module, "ProcessPoolExecutor", Pool)
    monkeypatch.setattr(module, "as_completed", lambda futures: iter(futures))
    if fail:
        with pytest.raises(ValueError, match="synthetic parse failure"):
            validator.validate_all(parallel=parallel)
        assert validator.results == {}
        assert calls == ["stl_ascii", "stl_binary", "obj"]
    else:
        results = validator.validate_all(parallel=parallel)
        assert set(results.values()) == {"stl_ascii", "stl_binary", "obj"}
        assert "stale" not in results


@pytest.mark.parametrize("parallel", [False, True])
def test_partial_geometry_request_refused_before_parsing(tmp_path, monkeypatch, parallel):
    validator = GeometryValidator(str(tmp_path))
    monkeypatch.setattr(Path, "is_file", lambda path: path.suffix == ".obj")
    monkeypatch.setattr(validator, "validate_file",
                        lambda *args: pytest.fail("partial request was parsed"))
    with pytest.raises(FileNotFoundError, match="Missing requested geometry"):
        validator.validate_all(parallel=parallel)
    assert validator.results == {}


def test_collinear_face_rejects_closed_connectivity(tmp_path, tetrahedron):
    vertices, faces = tetrahedron
    # Synthetic midpoint of the fixture's basis vectors; no physical tolerance.
    vertices[-1] = vertices[1:3].mean(axis=0)
    edges = Counter(tuple(sorted((face[i], face[(i + 1) % 3])))
                    for face in faces for i in range(3))
    assert set(edges.values()) == {2}
    assert len(np.unique(vertices, axis=0)) == len(vertices)
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices, faces
    )
    assert stats.min_panel_area == 0
    assert not stats.is_watertight


@pytest.mark.parametrize("separate_vertices", [False, True])
def test_column_inverse_indices_preserve_topology(
    tmp_path, tetrahedron, monkeypatch, separate_vertices
):
    vertices, faces = tetrahedron
    if separate_vertices:
        vertices = vertices[faces].reshape(-1, 3)
        faces = np.arange(len(vertices)).reshape(-1, 3)
    original_unique = np.unique

    def column_inverse(*args, **kwargs):
        result = original_unique(*args, **kwargs)
        if kwargs.get("return_inverse"):
            coordinates, inverse = result
            return coordinates, inverse.reshape(-1, 1)
        return result

    # Reproduce the inverse-index shape returned by NumPy 2.0.0.
    monkeypatch.setattr(np, "unique", column_inverse)
    stats = GeometryValidator(str(tmp_path))._compute_mesh_statistics(
        "synthetic", "obj", vertices, faces
    )
    assert stats.is_watertight
    assert stats.num_edges == 6


@pytest.mark.parametrize("parse_failure", [False, True])
def test_pool_construction_failure_retries_sequentially(
    tmp_path, monkeypatch, parse_failure
):
    module = sys.modules[GeometryValidator.__module__]
    validator = GeometryValidator(str(tmp_path))
    validator.results["stale"] = object()
    monkeypatch.setattr(Path, "is_file", lambda path: True)

    def unavailable_pool(**kwargs):
        raise OSError("synthetic pool construction failure")

    def parse(path, kind):
        if parse_failure and kind == "obj":
            raise OSError("synthetic parser failure")
        return kind

    monkeypatch.setattr(module, "ProcessPoolExecutor", unavailable_pool)
    monkeypatch.setattr(validator, "validate_file", parse)
    if parse_failure:
        with pytest.raises(OSError, match="synthetic parser failure"):
            validator.validate_all()
        assert validator.results == {}
    else:
        results = validator.validate_all()
        assert set(results.values()) == {"stl_ascii", "stl_binary", "obj"}
        assert "stale" not in results


@pytest.mark.parametrize("failed_submission", [1, 2, 3])
@pytest.mark.parametrize("parse_failure", [False, True])
def test_pool_submission_failure_retries_sequentially(
    tmp_path, monkeypatch, failed_submission, parse_failure
):
    module = sys.modules[GeometryValidator.__module__]
    validator = GeometryValidator(str(tmp_path))
    validator.results["stale"] = object()
    monkeypatch.setattr(Path, "is_file", lambda path: True)
    parsed = []

    def parse(path, kind):
        parsed.append(kind)
        if parse_failure and kind == "obj":
            raise OSError("synthetic parser failure")
        return kind

    class Pool:
        def __init__(self, **kwargs):
            self.submissions = 0

        def __enter__(self):
            return self

        def __exit__(self, *args):
            return False

        def submit(self, *args):
            self.submissions += 1
            if self.submissions == failed_submission:
                raise OSError("synthetic pool startup failure")
            return object()

    monkeypatch.setattr(module, "ProcessPoolExecutor", Pool)
    monkeypatch.setattr(validator, "validate_file", parse)
    if parse_failure:
        with pytest.raises(OSError, match="synthetic parser failure"):
            validator.validate_all()
        assert validator.results == {}
    else:
        results = validator.validate_all()
        assert set(results.values()) == {"stl_ascii", "stl_binary", "obj"}
        assert "stale" not in results
    assert parsed == ["stl_ascii", "stl_binary", "obj"]


def test_started_pool_worker_errors_remain_fatal(tmp_path, monkeypatch):
    module = sys.modules[GeometryValidator.__module__]
    validator = GeometryValidator(str(tmp_path))
    validator.results["stale"] = object()
    monkeypatch.setattr(Path, "is_file", lambda path: True)
    monkeypatch.setattr(validator, "validate_file",
                        lambda *args: pytest.fail("unexpected sequential retry"))

    class Future:
        def result(self):
            raise OSError("synthetic worker failure")

    class Pool:
        def __init__(self, **kwargs):
            pass

        def __enter__(self):
            return self

        def __exit__(self, *args):
            return False

        def submit(self, *args):
            return Future()

    monkeypatch.setattr(module, "ProcessPoolExecutor", Pool)
    monkeypatch.setattr(module, "as_completed", lambda futures: iter(futures))
    with pytest.raises(OSError, match="synthetic .* failure"):
        validator.validate_all()
    assert validator.results == {}


@pytest.mark.parametrize("start_method", multiprocessing.get_all_start_methods())
@pytest.mark.parametrize("failed_start", [0, 2, 3])
def test_real_pool_startup_cleanup(
    tmp_path, requested_geometry, start_method, failed_start
):
    """Real worker starts must finish or be joined before sequential fallback.

    The probe owns and cleans its workers even when the regression fails, and
    runs separately so fork and spawn do not inherit the pytest process state.
    Zero selects normal parallel completion; other cases fail a later start.
    """
    for name in requested_geometry:
        (tmp_path / name).touch()
    probe = Path(__file__).with_name("pool_startup_probe.py")
    result = subprocess.run(
        [sys.executable, str(probe), geometry.__file__, str(tmp_path),
         start_method, str(failed_start)],
        capture_output=True, text=True, timeout=30,
    )
    assert result.returncode == 0, result.stdout + result.stderr


@pytest.mark.parametrize("setting", [
    "omitted", None, "", "   ", "missing-dir", "a-file", "${GEOMETRY_PATH}",
    True, np.bool_(True), 0, np.int32(3), 1.5, float("nan"), 1j, ["geometry"],
])
def test_g0_geometry_setting_refused_before_subprocess(workflow, monkeypatch, tmp_path, setting):
    """G0-GEOMETRY (S011, S012): an absent, malformed or nonexistent geometry
    directory setting fails phase-1 validation instead of bypassing it."""
    (tmp_path / "a-file").write_text("not a directory\n", encoding="utf-8")
    vessel = {}
    if setting in ("missing-dir", "a-file"):
        vessel["geometry_path"] = str(tmp_path / setting)
    elif not (isinstance(setting, str) and setting == "omitted"):
        vessel["geometry_path"] = setting
    workflow.config = {"analysis": {"vessel": vessel}}

    def unexpected_run(*args, **kwargs):
        pytest.fail("refused geometry setting reached the validation subprocess")

    monkeypatch.setattr(orchestrator.subprocess, "run", unexpected_run)
    assert workflow._validate_geometry_files() is False


@pytest.mark.parametrize("relative", [False, True])
def test_g0_geometry_existing_directory_reaches_validation(
    workflow, monkeypatch, tmp_path, relative
):
    """An existing directory, absolute or repository-relative, is still validated."""
    geometry_dir = tmp_path / "geometry"
    geometry_dir.mkdir()
    monkeypatch.setattr(workflow, "_find_repo_root", lambda: tmp_path)
    setting = "geometry" if relative else str(geometry_dir)
    workflow.config = {"analysis": {"vessel": {"geometry_path": setting}}}
    calls = []

    def fake_run(command, **kwargs):
        calls.append(command)
        return subprocess.CompletedProcess(command, 0, "", "")

    monkeypatch.setattr(orchestrator.subprocess, "run", fake_run)
    assert workflow._validate_geometry_files() is True
    assert calls[0][calls[0].index("--path") + 1] == str(geometry_dir)


@pytest.mark.parametrize("prior", [False, True])
def test_g5_dry_run_does_not_record_solver_execution(workflow, monkeypatch, prior):
    """G5-STATE (S006): a dry run skips the solver, so phase 2 passes without
    recording `orcawave_executed`, and clears a stale True from a prior run."""
    workflow.dry_run = True
    workflow.workflow_state["orcawave_executed"] = prior

    def unexpected_run(*args, **kwargs):
        pytest.fail("dry run reached the solver subprocess")

    monkeypatch.setattr(orchestrator.subprocess, "run", unexpected_run)
    assert workflow._phase2_orcawave_execution() is True
    assert workflow.workflow_state["orcawave_executed"] is False
    assert workflow.failure_kind is None


def test_g5_failed_run_clears_stale_solver_execution(workflow, monkeypatch, tmp_path):
    """G5-STATE (S006): a failed solver run after a successful one leaves
    `orcawave_executed` False instead of keeping the earlier True."""
    workflow.dry_run = False
    workflow.scripts_dir = tmp_path
    (tmp_path / "run_diffraction_analysis.bat").write_text("", encoding="utf-8")
    workflow.workflow_state["orcawave_executed"] = True
    monkeypatch.setattr(
        orchestrator.subprocess, "run",
        lambda args, **kwargs: subprocess.CompletedProcess(args, 1, "", "solver error"),
    )
    assert workflow._phase2_orcawave_execution() is False
    assert workflow.workflow_state["orcawave_executed"] is False
    assert workflow.failure_kind == "solver_error"


def test_caller_config_survives_batch_cwd(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    Path("case.yml").write_text("WaterDepth: 50\n", encoding="utf-8")
    run = orchestrator.OrcaWaveOrchestrator(config_path="case.yml")
    scripts = tmp_path / "distribution"
    scripts.mkdir()
    (scripts / "case.yml").write_text("WaterDepth: 100\n", encoding="utf-8")
    (scripts / "run_diffraction_analysis.bat").touch()
    run.scripts_dir = scripts
    depths = []

    def batch(command, cwd, **kwargs):
        depths.append(orchestrator.yaml.safe_load((Path(cwd) / command[1]).read_bytes())["WaterDepth"])
        return subprocess.CompletedProcess(command, 0, "", "")

    monkeypatch.setattr(orchestrator.subprocess, "run", batch)
    assert run._phase2_orcawave_execution()
    assert depths == [50]


@pytest.mark.parametrize("standalone", [True, False])
def test_package_only_requested_vessel(workflow, standalone):
    if standalone:
        workflow.results_dir = workflow.results_dir.parent
        (workflow.results_dir / "orcaflex").mkdir()
    vessel = workflow.results_dir / "orcaflex" / "synthetic_vessel_type.yml"
    (workflow.results_dir / "barge.yml").touch()
    assert not workflow._phase5_packaging()
    vessel.write_text("VesselType: {Name: synthetic}", encoding="utf-8")
    assert workflow._phase5_packaging()
    assert [p.name for p in workflow.results_dir.glob("*_package_*/*.yml")] == [vessel.name]


def test_standalone_processing_packages_converter_output(workflow, csv_case):
    _, csv = csv_case
    workflow.results_dir = csv.parent
    workflow.vessel_name = "tug"
    stale = workflow.results_dir / "tug" / "orcaflex"
    stale.mkdir(parents=True)
    (stale / "tug_vessel_type.yml").write_text("VesselType: {Name: barge, Mass: 1234}")
    assert workflow._phase3_results_processing()
    assert workflow._phase5_packaging()
    package, = workflow.results_dir.glob("tug_package_*")
    for name in ("tug_vessel_type.yml", "compact_tug_vessel_type.yml"):
        assert (package / name).read_bytes() == (workflow.results_dir / "orcaflex" / name).read_bytes()


@pytest.mark.parametrize("compact", [False, True])
def test_reject_wrong_vessel_identity_before_copy(workflow, compact):
    root = workflow.results_dir / "orcaflex"
    (root / "synthetic_vessel_type.yml").write_text(
        "VesselType: {Name: synthetic}" if compact else "VesselType: {Name: barge}")
    if compact:
        (root / "compact_synthetic_vessel_type.yml").write_text("General: {Name: barge}")
    assert not workflow._phase5_packaging()
    assert not list(workflow.results_dir.glob("*_package_*"))


@pytest.fixture
def csv_case(tmp_path):
    csv = tmp_path / "csv_outputs"
    csv.mkdir()
    for name, values in {
        "frequencies": "frequency\n0.5\n1\n", "directions": "direction\n30\n",
        "added_mass_11": "frequency,value\n1,90\n0.5,30\n",
        "excitation_force_1": "real,imag\n0,1\n0,1\n",
        **{f"excitation_force_{i}": f"real,imag\n{3*i},{4*i}\n0,0\n" for i in (4, 5, 6)}
    }.items():
        (csv / f"{name}.csv").write_text(values, encoding="utf-8")
    return OrcaFlexConverter(tmp_path, tmp_path / "out"), csv


def test_load_conventions(csv_case):
    # Orcina OrcaWave help, Results, RAO conventions. +i leads by a quarter cycle.
    converter, _ = csv_case
    vessel = converter.convert_to_orcaflex(converter.load_orcawave_results())["VesselType"]
    data = vessel["FrequencyDependentData"]
    assert data["Directions"] == [210]
    assert data["LoadRAOs"][0]["LoadRAO"]["Surge"]["Phase"] == -90


def test_complex_moments(csv_case):
    converter, _ = csv_case
    vessel = converter.convert_to_orcaflex(converter.load_orcawave_results())["VesselType"]
    loads = vessel["FrequencyDependentData"]["LoadRAOs"][0]["LoadRAO"]
    assert [loads[d]["Amplitude"] for d in ("Roll", "Pitch", "Yaw")] == [20, 25, 30]


def test_blank_workbook_has_no_coefficients(tmp_path):
    import openpyxl
    openpyxl.Workbook().save(tmp_path / "blank.xlsx")
    with pytest.raises(ValueError):
        OrcaFlexConverter(tmp_path, tmp_path / "out").load_orcawave_results()


def test_csv_frequency_alignment(csv_case):
    converter, _ = csv_case
    assert converter.load_orcawave_results().added_mass[:, 0, 0].tolist() == [30, 90]


@pytest.mark.parametrize("name,values", [
    ("added_mass_11", "value\n17\n"), ("added_mass_11", "frequency,value\n1,2\n1,3\n"),
    ("added_mass_11", "value\nNaN\n2\n"), ("damping_33", "value\nTrue\nFalse\n"),
    ("frequencies", "frequency\nNaN\n1\n"),
])
def test_invalid_csv_component(csv_case, name, values):
    converter, csv = csv_case
    (csv / f"{name}.csv").write_text(values, encoding="utf-8")
    with pytest.raises(ValueError):
        converter.load_orcawave_results()


def test_empty_grid_preserves_exports(csv_case, monkeypatch):
    converter, csv = csv_case
    (csv / "directions.csv").write_text("direction\n", encoding="utf-8")
    for path in csv.glob("excitation*"):
        path.unlink()
    targets = [converter.output_dir / (prefix + "tug_30m_1_vessel_type.yml")
               for prefix in ("", "compact_")]
    for path in targets:
        path.write_bytes(b"previous")
    monkeypatch.setattr(sys, "argv", ["convert", "-i", str(csv.parent), "-o", str(converter.output_dir)])
    assert sys.modules["pack_converter"].main() == 1
    assert all(path.read_bytes() == b"previous" for path in targets)


@pytest.mark.parametrize("top,area", [(0, 40), (-0.05, 0), (0.5, 40)])
def test_disjoint_waterplanes(tmp_path, top, area):
    meshes = two_shells(*(box(10, 2, 1, (0, y, top - 1)) for y in (0, 6)))
    stats = GeometryValidator(tmp_path)._compute_mesh_statistics("pair", "obj", *meshes)
    assert stats.waterline_area == pytest.approx(area)


def test_inconsistent_tetrahedron_cannot_win(tmp_path, tetrahedron):
    validator = GeometryValidator(tmp_path)
    vertices, faces = tetrahedron
    good = validator._compute_mesh_statistics("good.obj", "obj", vertices, faces)
    bad = validator._compute_mesh_statistics("Binary.stl", "stl_binary", vertices,
                                             np.vstack((faces[:-1], faces[-1][::-1])))
    validator.results = {s.filename: s for s in (bad, good)}
    assert validator._recommend_format() == good.filename
    assert bad.volume is None and validator._assess_quality(bad) == 0
    assert good.volume == pytest.approx(1 / 6)


def test_inner_waterplane_excluded(tmp_path):
    outer = box(10, 6, 2, (0, 0, -1))
    hole = box(4, 3, 2, (1, 1, -1), reverse=True)
    stats = GeometryValidator(tmp_path)._compute_mesh_statistics("ring", "obj", *two_shells(outer, hole))
    assert stats.waterline_area == pytest.approx(60 - 12)


def test_hdf5_load_export(tmp_path, monkeypatch):
    import h5py
    import yaml

    with h5py.File(tmp_path / "synthetic.h5", "w") as source:
        source.attrs["displacement"] = np.int32(1234)
        source["frequencies"] = [0.5]
        source["directions"] = [30]
        for family in ("added_mass", "damping"):
            source[family] = np.zeros((1, 6, 6))
        for family in ("force", "moment"):
            source[f"excitation_{family}_real"] = np.zeros((1, 1, 3))
            source[f"excitation_{family}_imag"] = np.ones((1, 1, 3))
    monkeypatch.setattr(sys, "argv", ["convert", "-i", str(tmp_path), "-o", str(tmp_path),
                                      "--vessel-name", "tug"])
    assert sys.modules["pack_converter"].main() == 1
    assert not list(tmp_path.glob("*.yml"))
    (tmp_path / "barge.h5").touch()
    sys.argv[-1] = "synthetic"
    assert sys.modules["pack_converter"].main() == 0
    vessel = yaml.safe_load((tmp_path / "synthetic_vessel_type.yml").read_bytes())["VesselType"]
    assert vessel["Name"] == "synthetic" and vessel["Mass"] == 1234
    data = vessel["FrequencyDependentData"]
    assert data["Directions"] == [210]
    assert data["LoadRAOs"][0]["LoadRAO"]["Surge"]["Phase"] == -90
    converter = OrcaFlexConverter(tmp_path, tmp_path / "out")
    for bad in (np.nan, np.bool_(True), 1j, "bad"):
        with h5py.File(tmp_path / "synthetic.h5", "a") as source:
            source.attrs["displacement"] = bad
        with pytest.raises((ValueError, TypeError), match="displacement"):
            converter._load_from_hdf5(tmp_path / "synthetic.h5")


def test_radiation_workbook_carries_no_wave_excitation(tmp_path, monkeypatch):
    import pandas as pd

    with pd.ExcelWriter(tmp_path / "barge_hydrodynamics.xlsx", engine="openpyxl") as writer:
        pd.DataFrame({"Frequency": [0.5]}).to_excel(writer, sheet_name="Frequencies", index=False)
        pd.DataFrame({"Direction": [30]}).to_excel(writer, sheet_name="Directions", index=False)
        props = {"Displacement": 1640, "Waterplane Area": 400, "GM": 1.75,
                 "COG X": 0, "COG Y": 0, "COG Z": 1, "COB X": 0, "COB Y": 0, "COB Z": -2}
        pd.DataFrame({"Value": props}).to_excel(writer, sheet_name="Vessel_Properties")
        for sheet, prefix in (("Added_Mass", "A"), ("Damping", "B")):
            values = {f"{prefix}{i}{j}": [i if i == j else 0]
                      for i in range(1, 7) for j in range(i, 7)}
            pd.DataFrame(values).to_excel(writer, sheet_name=sheet, index=False)

    converter = OrcaFlexConverter(tmp_path, tmp_path / "out")
    vessel = converter.convert_to_orcaflex(converter.load_orcawave_results())["VesselType"]
    monkeypatch.setattr(sys, "argv", ["convert", "-i", str(tmp_path), "-o", str(converter.output_dir),
                                      "--vessel-name", "tug"])
    assert sys.modules["pack_converter"].main() == 1
    assert not list(converter.output_dir.glob("*.yml"))
    assert vessel["Name"] == "barge"
    assert vessel["Mass"] == 1640
    assert vessel["IncludeWaveLoad"] == "No"
    assert vessel["FrequencyDependentData"]["LoadRAOs"] == []
    assert vessel["FrequencyDependentData"]["AddedMassAndDamping"][0]["AddedMass"]["HeaveHeave"] == 3

def final_report(workflow, capsys):
    """Write the final report and return its text from the results file."""
    workflow._generate_final_report()
    capsys.readouterr()
    report, = workflow.results_dir.glob("final_report_*.txt")
    return report.read_text()


@pytest.mark.parametrize("start_time", [None, float("nan"), float("inf"), True,
                                        "1700000000", datetime(2026, 1, 1)])
def test_final_report_duration_not_recorded_without_start_time(
    workflow, capsys, start_time
):
    """S021: an absent or unusable start time is not reported as zero minutes."""
    workflow.start_time = start_time
    text = final_report(workflow, capsys)
    assert "Duration: not recorded" in text
    assert "0.0 minutes" not in text


@pytest.mark.parametrize("start_offset", [0, np.int64(0), np.float32(0)])
def test_final_report_duration_from_recorded_start(workflow, capsys, monkeypatch, start_offset):
    monkeypatch.setattr(orchestrator.time, "time", lambda: 1000.0 + 90.0)
    workflow.start_time = 1000 + start_offset
    assert "Duration: 1.5 minutes" in final_report(workflow, capsys)


@pytest.mark.parametrize("grid,count", [
    ({"start": 0, "end": 180, "increment": 15}, 13),
    ({"start": 0, "end": 90, "increment": 30}, 4),
    ({"start": 0, "end": 1.5, "increment": 0.1}, 16),
    ({"start": 0, "end": 0.3, "increment": 0.1}, 4),
    ({"start": -90, "end": 90, "increment": 45}, 5),
    ({"start": 30, "end": 30, "increment": 15}, 1),
    ({"start": np.int32(0), "end": np.int32(60), "increment": np.int32(20)}, 4),
])
def test_final_report_heading_count_from_configured_grid(workflow, capsys, grid, count):
    """S022: the heading count is read from the configured grid, ends inclusive."""
    workflow.config = {"wave_directions": grid}
    assert f"Directions: {count} points" in final_report(workflow, capsys)


@pytest.mark.parametrize("wave_directions", [
    None, {}, [0, 15, 30], "0:180:15",
    {"start": 0, "end": 180},
    {"start": 0, "increment": 15},
    {"end": 180, "increment": 15},
    {"start": 0, "end": 180, "increment": 0},
    {"start": 0, "end": 180, "increment": -15},
    {"start": 180, "end": 0, "increment": 15},
    {"start": 0, "end": 100, "increment": 15},
    {"start": 0, "end": 180, "increment": float("nan")},
    {"start": float("-inf"), "end": 180, "increment": 15},
    {"start": 0, "end": 180, "increment": 1e-320},
    {"start": 0, "end": 180, "increment": True},
    {"start": np.bool_(False), "end": 180, "increment": 15},
    {"start": 0, "end": "180", "increment": 15},
    {"start": 0, "end": 180, "increment": None},
    {"start": 0, "end": 180 + 0j, "increment": 15},
    {"start": 0, "end": timedelta(180), "increment": 15},
    {"start": datetime(2026, 1, 1), "end": 180, "increment": 15},
    {"start": 0, "end": np.ma.masked, "increment": 15},
])
def test_final_report_heading_count_refuses_unusable_grid(workflow, capsys, wave_directions):
    """S022: without a usable configured grid no heading count is reported."""
    workflow.config = {} if wave_directions is None else {"wave_directions": wave_directions}
    text = final_report(workflow, capsys)
    assert "Directions: not established" in text
    assert "13 points" not in text


def test_standalone_vessel_template(tmp_path, csv_case):
    _, csv = csv_case
    run = orchestrator.OrcaWaveOrchestrator(vessel_name="tug")
    run.results_dir = csv.parent
    output = run.results_dir / "orcaflex"
    output.mkdir(exist_ok=True)
    (output / "${VESSEL_NAME}_vessel_type.yml").write_text("VesselType: {Name: '${VESSEL_NAME}'}")
    assert not run._phase5_packaging()
    assert run._phase3_results_processing()
    assert run._phase5_packaging()
    package, = run.results_dir.glob("tug_package_*")
    assert (package / "tug_vessel_type.yml").is_file()
    assert "${VESSEL_NAME}" not in (package / "README.md").read_text()


def test_standalone_conflicting_hdf5(workflow, monkeypatch):
    import h5py

    root = workflow.results_dir
    with h5py.File(root / "synthetic.h5", "w") as source:
        source.attrs["vessel_name"] = "barge"
        source.attrs["displacement"] = 1234
        source["frequencies"] = [0.5]
        source["directions"] = [30]
        for key in ("added_mass", "damping"):
            source[key] = np.zeros((1, 6, 6))
        for kind in ("force", "moment"):
            for part in ("real", "imag"):
                source[f"excitation_{kind}_{part}"] = np.ones((1, 1, 3))
    output = root / "orcaflex"
    monkeypatch.setattr(sys, "argv", ["convert", "-i", str(root), "-o", str(output),
                                      "--vessel-name", "synthetic"])
    assert sys.modules["pack_converter"].main() == 1
    assert not list(output.glob("*.yml"))
    (output / "synthetic_vessel_type.yml").write_text("VesselType: {Name: synthetic}")
    assert not workflow._phase5_packaging()
    assert not list(root.glob("*_package_*"))


def test_shared_conversion_directory(workflow, csv_case, monkeypatch):
    converter, csv = csv_case
    workflow.results_dir = csv.parent
    output = csv.parent / "orcaflex"
    data = converter.load_orcawave_results()
    monkeypatch.setattr(OrcaFlexConverter, "load_orcawave_results", lambda self: data)
    for name, tonnes in (("tug", 200), ("barge", 1234)):
        data.name, data.displacement = name, tonnes
        monkeypatch.setattr(sys, "argv", ["convert", "--input", str(csv.parent),
                                         "--output", str(output), "--vessel-name", name])
        assert sys.modules["pack_converter"].main() == 0
    workflow.vessel_name = "tug"
    assert workflow._phase5_packaging()
    package, = csv.parent.glob("tug_package_*")
    report = (package / "conversion_report.txt").read_text()
    assert "Vessel Name: tug" in report and "Displacement: 200.0 tonnes" in report
    assert "barge" not in report


@pytest.mark.parametrize("source", ["barge.h5", "barge_hydrodynamics.xlsx"])
def test_packaging_rejects_stale_yaml_for_another_source(workflow, source):
    root = workflow.results_dir
    (root / source).touch()
    (root / "orcaflex" / "synthetic_vessel_type.yml").write_text("VesselType: {Name: synthetic}")
    assert not workflow._phase5_packaging()
    assert not list(root.glob("*_package_*"))
