"""Synthetic Blender commands, with no external processes or CAD dependencies."""
import ast
from pathlib import Path
from unittest.mock import Mock

import pytest

from digitalmodel.blender_automation import (
    BatchProcessor, BlenderWrapper, CADImporter, MeshExporter, SceneManager,
)
from digitalmodel.blender_automation.examples import basic_usage as basic
from digitalmodel.blender_automation.examples import marine_engineering_integration as marine
from digitalmodel.blender_automation.utils import create_output_path


@pytest.fixture
def wrapper(monkeypatch):
    monkeypatch.setattr(BlenderWrapper, "_verify_installation", lambda self: None)
    wrapper = BlenderWrapper()
    wrapper.run_script = Mock(return_value={"success": True})
    return wrapper


def _options(script, operator):
    for node in ast.walk(ast.parse(script)):
        if isinstance(node, ast.Call) and ast.unparse(node.func).endswith(operator):
            return {kw.arg: ast.literal_eval(kw.value) for kw in node.keywords}
    pytest.fail(f"No {operator} in script")


def test_import_mm_as_metres(wrapper, tmp_path):
    obj = tmp_path / "beam.obj"
    obj.write_text("v 1000 0 0\n")
    importer = CADImporter(wrapper)
    importer.import_file(obj, scale=.001, cleanup=False)
    options = _options(wrapper.run_script.call_args.args[0], "obj_import")
    assert 1000 * options["global_scale"] == 1
    for bad in (True, 0, -1, float("nan")):
        with pytest.raises((ValueError, TypeError)):
            importer.import_file(obj, scale=bad)


def test_merge_saves_after_linking(wrapper, tmp_path):
    inputs = [tmp_path / f"{i}.obj" for i in range(2)]
    for file in inputs:
        file.touch()
    dest = tmp_path / "assembly.blend"
    result = CADImporter(wrapper).batch_import(inputs, dest)
    assert result["successful"] == 2
    script = wrapper.run_script.call_args.args[0]
    assert script.index("objects.link") < script.index("save_as_mainfile")
    assert _options(script, "save_as_mainfile")["filepath"] == str(dest)


def test_failed_first_import_never_saves_over_existing_assembly(wrapper, tmp_path):
    prior = tmp_path / "prior.blend"
    prior.write_bytes(b"BLENDER-prior")
    ok = tmp_path / "ok.obj"
    ok.touch()
    result = CADImporter(wrapper).batch_import([tmp_path / "missing.obj", ok], prior)
    assert (result["successful"], result["failed"]) == (0, 2)
    scripts = [c.args[0] for c in wrapper.run_script.call_args_list]
    assert not any("save_as_mainfile" in s or "libraries.load" in s for s in scripts)
    assert all(c.kwargs.get("blend_file") != prior for c in wrapper.run_script.call_args_list)
    assert prior.read_bytes() == b"BLENDER-prior"


def test_duplicate_exports_refused_before_write(wrapper, tmp_path):
    with pytest.raises(ValueError):
        MeshExporter(wrapper).batch_export([Path("a/x.blend"), Path("b/x.blend")], tmp_path, "fbx")
    wrapper.run_script.assert_not_called()


def test_python_error_sets_exit_code(monkeypatch):
    run = Mock(return_value=Mock(stdout="Blender", returncode=0))
    monkeypatch.setattr("subprocess.run", run)
    BlenderWrapper().run_script("raise ValueError('invalid mesh')")
    args = run.call_args.args[0]
    i = args.index("--python-exit-code")
    assert args[i+1:i+3] == ["1", "--python-expr"]


def test_windows_paths_round_trip(wrapper):
    path = Path(r"C:\Units\sample\beam's.obj")
    wrapper.import_file(path, "obj", path.with_suffix(".blend"))
    script = wrapper.run_script.call_args.args[0]
    assert _options(script, "obj_import")["filepath"] == str(path)
    assert _options(script, "save_as_mainfile")["filepath"] == str(path.with_suffix(".blend"))
    wrapper.export_file("input.blend", path, "obj")
    assert _options(wrapper.run_script.call_args.args[0], "obj_export")["filepath"] == str(path)
    SceneManager(wrapper).render_image("input.blend", path.with_suffix(".png"))
    assert str(path.with_suffix(".png")) in _literals(wrapper.run_script.call_args.args[0])


def _literals(script):
    return [node.value for node in ast.walk(ast.parse(script)) if isinstance(node, ast.Constant)]


@pytest.mark.parametrize("fmt,operator,expected", [
    ("obj", "obj_export", {"forward_axis": "NEGATIVE_Z", "export_selected_objects": True,
                           "apply_modifiers": False}),
    ("stl", "stl_export", {"ascii_format": False, "export_selected_objects": True,
                           "apply_modifiers": False}),
    ("gltf", "gltf", {"export_draco_mesh_compression_enable": False,
                      "use_selection": True, "export_apply": False}),
])
def test_operator_arguments(wrapper, fmt, operator, expected):
    MeshExporter(wrapper).export_file("x.blend", "x." + fmt, selection_only=True, apply_modifiers=False)
    opts = _options(wrapper.run_script.call_args.args[0], operator)
    assert expected.items() <= opts.items()
    assert not {"binary", "ascii", "export_draco"}.intersection(opts)


def test_output_stays_below_root(tmp_path):
    source = tmp_path / "models/hull.obj"
    out = tmp_path / "out"
    result = create_output_path(source, out, "obj", True)
    assert result.resolve().is_relative_to(out)
    assert create_output_path(source, out, "obj", True, input_root=tmp_path) == out / "models/hull.obj"
    with pytest.raises(ValueError):
        create_output_path(Path("../hull.obj"), out, "obj", True)


@pytest.mark.parametrize("render", [True, False])
def test_batch_collision_preflight(wrapper, tmp_path, render):
    paths = [tmp_path / folder / "hull.obj" for folder in ("a", "b")]
    for path in paths:
        path.parent.mkdir()
        path.touch()
    batch = BatchProcessor(wrapper)
    with pytest.raises(ValueError):
        if render:
            batch.render_directory([p.with_suffix(".blend") for p in paths], tmp_path)
        else:
            batch.convert_directory(tmp_path, tmp_path / "out", "obj", "stl", recursive=True)
    wrapper.run_script.assert_not_called()


def test_example_preserves_inputs(wrapper, tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    model = Path("examples/input/model_0.obj")
    model.parent.mkdir(parents=True)
    model.write_text("v 9 0 0", encoding="utf-8")
    monkeypatch.setattr(basic, "BatchProcessor", lambda **kw: BatchProcessor(wrapper))
    basic.example_batch_conversion()
    assert model.read_text(encoding="utf-8") == "v 9 0 0"


def test_mooring_imports_one_assembly(wrapper, tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    components = [Path("mooring_models") / (name + ".obj") for name in ("anchor", "chain_link", "buoy")]
    components[0].parent.mkdir()
    for path in components:
        path.touch()
    importer = Mock()
    importer.import_file.return_value = {"success": True}
    importer.batch_import.return_value = {"successful": 3, "failed": 0}
    monkeypatch.setattr(marine, "CADImporter", lambda: importer)
    monkeypatch.setattr(marine, "SceneManager", lambda: SceneManager(wrapper))
    marine.example_mooring_system_visualization()
    assert importer.batch_import.call_args.args[0] == components


@pytest.mark.parametrize("parallel", [True, False])
def test_explicit_failure_counts(wrapper, tmp_path, parallel):
    wrapper.run_script.return_value = {"success": False, "error": "no render"}
    batch = BatchProcessor(wrapper)
    result = batch.render_directory([Path("hull.blend")], tmp_path, parallel=parallel)
    assert (result["successful"], result["failed"]) == (0, 1)
    stopped = batch.process_files([1, 2], lambda _: {"success": False},
                                  parallel=parallel, continue_on_error=False)
    assert len(stopped["results"]) == 1


@pytest.mark.parametrize("example", [basic.example_scene_creation, basic.example_batch_conversion,
                                     marine.example_subsea_equipment_catalog,
                                     marine.example_mooring_system_visualization])
def test_unavailable_blender_cannot_complete(wrapper, tmp_path, monkeypatch, example):
    monkeypatch.chdir(tmp_path)
    for path in (Path("marine_models/subsea_equipment/pump.obj"), Path("mooring_models/anchor.obj")):
        path.parent.mkdir(parents=True)
        path.touch()
    with pytest.raises(RuntimeError):
        example()


def test_batch_paths_round_trip(wrapper, tmp_path):
    batch = BatchProcessor(wrapper)
    path = Path(r"models\new.blend")
    batch.apply_operation_to_directory([path], "import bpy")
    assert _options(wrapper.run_script.call_args.args[0], "save_as_mainfile")["filepath"] == str(path)
    out = tmp_path / r"out\tank"
    batch.render_directory([Path("hull.blend")], out)
    assert str(out / "hull.png") in _literals(wrapper.run_script.call_args.args[0])


def test_render_percentage(wrapper, tmp_path):
    BatchProcessor(wrapper).render_directory([Path("x.blend")], tmp_path)
    assert "scene.render.resolution_percentage = 100" in wrapper.run_script.call_args.args[0]
