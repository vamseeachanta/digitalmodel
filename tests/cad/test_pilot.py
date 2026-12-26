# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic DXF batch exports; no external drawings or geometry kernels."""

import builtins
import hashlib
import json
import os
import subprocess
import sys
import xml.etree.ElementTree as ET
from pathlib import Path

import ezdxf
import numpy as np
import pytest

from digitalmodel.cad.pilot import run_dxf_pilot


def drawing(directory, name="drawing.dxf", *, units=4, kind="line"):
    """Hand: a 1000 by 2000 mm outline spans 1 by 2 m after conversion."""
    directory.mkdir(parents=True, exist_ok=True)
    path = directory / name
    doc = ezdxf.new()
    doc.units = units
    model = doc.modelspace()
    if kind == "line":
        model.add_line((0, 0), (1000, 2000))
    elif kind == "polyline":
        model.add_lwpolyline([(0, 0), (1000, 0), (1000, 2000)], close=True)
    elif kind == "point":
        model.add_point((1000, 2000))
    elif kind == "face":
        model.add_3dface([(0, 0, 0), (1000, 0, 0), (0, 2000, 0)])
    else:
        model.add_circle((0, 0), 1000)
    doc.saveas(path)
    return path


def test_normalized_json_svg_and_check_log(tmp_path):
    path = drawing(tmp_path / "inputs", name="drawing.DXF")
    output = tmp_path / "exports"
    digest = hashlib.sha256(path.read_bytes()).hexdigest()
    report = run_dxf_pilot([path], output)
    assert report["total"] == report["succeeded"] == 1
    assert report["success_percent"] == 100.0
    assert report["accepted"] is True
    assert report["elapsed_seconds"] >= 0
    row = report["files"][0]
    assert row["index"] == 1
    assert row["input_sha256"] == digest
    assert row["status"] == "pass"
    assert list(row["checks"]) == ["input", "geometry_and_units", "json", "svg", "artifacts"]
    assert set(row["checks"].values()) == {"pass"}
    geometry = json.loads((output / row["outputs"]["json"]).read_text())
    assert geometry["points"] == [[0, 0, 0], [1, 2, 0]]
    assert geometry["units"] == "m"
    assert geometry["unit_decision"] == {
        "source_units": "mm", "metres_per_unit": 0.001, "basis": "file"
    }
    assert geometry["entities"][0]["indices"] == [0, 1]
    svg = ET.parse(output / row["outputs"]["svg"]).getroot()
    assert svg.tag == "{http://www.w3.org/2000/svg}svg"
    assert svg.findall(".//{http://www.w3.org/2000/svg}path")
    assert json.loads((output / "report.json").read_text()) == report
    assert path.read_bytes() and hashlib.sha256(path.read_bytes()).hexdigest() == digest
    assert str(tmp_path) not in json.dumps(report)


@pytest.mark.parametrize("kind", ["polyline", "point", "face"])
def test_other_supported_primitives_have_visible_svg(tmp_path, kind):
    path = drawing(tmp_path / "inputs", kind=kind)
    report = run_dxf_pilot([path], tmp_path / "exports")
    assert report["accepted"] is True


@pytest.mark.parametrize("bad_count, accepted", [(0, True), (1, True), (2, False)])
def test_synthetic_ten_file_conversion_threshold(tmp_path, bad_count, accepted):
    """The issue's local 90% threshold means 9/10 passes and 8/10 fails."""
    paths = [drawing(tmp_path / "inputs", f"{index}.dxf") for index in range(10)]
    for path in paths[:bad_count]:
        path.write_text("malformed DXF\n", encoding="utf-8")
    report = run_dxf_pilot(paths, tmp_path / "exports")
    assert report["total"] == len(report["files"]) == 10
    assert report["succeeded"] == 10 - bad_count
    assert report["success_percent"] == (10 - bad_count) * 10
    assert report["accepted"] is accepted


@pytest.mark.parametrize("failure", ["missing", "malformed", "units", "circle", "suffix"])
def test_every_failed_input_is_recorded_and_batch_continues(tmp_path, failure):
    path = drawing(tmp_path / "inputs", units=0 if failure == "units" else 4,
                   kind="circle" if failure == "circle" else "line")
    if failure == "missing":
        path = path.with_name("absent.dxf")
    elif failure == "malformed":
        path.write_text("invalid\n", encoding="utf-8")
    elif failure == "suffix":
        path = drawing(tmp_path / "inputs", "unsupported.igs")
    valid = drawing(tmp_path / "other")
    report = run_dxf_pilot([path, valid], tmp_path / "exports")
    assert report["succeeded"] == 1
    assert report["accepted"] is False
    bad, good = report["files"]
    assert bad["status"] == "fail"
    assert list(bad["checks"].values()).count("fail") == 1
    assert bad["checks"]["json"] == bad["checks"]["svg"] == "not_run"
    assert bad["outputs"] == {}
    assert good["status"] == "pass"


def test_unitless_input_accepts_explicit_basis(tmp_path):
    path = drawing(tmp_path / "inputs", units=0)
    output = tmp_path / "exports"
    report = run_dxf_pilot([path], output, units="mm")
    assert report["accepted"] is True
    geometry = json.loads((output / "0001" / "geometry.json").read_text())
    assert geometry["points"][-1] == [1, 2, 0]
    assert geometry["unit_decision"]["basis"] == "caller"


def test_duplicate_basenames_get_separate_artifacts(tmp_path):
    paths = [drawing(tmp_path / "a"), drawing(tmp_path / "b")]
    report = run_dxf_pilot(paths, tmp_path / "exports")
    assert report["succeeded"] == 2
    assert report["files"][0]["outputs"] != report["files"][1]["outputs"]


def test_existing_output_is_preserved(tmp_path):
    output = tmp_path / "exports"
    output.mkdir()
    sentinel = output / "report.json"
    sentinel.write_text("retained", encoding="utf-8")
    with pytest.raises(FileExistsError):
        run_dxf_pilot([drawing(tmp_path / "inputs")], output)
    assert sentinel.read_text() == "retained"
    assert list(output.iterdir()) == [sentinel]


def test_empty_batch_is_refused_before_creating_output(tmp_path):
    output = tmp_path / "exports"
    with pytest.raises(ValueError, match="at least one"):
        run_dxf_pilot([], output)
    assert not output.exists()


def test_svg_failure_records_failed_stage_and_continues(tmp_path, monkeypatch):
    from digitalmodel.cad import pilot

    actual = pilot._write_svg
    calls = 0

    def fail_once(*args):
        nonlocal calls
        calls += 1
        if calls == 1:
            raise OSError("untrusted diagnostic payload")
        return actual(*args)

    monkeypatch.setattr(pilot, "_write_svg", fail_once)
    report = run_dxf_pilot([drawing(tmp_path / "a"), drawing(tmp_path / "b")],
                           tmp_path / "exports")
    assert report["succeeded"] == 1
    assert report["files"][0]["checks"]["svg"] == "fail"
    assert report["files"][0]["checks"]["artifacts"] == "not_run"
    assert report["files"][0]["outputs"] == {}
    assert "untrusted" not in json.dumps(report)


def test_missing_svg_dependency_is_logged(tmp_path, monkeypatch):
    original = builtins.__import__

    def missing(name, *args, **kwargs):
        if name.startswith("ezdxf.addons.drawing"):
            raise ImportError("untrusted payload")
        return original(name, *args, **kwargs)

    monkeypatch.setattr(builtins, "__import__", missing)
    report = run_dxf_pilot([drawing(tmp_path / "inputs")], tmp_path / "exports")
    row = report["files"][0]
    assert row["checks"]["svg"] == "fail"
    assert row["error"] == "dependency_unavailable: install digitalmodel[drawings]"


@pytest.mark.parametrize("valid, expected", [(True, 0), (False, 1)])
def test_module_cli_exit_status(tmp_path, valid, expected):
    path = drawing(tmp_path / "inputs", kind="line" if valid else "circle")
    output = tmp_path / "exports"
    result = subprocess.run(
        [sys.executable, "-m", "digitalmodel.cad.pilot", "--output", str(output), str(path)],
        check=False, capture_output=True, text=True,
    )
    assert result.returncode == expected, result.stderr
    assert json.loads((output / "report.json").read_text())["accepted"] is valid
    assert str(tmp_path) not in result.stdout + result.stderr


@pytest.mark.parametrize("end", [(1000, 0), (0, 2000), (1, 1)])
def test_axis_aligned_and_small_drawings_have_preview(tmp_path, end):
    path = drawing(tmp_path / "inputs")
    doc = ezdxf.readfile(path)
    doc.modelspace().query("LINE").first.dxf.end = end
    doc.saveas(path)
    assert run_dxf_pilot([path], tmp_path / "exports")["accepted"] is True


def test_invalid_svg_artifact_is_not_counted_as_success(tmp_path, monkeypatch):
    from digitalmodel.cad import pilot

    def empty_svg(geometry, destination):
        destination.write_text('<svg xmlns="http://www.w3.org/2000/svg"/>', encoding="utf-8")

    monkeypatch.setattr(pilot, "_write_svg", empty_svg)
    report = run_dxf_pilot([drawing(tmp_path / "inputs")], tmp_path / "exports")
    assert report["succeeded"] == 0
    assert report["files"][0]["checks"]["artifacts"] == "fail"
    assert report["files"][0]["outputs"] == {}


def test_conversion_reads_the_bytes_identified_by_digest(tmp_path, monkeypatch):
    from digitalmodel.cad import pilot

    source = drawing(tmp_path / "inputs")
    digest = hashlib.sha256(source.read_bytes()).hexdigest()
    original_read = pilot.read_cad

    def change_original_then_read(path, **kwargs):
        source.write_text("source changed after snapshot\n", encoding="utf-8")
        return original_read(path, **kwargs)

    monkeypatch.setattr(pilot, "read_cad", change_original_then_read)
    report = run_dxf_pilot([source], tmp_path / "exports")
    assert report["accepted"] is True
    assert report["files"][0]["input_sha256"] == digest


def test_cli_existing_destination_is_setup_error(tmp_path):
    from digitalmodel.cad.pilot import main

    output = tmp_path / "exports"
    output.mkdir()
    assert main(["--output", str(output), str(drawing(tmp_path / "inputs"))]) == 2
    assert list(output.iterdir()) == []


def test_svg_with_entity_declaration_fails_artifact_check(tmp_path, monkeypatch):
    from digitalmodel.cad import pilot

    def entity_svg(geometry, destination):
        destination.write_text(
            '<!DOCTYPE svg [<!ENTITY label "synthetic">]>'
            '<svg xmlns="http://www.w3.org/2000/svg">'
            '<text>&label;</text><path d="M 0 0 L 1 1"/></svg>', encoding="utf-8"
        )

    monkeypatch.setattr(pilot, "_write_svg", entity_svg)
    report = run_dxf_pilot([drawing(tmp_path / "inputs")], tmp_path / "exports")
    assert report["succeeded"] == 0
    assert report["files"][0]["checks"]["artifacts"] == "fail"


def box_step(directory, name="box.step", *, x=10.0):
    """Hand: an x by 20 by 30 mm box; x = 10 gives 6.0e-6 m3 and 12 triangles."""
    pytest.importorskip("OCP", reason="STEP kernel requires digitalmodel[cad]")
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox
    from OCP.Interface import Interface_Static
    from OCP.STEPControl import STEPControl_AsIs, STEPControl_Controller, STEPControl_Writer

    directory.mkdir(parents=True, exist_ok=True)
    STEPControl_Controller.Init_s()
    Interface_Static.SetCVal_s("write.step.unit", "MM")
    writer = STEPControl_Writer()
    writer.Transfer(BRepPrimAPI_MakeBox(x, 20.0, 30.0).Shape(), STEPControl_AsIs)
    writer.Write(str(directory / name))
    return directory / name


def test_mixed_dxf_and_step_batch_logs_step_checks(tmp_path):
    step = box_step(tmp_path / "inputs", "box.STP")
    output = tmp_path / "exports"
    report = run_dxf_pilot([drawing(tmp_path / "inputs"), step], output,
                           step_deflection_m=np.int32(1))
    assert report["accepted"] is True and report["succeeded"] == 2
    dxf_row, row = report["files"]
    assert dxf_row["format"] == "dxf" and row["format"] == "step"
    assert list(row["checks"]) == ["input", "step_check", "stl", "gltf", "artifacts"]
    assert set(row["checks"].values()) == {"pass"}
    assert row["step"]["valid"] is True and row["step"]["solid_count"] == 1
    assert row["step"]["volume_m3"] == pytest.approx(6.0e-6, rel=1e-9)
    assert row["step"]["bbox_max_m"] == pytest.approx([0.010, 0.020, 0.030], abs=1e-9)
    assert (output / row["outputs"]["stl"]).stat().st_size == 84 + 50 * 12
    gltf = json.loads((output / row["outputs"]["gltf"]).read_text())
    assert gltf["accessors"][1]["count"] == 3 * 12
    assert json.loads((output / "report.json").read_text()) == report


def test_mixed_ten_file_threshold_counts_failed_step(tmp_path):
    """9 of 10 pass (90.0%, accepted); the malformed STEP fails its kernel check."""
    paths = [drawing(tmp_path / "inputs", f"{i}.dxf") for i in range(8)]
    paths.append(box_step(tmp_path / "inputs"))
    bad = tmp_path / "inputs" / "bad.step"
    bad.write_text("not a step file\n", encoding="ascii")
    report = run_dxf_pilot([*paths, bad], tmp_path / "exports", step_deflection_m=1e-3)
    assert (report["succeeded"], report["success_percent"], report["accepted"]) == (9, 90.0, True)
    row = report["files"][-1]
    assert row["checks"]["step_check"] == "fail" and row["checks"]["stl"] == "not_run"
    assert row["error"] == "step_check_failed" and row["outputs"] == {}


@pytest.mark.parametrize("value", [None, True, np.bool_(True), float("nan"), float("inf"),
                                   0.0, -1e-3, "0.001", 1 + 2j, np.timedelta64(1, "s"),
                                   np.datetime64("2026-01-01"), np.ma.masked])
def test_step_input_needs_valid_deflection_before_output(tmp_path, value):
    step = tmp_path / "inputs" / "part.step"
    step.parent.mkdir()
    step.write_text("x", encoding="ascii")
    with pytest.raises((TypeError, ValueError), match=r"step_deflection_m (must|is required)"):
        run_dxf_pilot([step], tmp_path / "exports", step_deflection_m=value)
    assert not (tmp_path / "exports").exists()


def test_cli_step_deflection_option(tmp_path):
    from digitalmodel.cad.pilot import main

    step = box_step(tmp_path / "inputs")
    assert main(["--output", str(tmp_path / "a"), str(step)]) == 2
    assert main(["--step-deflection", "0.001", "--output", str(tmp_path / "b"), str(step)]) == 0


def test_step_gltf_failure_marks_that_stage_and_missing_kernel_names_cad(tmp_path, monkeypatch):
    from digitalmodel.cad import export

    step = box_step(tmp_path / "inputs")
    monkeypatch.setattr(export, "write_gltf", lambda *a: (_ for _ in ()).throw(OSError("x")))
    row = run_dxf_pilot([step], tmp_path / "a", step_deflection_m=1e-3)["files"][0]
    assert [row["checks"][k] for k in ("step_check", "stl", "gltf", "artifacts")] == [
        "pass", "pass", "fail", "not_run"]
    assert row["error"] == "gltf_failed"
    monkeypatch.setitem(sys.modules, "OCP", None)
    row = run_dxf_pilot([step], tmp_path / "b", step_deflection_m=1e-3)["files"][0]
    assert row["checks"]["step_check"] == "fail"
    assert row["error"] == "dependency_unavailable: install digitalmodel[cad]"


def fake_dwg(directory, *, fail=False):
    """A synthetic .dwg placeholder and a converter that copies a 1000 by 2000 mm DXF."""
    from digitalmodel.cad import DwgConverter

    source = directory / "part.dwg"
    directory.mkdir(parents=True, exist_ok=True)
    source.write_bytes(b"synthetic placeholder")
    fixture = drawing(directory / "fixture")
    script = directory / "fake_converter.py"
    script.write_text(
        "import shutil, sys\n"
        f"sys.exit(3) if {fail!r} else shutil.copyfile(sys.argv[3], sys.argv[2])\n",
        encoding="utf-8",
    )
    command = (sys.executable, str(script), "{input}", "{output}", str(fixture))
    return source, DwgConverter(command=command, timeout_seconds=10, work_dir=directory)


def test_dwg_input_is_converted_then_exported_like_dxf(tmp_path):
    """Hand: the converted mm outline gives the same 1 by 2 m points as the DXF case."""
    source, converter = fake_dwg(tmp_path / "inputs")
    output = tmp_path / "exports"
    report = run_dxf_pilot([source, drawing(tmp_path / "inputs")], output,
                           dwg_converter=converter)
    assert report["succeeded"] == 2 and report["accepted"] is True
    row = report["files"][0]
    assert row["format"] == "dwg"
    assert list(row["checks"]) == ["input", "dwg_to_dxf", "geometry_and_units", "json",
                                   "svg", "artifacts"]
    assert set(row["checks"].values()) == {"pass"}
    assert (output / "0001" / "source.dwg").read_bytes() == b"synthetic placeholder"
    assert (output / row["outputs"]["dxf"]).is_file()
    geometry = json.loads((output / row["outputs"]["json"]).read_text())
    assert geometry["points"] == [[0, 0, 0], [1, 2, 0]] and geometry["format"] == "dwg"
    assert report["toolchain"]["dwg_converter"] == Path(sys.executable).name
    assert str(tmp_path) not in json.dumps(report)


def test_failed_dwg_conversion_is_logged_and_batch_continues(tmp_path):
    source, converter = fake_dwg(tmp_path / "inputs", fail=True)
    report = run_dxf_pilot([source, drawing(tmp_path / "inputs")], tmp_path / "exports",
                           dwg_converter=converter)
    bad, good = report["files"]
    assert bad["checks"]["dwg_to_dxf"] == "fail"
    assert bad["checks"]["geometry_and_units"] == "not_run"
    assert bad["error"] == "dwg_to_dxf_failed" and bad["outputs"] == {}
    assert good["status"] == "pass"


@pytest.mark.parametrize("converter", [None, "dwg2dxf {input} {output}", True, 1.0])
def test_dwg_input_needs_a_converter_before_output(tmp_path, converter):
    source, _ = fake_dwg(tmp_path / "inputs")
    with pytest.raises((TypeError, ValueError), match="dwg_converter"):
        run_dxf_pilot([source], tmp_path / "exports", dwg_converter=converter)
    assert not (tmp_path / "exports").exists()


@pytest.mark.parametrize("timeout", [True, np.bool_(True)])
def test_dwg_converter_boolean_timeout_is_refused(tmp_path, timeout):
    import dataclasses

    source, converter = fake_dwg(tmp_path / "inputs")
    converter = dataclasses.replace(converter, timeout_seconds=1)
    object.__setattr__(converter, "timeout_seconds", timeout)
    with pytest.raises(TypeError, match="timeout_seconds"):
        run_dxf_pilot([source], tmp_path / "exports", dwg_converter=converter)


def test_cli_dwg_command_option(tmp_path):
    from digitalmodel.cad.pilot import main

    source, converter = fake_dwg(tmp_path / "inputs")
    command = " ".join(f"'{arg}'" for arg in converter.command)
    assert main(["--output", str(tmp_path / "a"), str(source)]) == 2
    assert main(["--dwg-command", command, "--output", str(tmp_path / "b"), str(source)]) == 2
    assert main(["--dwg-command", command, "--dwg-timeout", "10",
                 "--output", str(tmp_path / "c"), str(source)]) == 0


def test_relative_output_dwg_passes_through_api_and_cli(tmp_path, monkeypatch):
    """#7072 follow-up: mkdtemp returns an absolute folder, so a relative output failed."""
    from digitalmodel.cad.pilot import main

    source, converter = fake_dwg(tmp_path / "inputs")
    monkeypatch.chdir(tmp_path)
    report = run_dxf_pilot([source], "rel", dwg_converter=converter)
    row = report["files"][0]
    assert row["status"] == "pass", row
    assert (report["succeeded"], report["success_percent"]) == (1, 100.0)
    assert row["outputs"]["dxf"].startswith("0001/cad-converter-")
    assert (tmp_path / "rel" / row["outputs"]["dxf"]).is_file()
    assert str(tmp_path) not in json.dumps(report)
    command = " ".join(f"'{arg}'" for arg in converter.command)
    assert main(["--dwg-command", command, "--dwg-timeout", "10",
                 "--output", "cli_rel", str(source)]) == 0
    saved = json.loads((tmp_path / "cli_rel" / "report.json").read_text())
    assert saved["files"][0]["status"] == "pass" and saved["accepted"] is True


@pytest.mark.parametrize("quote", ["", '"', "'"])
def test_windows_dwg_command_keeps_backslashes(tmp_path, monkeypatch, quote):
    """A folder named a\\b stands in for a Windows path: POSIX splitting drops the \\."""
    from digitalmodel.cad import pilot

    source, converter = fake_dwg(tmp_path / "a\\b")
    monkeypatch.setattr(pilot, "_WINDOWS", True, raising=False)
    command = " ".join(f"{quote}{arg}{quote}" for arg in converter.command)
    assert pilot.main(["--dwg-command", command, "--dwg-timeout", "10",
                       "--output", str(tmp_path / "out"), str(source)]) == 0
    assert pilot.main(["--dwg-command", '"unbalanced {input} {output}', "--dwg-timeout",
                       "10", "--output", str(tmp_path / "bad"), str(source)]) == 2


def test_posix_dwg_command_still_unescapes(tmp_path, monkeypatch):
    from digitalmodel.cad import pilot

    monkeypatch.setattr(pilot, "_WINDOWS", False, raising=False)
    assert pilot._split_command(r"tool a\ b {input} {output}") == [
        "tool", "a b", "{input}", "{output}"]


@pytest.mark.parametrize("timeout", [1e300, "next_above_max"])
def test_dwg_timeout_above_platform_limit_is_refused_before_output(tmp_path, timeout):
    """threading.TIMEOUT_MAX bounds subprocess waits; 1e300 s overflowed on Windows."""
    import dataclasses
    import threading

    from digitalmodel.cad.pilot import main

    if timeout == "next_above_max":
        timeout = float(np.nextafter(threading.TIMEOUT_MAX, np.inf))
    source, converter = fake_dwg(tmp_path / "inputs")
    converter = dataclasses.replace(converter, timeout_seconds=1)
    object.__setattr__(converter, "timeout_seconds", timeout)
    with pytest.raises(ValueError, match="timeout_seconds"):
        run_dxf_pilot([source], tmp_path / "exports", dwg_converter=converter)
    assert not (tmp_path / "exports").exists()
    command = " ".join(f"'{arg}'" for arg in converter.command)
    assert main(["--dwg-command", command, "--dwg-timeout", repr(timeout),
                 "--output", str(tmp_path / "cli"), str(source)]) == 2
    assert not (tmp_path / "cli").exists()


def test_dwg_timeout_at_platform_limit_and_numpy_types_pass(tmp_path):
    import dataclasses
    import threading

    source, converter = fake_dwg(tmp_path / "inputs")
    for index, timeout in enumerate([threading.TIMEOUT_MAX, np.int64(10), np.float64(10)]):
        changed = dataclasses.replace(converter, timeout_seconds=timeout)
        report = run_dxf_pilot([source], tmp_path / f"e{index}", dwg_converter=changed)
        assert report["succeeded"] == 1, timeout


@pytest.mark.parametrize("units", [True, np.bool_(True), np.nan, "furlong", np.str_("mm ")])
def test_invalid_units_are_refused_before_output(tmp_path, units):
    with pytest.raises(ValueError, match="units"):
        run_dxf_pilot([drawing(tmp_path / "inputs")], tmp_path / "exports", units=units)
    assert not (tmp_path / "exports").exists()


@pytest.mark.parametrize("paths", ["drawing.dxf", Path("drawing.dxf"), b"drawing.dxf"])
def test_single_path_instead_of_a_list_is_refused(tmp_path, paths):
    with pytest.raises(TypeError, match="paths"):
        run_dxf_pilot(paths, tmp_path / "exports")
    assert not (tmp_path / "exports").exists()


@pytest.mark.parametrize("bad", [True, None, np.nan, np.int64(1), 1 + 0j])
def test_non_path_entries_are_refused_before_output(tmp_path, bad):
    with pytest.raises(TypeError):
        run_dxf_pilot([drawing(tmp_path / "inputs"), bad], tmp_path / "exports")
    assert not (tmp_path / "exports").exists()


@pytest.mark.parametrize("output", ["../up", "../sub/back", "abs_dotdot", "nest/../flat"])
def test_output_with_dotdot_dwg_passes_through_api_and_cli(tmp_path, monkeypatch, output):
    """#7609 follow-up: mkdtemp returns os.path.abspath, which drops ``..``.

    Path.absolute() kept ``..``, so relative_to() raised after dwg_to_dxf passed.
    """
    from digitalmodel.cad.pilot import main

    source, converter = fake_dwg(tmp_path / "inputs")
    work = tmp_path / "work" / "sub"
    work.mkdir(parents=True)
    monkeypatch.chdir(work)
    if output == "abs_dotdot":
        output = str(tmp_path / "work" / "x" / ".." / "absdots")
    report = run_dxf_pilot([source], output, dwg_converter=converter)
    row = report["files"][0]
    assert row["status"] == "pass", row
    assert (report["succeeded"], report["success_percent"], report["accepted"]) == (
        1, 100.0, True)
    assert row["outputs"]["dxf"].startswith("0001/cad-converter-")
    assert row["outputs"]["dxf"].endswith("/converted.dxf")
    landed = Path(os.path.abspath(output))
    assert (landed / row["outputs"]["dxf"]).is_file()
    assert (landed / "report.json").is_file()
    assert str(tmp_path) not in json.dumps(report)
    command = " ".join(f"'{arg}'" for arg in converter.command)
    cli_output = output + "_cli"
    assert main(["--dwg-command", command, "--dwg-timeout", "10",
                 "--output", cli_output, str(source)]) == 0
    saved = json.loads((Path(os.path.abspath(cli_output)) / "report.json").read_text())
    assert saved["files"][0]["status"] == "pass" and saved["accepted"] is True


@pytest.mark.parametrize("output", [None, b"exports", np.nan, 1, True, np.int64(1)])
def test_non_path_output_is_refused_before_any_folder(tmp_path, monkeypatch, output):
    monkeypatch.chdir(tmp_path)
    with pytest.raises(TypeError):
        run_dxf_pilot([drawing(tmp_path / "inputs")], output)
    assert sorted(p.name for p in tmp_path.iterdir()) == ["inputs"]


def test_numpy_str_output_with_dotdot_is_accepted(tmp_path, monkeypatch):
    work = tmp_path / "work"
    work.mkdir()
    monkeypatch.chdir(work)
    report = run_dxf_pilot([drawing(tmp_path / "inputs")], np.str_("../npout"))
    assert report["accepted"] is True and (tmp_path / "npout" / "report.json").is_file()


def test_output_dotdot_is_removed_as_text_after_a_symlink(tmp_path, monkeypatch):
    """``link/../out`` lands beside ``link``, as mkdtemp's abspath places its folder."""
    source, converter = fake_dwg(tmp_path / "inputs")
    (tmp_path / "far" / "deep").mkdir(parents=True)
    work = tmp_path / "work"
    work.mkdir()
    try:
        (work / "link").symlink_to(tmp_path / "far" / "deep", target_is_directory=True)
    except OSError:
        pytest.skip("symbolic links are unavailable")
    monkeypatch.chdir(work)
    report = run_dxf_pilot([source], "link/../out", dwg_converter=converter)
    assert report["accepted"] is True, report["files"]
    assert (work / "out" / report["files"][0]["outputs"]["dxf"]).is_file()
    assert not (tmp_path / "far" / "out").exists()
