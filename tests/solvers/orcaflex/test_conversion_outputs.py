"""Offline CLI and static export regressions."""

import sys
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex import convert_cli


@pytest.mark.parametrize("single", [True, False])
@pytest.mark.parametrize("existing", ["INVALID: [", "General: {Name: unrelated}"])
def test_unverified_output(tmp_path, single, existing):
    source = tmp_path / "case.dat"
    source.write_bytes(b"input")
    folder = tmp_path / "out"
    folder.mkdir()
    output = folder / "case.yml"
    output.write_text(existing)
    if single:
        status = convert_cli.convert_single(source, output, mock=True)
    else:
        status = convert_cli.convert_batch(tmp_path, folder, pattern="*.dat", mock=True)
    assert status != 0
    assert output.read_text() == existing


@pytest.mark.parametrize("missing", [True, False])
def test_no_conversion(tmp_path, missing):
    folder = tmp_path / "source"
    if not missing:
        folder.mkdir()
    assert convert_cli.convert_batch(folder, tmp_path / "out", mock=True) != 0


def test_worker_count(tmp_path, monkeypatch):
    monkeypatch.setattr(sys, "argv", ["convert", "--batch", str(tmp_path), str(tmp_path / "out"),
                                      "--mock", "--parallel", "--workers", "0"])
    with pytest.raises(SystemExit) as error:
        convert_cli.main()
    assert error.value.code == 2


def test_preserve_simulations(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex import all_vars

    cfg = {"Analysis": {"result_folder": tmp_path, "file_name_for_overwrite": "case"}}
    objects = pd.DataFrame([dict(ObjectName="A", ObjectTypeName="Line")])
    monkeypatch.setattr(all_vars.of_objects, "get_object_vars", lambda *a, **kw: {"VarNames": ["Tension"]})
    for label, load in [("Storm", 120), ("Calm", 60)]:
        model = {"A": SimpleNamespace(StaticResult=lambda names: [load])}
        all_vars.AllVars().get_var_data_StaticResult(cfg, model, objects, label)
    rows = pd.concat(pd.read_csv(path) for path in tmp_path.glob("*.csv"))
    assert dict(zip(rows.file_label, rows.Tension)) == {"Storm": 120, "Calm": 60}


@pytest.mark.parametrize("changed", ["input", "output"])
def test_skip_requires_same_source_and_output(tmp_path, changed):
    source = tmp_path / "case.dat"
    source.write_bytes(b"first")
    converter = convert_cli.OrcaFlexConverterEnhanced(use_mock=True)
    ok, output, _ = converter.convert_file(source)
    assert ok and converter.convert_file(source)[0]
    assert converter.stats["skipped"] == 1
    if changed == "input":
        source.write_bytes(b"other")
    else:
        output.write_text("General: {Name: unrelated}" + " " * 150)
    assert not converter.convert_file(source)[0]


def test_same_stem_simulations_refused(tmp_path, monkeypatch):
    """Review round 2, point 2: storm/case.sim (120 kN) and calm/case.sim (60 kN)."""
    from digitalmodel.solvers.orcaflex import all_vars

    loads = {"storm": 120, "calm": 60}
    objects = pd.DataFrame([dict(ObjectName="Line", ObjectTypeName="Line")])

    def model_for(file_name):
        load = loads[file_name.split("/")[0]]
        return {"model": {"Line": SimpleNamespace(StaticResult=lambda names: [load])}}

    monkeypatch.setattr(all_vars.ou, "is_orcaflex_available", lambda: True)
    monkeypatch.setattr(all_vars.ou, "get_model_and_metadata", model_for)
    monkeypatch.setattr(all_vars.of_objects, "get_model_objects", lambda model: {"object_df": objects})
    monkeypatch.setattr(all_vars.of_objects, "get_object_vars", lambda *a, **kw: {"VarNames": ["Tension"]})
    cfg = {"orcaflex": {"postprocess": {"all_vars": {"flag": True}}},
           "Analysis": {"result_folder": str(tmp_path), "file_name_for_overwrite": "job"}}

    for files in (["storm/case.sim", "calm/case.sim"], ["storm/case.sim", "calm/CASE.sim"]):
        cfg["file_management"] = {"input_files": {"sim": files}}
        with pytest.raises(ValueError, match="share the export label"):
            all_vars.AllVars().router(cfg)
        assert not list(tmp_path.glob("*.csv"))

    # Direct calls that bypass the router are refused at the second write.
    exporter = all_vars.AllVars()
    exporter.get_var_data_by_model(cfg, "storm/case.sim")
    with pytest.raises(ValueError, match="already written"):
        exporter.get_var_data_by_model(cfg, "calm/case.sim")
    assert pd.read_csv(next(tmp_path.glob("*.csv"))).Tension.tolist() == [120]

    cfg["file_management"] = {"input_files": {"sim": ["storm/storm.sim", "calm/calm.sim"]}}
    # The module singleton may process the same job again in this process.
    assert len(exporter.router(cfg)) == 2
    loads["storm"] = 90
    assert len(exporter.router(cfg)) == 2
    assert pd.read_csv(tmp_path / "job_storm_Line_var_data.csv").Tension.tolist() == [90]
    with pytest.raises(TypeError):
        cfg["file_management"] = {"input_files": {"sim": [None]}}
        all_vars.AllVars().router(cfg)


def test_invalid_export_paths_are_refused_before_loading(monkeypatch):
    from digitalmodel.solvers.orcaflex import all_vars

    exporter = all_vars.AllVars()
    monkeypatch.setattr(all_vars.ou, "is_orcaflex_available", lambda: True)
    monkeypatch.setattr(exporter, "get_var_data_by_model", lambda *args: pytest.fail("loaded invalid path"))
    cfg = {"orcaflex": {"postprocess": {"all_vars": {"flag": True}}}}
    for paths in ([" "], ["bad\x00.sim"], "case.sim", [True], [np.bool_(False)], [None],
                  [np.int32(1)], [np.ma.masked], [np.nan], [np.timedelta64(1, "s")],
                  [np.datetime64("2020-01-01")], [1j]):
        cfg["file_management"] = {"input_files": {"sim": paths}}
        with pytest.raises((TypeError, ValueError)):
            exporter.router(cfg)


def test_invalid_conversion_paths_are_refused(tmp_path):
    source = tmp_path / "case.dat"
    source.write_bytes(b"input")
    converter = convert_cli.OrcaFlexConverterEnhanced(use_mock=True, output_dir=tmp_path)
    for path in ("", " ", "bad\x00.dat", True, np.bool_(False), np.ma.masked, np.int32(1),
                 np.nan, np.timedelta64(1, "s"), np.datetime64("2020-01-01"), 1j):
        with pytest.raises((TypeError, ValueError)):
            converter.convert_file(path)
        with pytest.raises((TypeError, ValueError)):
            converter.convert_file(source, output_file=path)
    with pytest.raises(TypeError):
        converter.convert_file(None)


def test_invalid_format_does_not_default(tmp_path):
    source = tmp_path / "case.dat"
    source.write_bytes(b"input")
    converter = convert_cli.OrcaFlexConverterEnhanced(use_mock=True)
    for fmt in (False, np.bool_(False), "", np.ma.masked, np.int32(0), np.nan,
                np.timedelta64(0, "s"), np.datetime64("2020-01-01"), 0j, "other"):
        with pytest.raises(ValueError, match="output format"):
            converter.convert_file(source, output_format=fmt)


@pytest.mark.parametrize("style, nested_key", [
    ("IncludeFile: loads.yml", "IncludeFile"),
    ("- {IncludeFile: 'loads.yml'}", "IncludeFile"),
    ('BaseFile: "loads.yml"', "IncludeFile"),
    ("- includefile: loads.yml", "includefile"),
    ("IncludeFile: loads.yml", "includefile"),
    ("basefile: loads.yml", "IncludeFile"),
    ("BaseFileNoTracking: loads.yml", "IncludeFile"),
    ("- {bAsEfIlEnOtRaCkInG: loads.yml}", "INCLUDEFILE"),
])
def test_cache_follows_included_files(tmp_path, style, nested_key):
    """Review round 2, point 3: a changed include must not reuse the old DAT."""
    from digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced import _model_digest

    depth = tmp_path / "depth.yml"
    depth.write_text("WaterDepth: 120\n")
    (tmp_path / "loads.yml").write_text(f"{nested_key}: depth.yml\n")
    source = tmp_path / "variation.yml"
    source.write_text(f"{style}\n")
    converter = convert_cli.OrcaFlexConverterEnhanced(use_mock=True, output_format="dat",
                                                      output_dir=tmp_path / "out")
    assert converter.convert_file(source)[0]
    assert converter.convert_file(source)[0] and converter.stats["skipped"] == 1
    first = _model_digest(source)
    depth.write_text("WaterDepth: 60\n")  # two levels down
    assert _model_digest(source) != first
    assert not converter.convert_file(source)[0]
    assert converter.stats["skipped"] == 1


@pytest.mark.parametrize("master", [
    '- "includefile": depth.yml',
    "- {'BaSeFiLe': depth.yml}",
    '"BaseFileNoTracking": depth.yml',
    '"RestartingFrom": depth.yml',
    '"IncludeFile": depth.yml\nIncludeFile: other.yml',
    "IncludeFile: loads.txt",
])
def test_cache_refuses_changed_depth(tmp_path, master):
    """A repeated directive must not hide the earlier depth dependency."""
    source = tmp_path / "master.yml"
    source.write_text(master + "\n")
    (tmp_path / "loads.txt").write_text("Environment:\n  IncludeFile: depth.yml\n")
    (tmp_path / "other.yml").write_text("WaterSurfaceZ: 0\n")
    depth = tmp_path / "depth.yml"
    depth.write_text("WaterDepth: 100\n")
    converter = convert_cli.OrcaFlexConverterEnhanced(use_mock=True, output_format="dat")
    ok, output, _ = converter.convert_file(source)
    assert ok
    original = output.read_bytes()
    assert converter.convert_file(source)[0] and converter.stats["skipped"] == 1

    depth.write_text("WaterDepth: 50\n")
    assert not converter.convert_file(source)[0]
    assert converter.stats["skipped"] == converter.stats["failed"] == 1
    assert output.read_bytes() == original


@pytest.mark.parametrize("reference", [
    "", "null", "true", ".nan", "2026-01-01", "[depth.yml]", "[", r'"bad\0name"',
])
def test_cache_refuses_unresolved_directive(tmp_path, reference):
    source = tmp_path / "master.yml"
    source.write_text(f'"IncludeFile": {reference}\n')
    # A non-string scalar is invalid even if its spelling names a real file.
    if reference in ("null", "true", ".nan", "2026-01-01"):
        (tmp_path / reference).write_text("WaterDepth: 100\n")
    converter = convert_cli.OrcaFlexConverterEnhanced(use_mock=True, output_format="dat")
    assert converter.convert_file(source)[0]
    assert not converter.convert_file(source)[0]
    assert converter.stats["skipped"] == 0


def test_model_digest_requires_path():
    from digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced import _model_digest

    for invalid in (True, np.bool_(True), None, np.nan, np.int32(3), np.ma.masked,
                    np.timedelta64(3, "s"), np.datetime64("2026-01-01"), 1j, "bad\0path"):
        with pytest.raises(TypeError):
            _model_digest(invalid)


def test_cache_without_validation_still_checks_provenance(tmp_path, monkeypatch):
    source = tmp_path / "case.dat"
    source.write_bytes(b"input")
    converter = convert_cli.OrcaFlexConverterEnhanced(use_mock=True, validate=False)
    monkeypatch.setattr(converter, "_validate_file", lambda path: pytest.fail("validation disabled"))
    ok, output, _ = converter.convert_file(source)
    assert ok and converter.convert_file(source)[0]
    output.write_text("General: {}")
    assert not converter.convert_file(source)[0]
    assert converter.stats["skipped"] == converter.stats["failed"] == 1
    assert converter.stats["validation_failed"] == 0


def test_cache_refused_when_include_missing(tmp_path):
    from digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced import _model_digest

    loads = tmp_path / "loads.yml"
    loads.write_text("WaterDepth: 120\n")
    source = tmp_path / "variation.yml"
    source.write_text("IncludeFile: loads.yml\n")
    converter = convert_cli.OrcaFlexConverterEnhanced(use_mock=True, output_format="dat",
                                                      output_dir=tmp_path / "out")
    assert converter.convert_file(source)[0]
    loads.unlink()
    assert _model_digest(source) is None
    assert not converter.convert_file(source)[0]
    assert converter.stats["skipped"] == 0
    # A self-referencing include terminates.
    source.write_text("IncludeFile: variation.yml\n")
    assert _model_digest(source) is not None
