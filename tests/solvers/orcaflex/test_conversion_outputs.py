"""Offline CLI and static export regressions."""

import sys
from types import SimpleNamespace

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
    assert len(all_vars.AllVars().router(cfg)) == 2
    with pytest.raises(TypeError):
        cfg["file_management"] = {"input_files": {"sim": [None]}}
        all_vars.AllVars().router(cfg)


@pytest.mark.parametrize("style", ["IncludeFile: loads.yml", "- {IncludeFile: 'loads.yml'}",
                                   'BaseFile: "loads.yml"'])
def test_cache_follows_included_files(tmp_path, style):
    """Review round 2, point 3: a changed include must not reuse the old DAT."""
    from digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced import _model_digest

    depth = tmp_path / "depth.yml"
    depth.write_text("WaterDepth: 120\n")
    (tmp_path / "loads.yml").write_text("IncludeFile: depth.yml\n")
    source = tmp_path / "variation.yml"
    source.write_text(f"General: {{}}\n{style}\n")
    converter = convert_cli.OrcaFlexConverterEnhanced(use_mock=True, output_format="dat",
                                                      output_dir=tmp_path / "out")
    assert converter.convert_file(source)[0]
    assert converter.convert_file(source)[0] and converter.stats["skipped"] == 1
    first = _model_digest(source)
    depth.write_text("WaterDepth: 60\n")  # two levels down
    assert _model_digest(source) != first
    assert not converter.convert_file(source)[0]
    assert converter.stats["skipped"] == 1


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
