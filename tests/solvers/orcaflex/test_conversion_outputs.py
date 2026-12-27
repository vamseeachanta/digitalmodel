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
