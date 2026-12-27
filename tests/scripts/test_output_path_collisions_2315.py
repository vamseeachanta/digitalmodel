"""Derived output paths never land on the input or on the output itself (#2315).

Each case failed before the fix: ``str.replace`` on a suffix left the path
unchanged when the suffix differed (``.xlsx``, ``.DAT``, no suffix), so the
derived file was the input (overwritten) or the output (deleted at clean-up).
"""

from __future__ import annotations

import importlib.util
import json
import sys
import types
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
STL_SCRIPT = ROOT / "scripts/python/digitalmodel/tools/stl_to_aqwa_converter.py"
LEGACY_EXCEL = ROOT / "scripts/python/digitalmodel/legacy/analyze_marine_excel.py"


def _load(path: Path, name: str, monkeypatch, stub: str | None = None):
    if stub:
        monkeypatch.setitem(sys.modules, stub, types.ModuleType(stub))
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture
def excel_modules(monkeypatch):
    from digitalmodel.marine_ops.marine_analysis.analysis import excel_analyzer

    legacy = _load(LEGACY_EXCEL, "legacy_analyze_marine_excel_2315", monkeypatch)
    return [excel_analyzer, legacy]


@pytest.mark.parametrize("name", ["book.xlsx", "book.XLSM", "book", "book.xlsm"])
def test_excel_analysis_json_never_overwrites_the_workbook(excel_modules, tmp_path, name):
    workbook = tmp_path / name
    for module in excel_modules:
        out = module.analysis_output_path(str(workbook))
        assert out != workbook
        expected = name if module is excel_modules[0] else Path(name).stem
        assert out == tmp_path / f"{expected}_analysis.json"


def test_excel_analysis_json_ignores_suffix_text_in_directories(excel_modules, tmp_path):
    workbook = tmp_path / "runs.xlsm.d" / "book.xlsm"
    for module in excel_modules:
        assert module.analysis_output_path(str(workbook)) == workbook.with_name(
            "book.xlsm_analysis.json" if module is excel_modules[0] else "book_analysis.json"
        )


def test_excel_analyzer_leaves_an_xlsx_input_intact(tmp_path):
    openpyxl = pytest.importorskip("openpyxl")
    from digitalmodel.marine_ops.marine_analysis.analysis import excel_analyzer

    workbook = tmp_path / "book.xlsx"
    wb = openpyxl.Workbook()
    wb.active["A1"] = "wave height"
    wb.save(workbook)
    before = workbook.read_bytes()

    excel_analyzer.analyze_excel_file(str(workbook))

    assert workbook.read_bytes() == before
    report = json.loads((tmp_path / "book.xlsx_analysis.json").read_text(encoding="utf-8"))
    assert "worksheets" in report


@pytest.fixture
def stl(monkeypatch):
    return _load(STL_SCRIPT, "stl_to_aqwa_converter_2315", monkeypatch, stub="gmsh")


@pytest.mark.parametrize("name", ["hull", "hull.DAT", "hull.dat", "mesh.dat.d/hull.dat"])
def test_stl_intermediate_mesh_is_never_the_output(stl, tmp_path, name):
    output = tmp_path / name
    temp = stl.intermediate_msh_path(str(output))
    assert temp != output
    assert temp == output.with_suffix(".msh")


def test_stl_output_named_msh_is_refused(stl, tmp_path):
    with pytest.raises(ValueError, match=r"\.msh"):
        stl.intermediate_msh_path(str(tmp_path / "hull.msh"))
