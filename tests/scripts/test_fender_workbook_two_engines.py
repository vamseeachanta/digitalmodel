"""Fender workbook recomputed by two engines: ``formulas`` and headless LibreOffice.

``scripts/fender_design/compare_workbook_cells.py --engine libreoffice`` runs
LibreOffice as an external program with the forced-recalculation profile of
``scripts/oss_pilots/libreoffice_recalc_crosscheck.py`` (#8511). The engine
tests skip when ``soffice`` or ``formulas`` is absent.
"""

from __future__ import annotations

import importlib.util
import shutil
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples" / "hydrodynamics" / "fender_design"
sys.path.insert(0, str(EXAMPLE))

openpyxl = pytest.importorskip("openpyxl")
pytest.importorskip("yaml")

from build_fender_workbook import build_workbook  # noqa: E402
from fender_case import compute, load_case  # noqa: E402

_spec = importlib.util.spec_from_file_location(
    "compare_workbook_cells", ROOT / "scripts" / "fender_design" / "compare_workbook_cells.py")
cwc = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(cwc)

needs_soffice = pytest.mark.skipif(not (shutil.which("soffice") or shutil.which("libreoffice")),
                                   reason="LibreOffice (soffice) not on PATH")


@pytest.fixture(scope="module")
def built(tmp_path_factory):
    res = compute(load_case(EXAMPLE / "generic_case.yaml"), citations="record")
    out = tmp_path_factory.mktemp("wb") / "generic.xlsx"
    build_workbook(res, out)
    return res, out


def _formula_cells(path):
    wb = openpyxl.load_workbook(path)
    try:
        return {f"{ws.title.upper()}!{c.coordinate}" for ws in wb for row in ws.iter_rows()
                for c in row if isinstance(c.value, str) and c.value.startswith("=")}
    finally:
        wb.close()


@pytest.mark.parametrize("engine", ["excel", "", None, 1, True])
def test_unknown_engine_is_refused(built, engine):
    with pytest.raises(ValueError):
        cwc.evaluate(built[1], engine=engine)


@pytest.mark.parametrize("rel", ["nan", "inf", "-1e-9"])
def test_bad_tolerance_is_refused(built, rel):
    with pytest.raises(SystemExit):
        cwc.main([str(built[1]), str(built[1]), f"--rel={rel}"])


@needs_soffice
def test_libreoffice_engine_matches_the_module_and_formulas(built):
    pytest.importorskip("formulas")
    res, out = built
    lo = cwc.evaluate(out, engine="libreoffice")
    fx = cwc.evaluate(out, engine="formulas")
    cells = _formula_cells(out)
    assert len(cells) == 201 and cells <= set(lo) and cells <= set(fx)
    differ = [k for k in sorted(cells) if not cwc.same(cwc.blank(lo[k]), cwc.blank(fx[k]), 1e-9)]
    assert differ == []
    for i, r in enumerate(res.methods, start=2):           # first to last method row
        assert lo[f"METHODS!J{i}"] == pytest.approx(r.design_energy_knm, rel=1e-12), r.method


@needs_soffice
def test_libreoffice_engine_in_the_comparer(built, tmp_path, capsys):
    _, out = built
    assert cwc.main([str(out), str(out), "--engine", "libreoffice"]) == 0
    assert "changed 0; missing 0" in capsys.readouterr().out
    moved = tmp_path / "moved.xlsx"
    wb = openpyxl.load_workbook(out)
    sheet, ref = list(wb.defined_names["M"].destinations)[0]
    cell = wb[sheet][ref.replace("$", "")]
    cell.value = 1.1 * cell.value                           # a 10 % heavier ship
    wb.save(moved)
    wb.close()
    assert cwc.main([str(out), str(moved), "--engine", "libreoffice"]) == 1
    text = capsys.readouterr().out
    assert "CHANGED METHODS!J2" in text and "#N/A" not in text
