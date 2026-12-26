"""LibreOffice as a second formula engine for the fender check workbook.

Pilot: scripts/oss_pilots/libreoffice_recalc_crosscheck.py
(docs/oss-landscape/units-reports-export.md). Tests that need LibreOffice
skip when ``soffice`` is not on PATH; the engine comparison also skips
without the optional ``formulas`` package.
"""

import importlib.util
import re
import shutil
import sys
import zipfile
from pathlib import Path

import numpy as np
import pytest

_PILOT = (Path(__file__).resolve().parents[2] / "scripts" / "oss_pilots"
          / "libreoffice_recalc_crosscheck.py")
_spec = importlib.util.spec_from_file_location("libreoffice_recalc_crosscheck", _PILOT)
pilot = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = pilot
_spec.loader.exec_module(pilot)

openpyxl = pytest.importorskip("openpyxl")
needs_soffice = pytest.mark.skipif(not (shutil.which("soffice") or shutil.which("libreoffice")),
                                   reason="LibreOffice (soffice) not on PATH")


def test_compare_counts_numbers_text_and_errors():
    lo = {"S!A1": 1.0, "S!A2": "", "S!A3": None, "S!A4": "#N/A", "S!A5": 2.0, "S!A6": "x"}
    ref = {"S!A1": 1.0 + 1e-12, "S!A2": "", "S!A3": "", "S!A4": "#N/A", "S!A5": 2.5, "S!A6": "x"}
    a = pilot.compare(lo, ref)
    assert (a.cells, a.numeric_equal, a.text_equal, a.both_error) == (6, 1, 3, 1)
    assert a.disagree == [("S!A5", "2.0", "2.5")]


def test_recalculate_refuses_missing_workbook(tmp_path):
    with pytest.raises(FileNotFoundError):
        pilot.recalculate(tmp_path / "absent.xlsx", tmp_path, soffice="soffice")


def _stale(src: Path, dst: Path) -> Path:
    """Copy ``src`` with the cached value of C1 (=A1+B1, 5) replaced by 99."""
    with zipfile.ZipFile(src) as zin, zipfile.ZipFile(dst, "w") as zout:
        for member in zin.infolist():
            payload = zin.read(member.filename)
            if member.filename == "xl/worksheets/sheet1.xml":
                payload, n = re.subn(rb'(<c r="C1"[^>]*><f[^>]*>A1\+B1</f><v>)5(</v>)',
                                     rb"\g<1>99\g<2>", payload)
                assert n == 1
            zout.writestr(member, payload)
    return dst


@needs_soffice
def test_forced_profile_recomputes_a_stale_cache(tmp_path):
    """2 + 3 = 5; the file claims 99. Only the forced profile recomputes."""
    book = tmp_path / "a.xlsx"
    wb = openpyxl.Workbook()
    wb.active.append([2, 3, "=A1+B1"])
    wb.save(book)
    cached = pilot.recalculate(book, tmp_path / "cached")          # writes the cache 5
    stale = _stale(cached, tmp_path / "stale.xlsx")
    assert pilot.cached_values(stale) == {"SHEET!C1": 99}
    default = pilot.recalculate(stale, tmp_path / "default", force=False)
    forced = pilot.recalculate(stale, tmp_path / "forced")
    assert pilot.cached_values(default) == {"SHEET!C1": 99}
    assert pilot.cached_values(forced) == {"SHEET!C1": 5}


@needs_soffice
def test_fender_workbook_two_engines_and_hand_case(tmp_path):
    pytest.importorskip("yaml")
    pytest.importorskip("formulas")
    cases = pilot.build_cases(tmp_path)
    book, methods, _ = cases["generic"]
    lo = pilot.cached_values(pilot.recalculate(book, tmp_path / "lo"))
    assert len(lo) == 201                                           # every formula cell kept
    agree = pilot.compare(lo, pilot.formulas_values(book))
    assert agree.cells == 201 and agree.disagree == []
    for i, m in enumerate(methods, start=2):
        assert lo[f"METHODS!J{i}"] == pytest.approx(m.design_energy_knm, rel=1e-12)
    # UFC 4-152-01 Eq. 5-2 hand case (test_workbook): Cm 3.8755, 823.7 kNm
    ufc_book, methods, _ = cases["ufc_hand"]
    lo = pilot.cached_values(pilot.recalculate(ufc_book, tmp_path / "lo"))
    row = 2 + [r.method for r in methods].index("ufc")
    assert lo[f"METHODS!C{row}"] == pytest.approx(3.87552, abs=5e-5)
    assert lo[f"METHODS!J{row}"] == pytest.approx(823.7, abs=0.05)
    # a refused displacement reaches every design energy as #N/A
    refused, methods, _ = cases["refused"]
    lo = pilot.cached_values(pilot.recalculate(refused, tmp_path / "lo"))
    assert all(lo[f"METHODS!J{i}"] == "#N/A" for i in range(2, len(methods) + 2))


def test_compare_needs_the_same_error_code():
    """#N/A against #DIV/0! is a disagreement, not two errors that agree."""
    a = pilot.compare({"S!A1": "#N/A", "S!A2": "#N/A"}, {"S!A1": "#DIV/0!", "S!A2": "#N/A"})
    assert (a.cells, a.both_error) == (2, 1)
    assert a.disagree == [("S!A1", "'#N/A'", "'#DIV/0!'")]


def test_compare_lists_cells_the_reference_did_not_evaluate():
    full = pilot.compare({"S!A1": 1.0}, {"S!A1": 1.0})
    assert (full.missing, full.coverage) == ([], "complete")
    a = pilot.compare({"S!A1": 1.0, "S!A2": 2.0, "S!B9": "#N/A"}, {"S!A1": 1.0})
    assert a.cells == 1 and a.missing == ["S!A2", "S!B9"]
    assert a.coverage == "not established"


@pytest.mark.parametrize("rel", [True, np.bool_(False), float("nan"), float("inf"), -1e-9, None,
                                 "1e-9", 1j])
def test_compare_refuses_a_bad_tolerance(rel):
    with pytest.raises((TypeError, ValueError)):
        pilot.compare({"S!A1": 1.0}, {"S!A1": 1.0}, rel=rel)


@pytest.mark.parametrize("rel", [0, 0.0, np.int32(0), np.float64(1e-9)])
def test_compare_accepts_a_tolerance_on_the_limit(rel):
    assert pilot.compare({"S!A1": 0.1 * 3}, {"S!A1": 0.1 * 3}, rel=rel).numeric_equal == 1
