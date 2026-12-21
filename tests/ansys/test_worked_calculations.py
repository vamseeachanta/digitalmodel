# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Worked ansys calculation examples: committed output equals a fresh run."""

from __future__ import annotations

import importlib.util
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2] / "examples" / "ansys" / "worked-calculations"
FOLDERS = ["pressure_vessel_design", "multi_load_case", "thickness_sweep"]


def _run(folder: str, out: Path) -> None:
    spec = importlib.util.spec_from_file_location(f"wc_{folder}", ROOT / folder / "run.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    module.main(["--out", str(out)])


def _files(base: Path) -> dict[str, bytes]:
    return {p.relative_to(base).as_posix(): p.read_bytes() for p in base.rglob("*") if p.is_file()}


@pytest.mark.parametrize("folder", FOLDERS)
def test_committed_output_matches_fresh_run(folder, tmp_path):
    _run(folder, tmp_path)
    fresh = _files(tmp_path)
    committed = _files(ROOT / folder / "output")
    assert fresh.keys() == committed.keys()
    for name, data in fresh.items():
        assert data == committed[name], name
        assert b"\r" not in data, name
        assert b":\\" not in data and b"/home/" not in data, name


def test_design_numbers(tmp_path):
    _run("pressure_vessel_design", tmp_path)
    text = (tmp_path / "design_summary.txt").read_text(encoding="utf-8")
    # Shell: 10*750/(138-6) = 7500/132 = 56.818; +3 = 59.818.
    assert "shell t required          56.818 mm" in text
    assert "shell t with allowance    59.818 mm" in text
    # Head 2:1, K = (2+4)/6 = 1: 10*1500/(276-2) = 15000/274 = 54.745; +3 = 57.745.
    assert "2:1 head t required       54.745 mm" in text
    assert "2:1 head t with allowance 57.745 mm" in text
    # MAWP: 138*57/(750+0.6*57) = 7866/784.2 = 10.0306.
    assert "MAWP of chosen wall       10.0306 MPa" in text
    # Hydrotest: 1.3*10 = 13.
    assert "hydrotest pressure        13.00 MPa" in text
    # 6 in nozzle: bore d = 168.3-2*10.97 = 146.36; required = 146.36*56.818 = 8315.9;
    # shell excess = (57-56.818)*146.36 = 26.6; nozzle excess = 2*(7.97-5.544)*79.9 = 387.7;
    # available = 414.4 < required, so not adequate.
    assert "area required   8315.9 mm2" in text
    assert "area available  414.4 mm2" in text
    assert "adequate        False" in text
    deck = (tmp_path / "pv_hydrotest.inp").read_text(encoding="utf-8")
    assert "SFL,ALL,PRES,13.0" in deck
    # The test is at ambient temperature, so no operating temperature is applied.
    assert "BFUNIF" not in deck
    assert "BFUNIF,TEMP,200.0" in (tmp_path / "pv_design.inp").read_text(encoding="utf-8")


def test_load_case_numbers(tmp_path):
    _run("multi_load_case", tmp_path)
    text = (tmp_path / "comparison.md").read_text(encoding="utf-8")
    # Operating 8 MPa, ri=750, ro=810: ro^2=656100, ri^2=562500, diff=93600.
    # Lame hoop = 8*1218600/93600 = 104.15; axial = 8*562500/93600 = 48.08;
    # UG-27 form = 8*(750+0.6*57)/57 = 8*784.2/57 = 110.06; /138 = 0.798.
    assert "| Operating | 8.00 | 200 | 138.0 | 104.15 | 48.08 | 110.06 | 0.798 |" in text
    # Hydrotest 13 MPa, allowable 260/1.5 = 173.3; UG-27 form = 13*784.2/57 = 178.85.
    assert "| Hydrotest | 13.00 | 25 | 173.3 |" in text
    assert "| 178.85 | 1.032 |" in text
    # Shutdown has zero pressure, so zero stress.
    assert "| Shutdown | 0.00 | 25 | 138.0 | 0.00 | 0.00 | 0.00 | 0.000 |" in text
    # Emergency 11 MPa: 11*784.2/57 = 151.34; /138 = 1.097.
    assert "| 151.34 | 1.097 |" in text
    assert "NO FEA results" in text
    assert len(list((tmp_path / "cases").glob("*/pv.inp"))) == 4


def test_sweep_numbers(tmp_path):
    _run("thickness_sweep", tmp_path)
    rows = (tmp_path / "mawp_vs_thickness.csv").read_text(encoding="utf-8").splitlines()
    assert [r.split(",")[0] for r in rows[1:]] == ["20", "30", "40", "50", "60", "70", "80"]
    # 20 mm: 138*17/(750+0.6*17) = 2346/760.2 = 3.0860.
    assert rows[1] == "20,17.0,3.0860,30.86"
    # 60 mm: 138*57/784.2 = 10.0306.
    assert rows[5] == "60,57.0,10.0306,100.31"
    # 80 mm: 138*77/(750+46.2) = 10626/796.2 = 13.3459.
    assert rows[7] == "80,77.0,13.3459,133.46"
    assert len(list((tmp_path / "decks").glob("*.inp"))) == 7
