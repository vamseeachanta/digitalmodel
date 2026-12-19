"""HT-05 cold plate: the case is written from its YAML, and the stored results support the note.

No solver runs here.
"""
from __future__ import annotations

import importlib
import json
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
ht05 = importlib.import_module("ht05_cold_plate")
CFG = ht05.load()
RESULTS = json.loads((ht05.DOC / "results.json").read_text(encoding="utf-8"))


def cell_count(grid: str) -> int:
    """Cells of all four regions, counted by hand from the geometry."""
    n, g = CFG["grids"][grid], CFG["geometry_mm"]
    strips, layers = ht05.strips(CFG, n), ht05.layers(CFG, n)
    full = n["x"] * sum(s[3] for s in strips) * (n["base"] + n["height"])
    dx = g["length"] / n["x"]
    x0, x1 = (g["length"] - g["die"][0]) / 2, (g["length"] + g["die"][0]) / 2
    along = sum(x0 < (i + 0.5) * dx < x1 for i in range(n["x"]))
    across = sum(y0 + (j + 0.5) * (y1 - y0) / c < g["die"][1] / 2 for y0, y1, _, c in strips for j in range(c))
    return full + along * across * (layers[0][2] + layers[1][2])


@pytest.mark.parametrize("grid", list(CFG["grids"]))
def test_mesh_matches_the_run(grid):
    assert RESULTS["grids"][grid]["manifest"]["cells"] == cell_count(grid)


def test_half_plate_geometry():
    strips = ht05.strips(CFG, CFG["grids"]["coarse"])
    assert strips[0][0] == 0 and strips[-1][1] == pytest.approx(20.0)
    assert sum(s[2] == "channel" for s in strips) == 20
    assert all(a[1] == pytest.approx(b[0]) for a, b in zip(strips, strips[1:]))


def test_friction_against_textbook_values():
    out = ht05.friction(CFG)
    assert out["f_re"] == pytest.approx(19.07, abs=0.01)  # Shah and London, aspect ratio 0.2
    assert out["reynolds"] == pytest.approx(460.6, abs=0.5)
    assert out["dp_with_entrance_pa"] == pytest.approx(556.2, abs=0.5)


def test_heat_enters_the_die_only(tmp_path):
    ht05.build(tmp_path, CFG, "coarse")
    assert "Q constant 350.0;" in (tmp_path / "0.orig/die/T").read_text()
    for region in ("tim", "copper", "water"):
        assert "Q constant" not in (tmp_path / "0.orig" / region / "T").read_text()


def test_resistance_parts_add_up():
    for run in RESULTS["grids"].values():
        assert sum(run["resistance_parts_k_w"].values()) == pytest.approx(run["r_junction_to_inlet_k_w"], rel=1e-4)
        assert run["heat_balance_pct"] < CFG["pass"]["heat_balance_pct"]


def test_note_quotes_the_stored_results():
    note = (ht05.DOC / "README.md").read_text(encoding="utf-8")
    for run in RESULTS["grids"].values():
        assert f"{run['manifest']['cells']:,}".replace(",", " ") in note
        assert f"{run['pressure_drop_pa']:.0f}" in note and f"{run['r_junction_to_inlet_k_w']:.5f}" in note
