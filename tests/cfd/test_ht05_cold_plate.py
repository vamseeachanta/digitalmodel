"""HT-05 cold plate: the case is written from its YAML; the stored four-grid record agrees with it.

No solver runs here.
"""
from __future__ import annotations

import importlib
import json
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
ht05 = importlib.import_module("ht05_cold_plate")
CFG = ht05.load()
MESHED = {"coarse": 240180, "medium": 809490, "fine": 2644065,  # cells counted by checkMesh, all regions
          "extra_fine": 8053500}


def cell_count(grid: str) -> int:
    """Cells of all four regions, counted by hand from the geometry.

    The builder opens its boxes by 1e-4 mm; since the die edge lies on a grid line, no cell straddles it.
    """
    n, g = CFG["grids"][grid], CFG["geometry_mm"]
    strips, layers = ht05.strips(CFG, n), ht05.layers(CFG, n)
    full = n["x"] * sum(s[3] for s in strips) * (n["base"] + n["height"])
    dx = g["length"] / n["x"]
    x0, x1 = (g["length"] - g["die"][0]) / 2, (g["length"] + g["die"][0]) / 2
    along = sum(x0 < (i + 0.5) * dx < x1 for i in range(n["x"]))
    across = sum(y0 + (j + 0.5) * (y1 - y0) / c < g["die"][1] / 2 + 1e-4 for y0, y1, _, c in strips for j in range(c))
    return full + along * across * (layers[0][2] + layers[1][2])


@pytest.mark.parametrize("grid", list(CFG["grids"]))
def test_cell_count_matches_checkmesh(grid):
    assert cell_count(grid) == MESHED[grid]


def test_half_plate_geometry():
    strips = ht05.strips(CFG, CFG["grids"]["coarse"])
    assert strips[0][0] == 0 and strips[-1][1] == pytest.approx(20.0)
    # a channel cut by the die edge is two strips; count channels, not strips
    assert sum(s[2] == "channel" and p[2] != "channel" for p, s in zip(strips, strips[1:])) == 20
    assert all(a[1] == pytest.approx(b[0]) for a, b in zip(strips, strips[1:]))


@pytest.mark.parametrize("grid", list(CFG["grids"]))
def test_die_edge_lies_on_a_grid_line(grid):
    """The half die is 15.500 mm wide on every grid (the fine grid once cut a cell in half: 15.533 mm)."""
    edge = CFG["geometry_mm"]["die"][1] / 2
    lines = {round(y, 9) for s in ht05.strips(CFG, CFG["grids"][grid]) for y in s[:2]}
    assert round(edge, 9) in lines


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


cf = importlib.import_module("ht05_closed_form")


def test_closed_form_matches_shah_and_london():
    """The series and the converged FV stencil reproduce the textbook duct values (aspect ratio 0.2)."""
    assert cf.series_f_re(0.2) == pytest.approx(19.07, abs=0.01)
    assert cf.fv_nu_h1(0.6, 3.0, 20, 100) == pytest.approx(cf.nu_h1_polynomial(0.2), rel=4e-3)
    assert cf.fv_ratio(0.6, 3.0, 20, 100) == pytest.approx(1.0, abs=6e-3)


def test_coarse_grid_deficit_is_the_stencil():
    """Four cells across the channel: friction 12.9 % low and Nusselt number 6.5 % high, developed flow."""
    n = CFG["grids"]["coarse"]
    assert 100 * (1 / cf.fv_ratio(0.6, 3.0, n["channel"], n["height"]) - 1) == pytest.approx(-12.92, abs=0.01)
    nu = cf.fv_nu_h1(0.6, 3.0, n["channel"], n["height"])
    assert 100 * (nu / cf.nu_h1_polynomial(0.2) - 1) == pytest.approx(6.48, abs=0.01)


def test_stored_record_matches_meshes_and_verdict():
    """results.json holds the four grids meshed here, and its verdict follows its own numbers."""
    rec = json.loads((ht05.DOC / "results.json").read_text(encoding="utf-8"))
    assert {g: r["manifest"]["cells"] for g, r in rec["grids"].items()} == {g: MESHED[g] for g in rec["grids"]}
    unc = rec["grid_study"]["r_junction_to_inlet"]["uncertainty_pct"]
    fine = rec["grids"][ht05.study_grids(rec["grids"])[-1]]
    assert rec["checks_on_fine_grid"] == {
        "grid_uncertainty_resistance": unc <= CFG["pass"]["grid_uncertainty_resistance_pct"],
        "pressure_drop": abs(fine["pressure_drop_error_pct"]) <= CFG["pass"]["pressure_drop_pct"],
        "heat_balance": fine["heat_balance_pct"] <= CFG["pass"]["heat_balance_pct"]}


def test_extra_fine_refines_fine_by_one_ratio():
    """Every count of the fourth grid is the fine count times 13/9, to the nearest whole cell."""
    fine, extra = CFG["grids"]["fine"], CFG["grids"]["extra_fine"]
    assert all(extra[k] == round(fine[k] * 13 / 9) for k in fine)


def test_extra_fine_closed_form():
    """13 x 39 cells: developed friction 1.44 % low and Nusselt number 0.90 % high, half the fine-grid errors."""
    n = CFG["grids"]["extra_fine"]
    assert 100 * (1 / cf.fv_ratio(0.6, 3.0, n["channel"], n["height"]) - 1) == pytest.approx(-1.444, abs=0.01)
    nu = cf.fv_nu_h1(0.6, 3.0, n["channel"], n["height"])
    assert 100 * (nu / cf.nu_h1_polynomial(0.2) - 1) == pytest.approx(0.900, abs=0.01)


def test_study_uses_the_three_finest_grids():
    runs = {g: {"manifest": {"cells": c}} for g, c in MESHED.items()}
    assert ht05.study_grids(runs) == ["medium", "fine", "extra_fine"]
    del runs["extra_fine"]
    assert ht05.study_grids(runs) == ["coarse", "medium", "fine"]


def test_write_interval_from_yaml(tmp_path):
    ht05.build(tmp_path, CFG, "extra_fine")
    text = (tmp_path / "system/controlDict").read_text()
    assert f"writeInterval {CFG['write_interval']};" in text and "purgeWrite 1;" in text


def test_stored_study_reproduces_from_the_grids():
    """The stored grid study is htlib.gci on the three finest stored grids; HT-05 passes on them."""
    rec = json.loads((ht05.DOC / "results.json").read_text(encoding="utf-8"))
    names = ht05.study_grids(rec["grids"])
    assert rec["study_grids"] == names == ["medium", "fine", "extra_fine"]
    cells = [rec["grids"][g]["manifest"]["cells"] for g in names]
    again = ht05.ht.gci(cells, [rec["grids"][g]["r_junction_to_inlet_k_w"] for g in names])
    stored = rec["grid_study"]["r_junction_to_inlet"]
    assert stored["status"] == again["status"] == "monotone"
    assert stored["observed_order"] == pytest.approx(again["observed_order"], rel=1e-3)  # stored to six digits
    assert stored["uncertainty_pct"] == pytest.approx(again["uncertainty_pct"], rel=1e-3)
    assert stored["uncertainty_pct"] == pytest.approx(0.502, abs=0.001)  # limit 2 %
    assert all(rec["checks_on_fine_grid"].values())


def test_duct_numeric_domains():
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "invalid", 0, -1):
        for fn, args in ((cf.series_f_re, [0.2, 5]), (cf.nu_h1_polynomial, [0.2]),
                         (cf.exact_mean, [1, 2, 5]), (cf.fv_matrix, [1, 2, 2, 3]),
                         (cf.fv_ratio, [1, 2, 2, 3]), (cf.fv_nu_h1, [1, 2, 2, 3])):
            for i in range(len(args)):
                with pytest.raises((TypeError, ValueError)):
                    fn(*args[:i], bad, *args[i + 1:])
        with pytest.raises((TypeError, ValueError)):
            ht05.study_grids({"fine": {"manifest": {"cells": bad}}})
        for group, key in (("geometry_mm", "channel_width"), ("geometry_mm", "fin_height"),
                           ("geometry_mm", "length"), ("geometry_mm", "channels"),
                           ("water", "rho"), ("water", "mu")):
            with pytest.raises((TypeError, ValueError)):
                ht05.friction({**CFG, group: {**CFG[group], key: bad}})
        with pytest.raises((TypeError, ValueError)):
            ht05.friction({**CFG, "flow_l_min": bad})
    for fn in (cf.series_f_re, cf.nu_h1_polynomial):
        with pytest.raises(ValueError):
            fn(1.1)
    assert cf.series_f_re(1, np.int32(200)) == pytest.approx(14.22708, abs=1e-5)
    assert cf.fv_ratio(1, 1, np.int32(1), np.int32(1)) == pytest.approx(0.125 / cf.exact_mean(1, 1))


def test_split_at_validates_numeric_fields():
    part = (0, 1, "channel", np.int32(9))
    for bad in (np.nan, np.inf, True, np.bool_(False), np.ma.masked, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "bad"):
        with pytest.raises((TypeError, ValueError)):
            ht05.split_at([part], bad)
        for i in (0, 1, 3):
            with pytest.raises((TypeError, ValueError)):
                ht05.split_at([(*part[:i], bad, *part[i + 1:])], 0.5)
    assert ht05.split_at([part], 0.5) == [(0, 0.5, "channel", 5), (0.5, 1, "channel", 5)]
    assert ht05.split_at([part], 1) == [part]
    assert ht05.split_at([], 0) == []


def test_combined_pressure_reference(capsys):
    cf.main()
    computed = json.loads(capsys.readouterr().out)
    stored = json.loads((ht05.DOC / "closed_form.json").read_text())
    for name, grid in computed["grids"].items():
        expected = 100 * (grid["expected_dp_pa"] / computed["dp_with_entrance_pa"] - 1)
        assert grid["expected_error_with_entrance_pct"] == pytest.approx(expected)
        assert stored["grids"][name]["expected_error_with_entrance_pct"] == pytest.approx(expected)


def test_plot_rejects_incomplete_record(tmp_path):
    rec = json.loads((ht05.DOC / "results.json").read_text())
    for run in rec["grids"].values():
        run["resistance_parts_k_w"]["copper_base_and_fins"] = np.nan
    with pytest.raises(ValueError, match="copper_base_and_fins"):
        ht05.plot(CFG, rec, tmp_path)
    assert not (tmp_path / "grid_study.png").exists()
