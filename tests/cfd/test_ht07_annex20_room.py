"""HT-07 Annex 20 room: the cases are written from the YAML, and the stored results support the note.

No solver runs here, and the measured data is not needed.
"""
from __future__ import annotations

import importlib
import json
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
ht07 = importlib.import_module("ht07_annex20_room")
CFG = ht07.load()
RESULTS = json.loads((ht07.DOC / "results.json").read_text(encoding="utf-8"))


@pytest.mark.parametrize("model", list(CFG["models"]))
@pytest.mark.parametrize("grid", list(CFG["refinement"]))
def test_mesh_matches_the_run(model, grid):
    body, cells = ht07.mesh_dict(CFG, CFG["models"][model]["mesh"], CFG["refinement"][grid])
    assert body["blocks"].count("hex") == 3
    run = RESULTS["runs"].get(f"{model}/{grid}")
    if run:
        assert run["manifest"]["cells"] == cells


def test_sections_fill_the_room():
    for mesh in CFG["meshes"].values():
        assert sum(p[0] for p in mesh["x"]) == pytest.approx(CFG["geometry_m"]["length"])
        assert sum(p[0] for p in mesh["y"]) == pytest.approx(CFG["geometry_m"]["height"])


def test_inlet_follows_the_specification(tmp_path):
    ht07.build(tmp_path, CFG, "k-epsilon", "coarse")
    setup = json.loads((tmp_path / "case_setup.json").read_text())
    assert setup["k0"] == pytest.approx(1.5 * (0.04 * 0.455) ** 2)  # Nielsen (1990), eq 5
    assert setup["epsilon0"] == pytest.approx(setup["k0"] ** 1.5 / 0.0168)  # eqs 6 and 7
    inlet, air = CFG["inlet"], CFG["air"]
    assert inlet["velocity_m_s"] * CFG["geometry_m"]["inlet_slot"] / air["nu"] == pytest.approx(5000, rel=0.002)
    assert "value (0 0 0);" in (tmp_path / "constant/g").read_text()


def test_reynolds_stress_starts_isotropic_from_k(tmp_path):
    source, case = tmp_path / "source", tmp_path / "case"
    ht07.build(source, CFG, "k-epsilon", "coarse")
    ht07.build(case, CFG, "Reynolds-stress", "coarse")
    last = source / "8000"
    last.mkdir()
    for name in ("U", "p", "p_rgh", "epsilon", "nut", "alphat", "T"):
        (last / name).write_text((source / "0" / name).read_text())
    (last / "k").write_text("internalField   nonuniform List<scalar>\n2\n(\n0.3\n0.6\n)\n;\n")
    ht07.warm_start(case, source, True)
    stress = (case / "0/R").read_text()
    assert "(0.2 0 0 0.2 0 0.2)\n(0.4 0 0 0.4 0 0.4)" in stress and "boundaryField" in stress


def test_warm_start_refuses_another_mesh(tmp_path):
    ht07.build(tmp_path / "a", CFG, "k-epsilon", "coarse")
    ht07.build(tmp_path / "b", CFG, "realizable", "medium")
    with pytest.raises(ValueError, match="another mesh"):
        ht07.warm_start(tmp_path / "b", tmp_path / "a", False)


def test_compare_counts_points_in_the_band():
    prof = {"s": [0.0, 1.0], "u": [0.0, 1.0], "rms": [0.1, 0.1]}
    out = ht07.compare(prof, [(0.5, 0.45, 0.1), (0.5, 0.7, 0.1)], 10.0)
    assert out["within_band_pct"] == 50 and out["max_abs_error_pct_u0"] == pytest.approx(20)


def test_note_quotes_the_stored_results():
    note = (ht07.DOC / "README.md").read_text(encoding="utf-8")
    for run in RESULTS["runs"].values():
        assert f"{run['manifest']['cells']:,}".replace(",", " ") in note
        assert f"{run['two_sections_within_band_pct']:.0f} %" in note
    passed = {k.split("/")[0] for k, v in RESULTS["runs"].items()
              if v["two_sections_within_band_pct"] >= CFG["pass"]["share_of_points_pct"]}
    assert passed == {"k-epsilon"}
