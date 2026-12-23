"""HT-06 generator and record: geometry, porous coefficients and the committed comparison (no solver needed)."""

import importlib.util
import json
import sys
from pathlib import Path

import pytest

CASE = Path(__file__).resolve().parents[2] / "docs/domains/cfd/runs/ht-06-production-cold-plate"


def load():
    sys.path.insert(0, str(CASE))
    spec = importlib.util.spec_from_file_location("ht06_make_case", CASE / "make_case.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_geometry_and_cells():
    m = load()
    ys, kinds = m.strips()
    assert kinds.count("channel") == 40 and kinds.count("fin") == 40       # 79 channels in the whole plate
    assert ys[-1] == pytest.approx(19.85e-3)
    for name in ("port_half_y", "heater_half_y"):                         # edges sit on fin faces
        assert min(abs(y - m.G[name]) for y in ys) < 1e-12
    counts = {g: sum(m.resolved_lattice(g).counts().values()) for g in ("coarse", "medium", "fine")}
    assert counts == {"coarse": 277984, "medium": 938196, "fine": 2223872}


def test_porous_coefficients():
    t = load().channel_flow(1.5)
    assert t["porosity"] == pytest.approx(0.6)
    assert t["reynolds"] == pytest.approx(254.4, rel=1e-3)
    assert t["f_re"] == pytest.approx(21.18, rel=1e-3)
    assert t["darcy_d_m2"][0] == pytest.approx(2 * t["f_re"] / (0.6 * t["dh_m"] ** 2))
    assert t["darcy_d_m2"][1] == pytest.approx(10 * t["darcy_d_m2"][0])
    assert t["fin_kappa_w_mk"][0] == pytest.approx(156.0)
    assert t["area_density_m"] == pytest.approx(4200.0)


def test_porous_case_files(tmp_path):
    m = load()
    m.write(tmp_path, "porous", "coarse", 1.5, 10, 4)
    fins_t = (tmp_path / "0.orig/fins/T").read_text(encoding="utf-8")
    assert "kappaMethod function" in fins_t and "kappaValue constant 156" in fins_t
    opts = (tmp_path / "constant/water/fvOptions").read_text(encoding="utf-8")
    assert "semiImplicit true" in opts and "DarcyForchheimer" in opts


def test_record():
    r = json.loads((CASE / "results.json").read_text(encoding="utf-8"))
    assert len(r["runs"]) == 18 and all(x["finished"] for x in r["runs"])
    assert r["all_three_flows"] and r["pass"]["r_heater_mean_k_w"]
    for c in r["porous_against_resolved"]:
        assert c["resolved_grid"] == c["porous_grid"] == "fine"
        assert abs(c["r_heater_mean_k_w_error_pct"]) < 1.0
    for x in r["runs"]:
        if x["model"] == "resolved":
            assert x["heat_through_wetted_walls_w_half"] == pytest.approx(500.0, rel=1e-3)
