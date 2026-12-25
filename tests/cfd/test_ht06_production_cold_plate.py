"""HT-06 generator and record: geometry, porous coefficients and the committed comparison (no solver needed)."""

import importlib.util
import json
import sys
from pathlib import Path

import numpy as np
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
    assert r["all_three_flows"] and r["pass"]["r_heater_mean_k_w"] is True
    assert r["pass"]["dp_ports_pa"] is None                                 # GCI 9 to 18 % straddles the 5 % limit
    for c in r["porous_against_resolved"]:
        assert c["resolved_grid"] == c["porous_grid"] == "fine"
        assert abs(c["r_heater_mean_k_w_error_pct"]) < 1.0
    for x in r["runs"]:
        if x["model"] == "resolved":
            assert x["heat_through_wetted_walls_w_half"] == pytest.approx(500.0, rel=1e-3)


def load_reduce():
    load()
    spec = importlib.util.spec_from_file_location("ht06_reduce", CASE / "reduce.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _cmp(q, e_r, e_dp):
    return {"flow_l_min": q, "r_heater_mean_k_w_error_pct": e_r, "dp_ports_pa_error_pct": e_dp}


def _grid(u_r, u_dp, flows=(1.0, 1.5, 2.0)):
    return {"resolved": {str(q): {"r_heater_mean_k_w": {"gci_fine_pct": u_r},
                                  "dp_ports_pa": {"state": "no order", "half_range_pct": u_dp}} for q in flows}}


def test_verdict_needs_every_flow():
    rd = load_reduce()
    flows = [1.0, 1.5, 2.0]
    assert rd.judge([], _grid(0.1, 0.1), flows, 5.0)[0] == {"r_heater_mean_k_w": None, "dp_ports_pa": None}
    one = [_cmp(1.5, 0.1, 0.1)]
    assert rd.judge(one, _grid(0.1, 0.1), flows, 5.0)[0] == {"r_heater_mean_k_w": None, "dp_ports_pa": None}


def test_verdict_counts_grid_uncertainty():
    rd = load_reduce()
    flows = [1.0, 1.5, 2.0]
    three = [_cmp(q, -0.7, 4.16) for q in flows]
    v, basis = rd.judge(three, _grid(0.003, 8.56), flows, 5.0)
    assert v == {"r_heater_mean_k_w": True, "dp_ports_pa": None}
    assert "straddles" in basis["dp_ports_pa"]
    v, _ = rd.judge([_cmp(q, 6.0, 5.6) for q in flows], _grid(0.5, 0.5), flows, 5.0)
    assert v == {"r_heater_mean_k_w": False, "dp_ports_pa": False}
    v, _ = rd.judge([_cmp(q, 4.5, 5.0000001) for q in flows], _grid(0.5, 0.0), flows, 5.0)
    assert v == {"r_heater_mean_k_w": True, "dp_ports_pa": False}           # 4.5 + 0.5 = 5.0 is within the limit


def test_verdict_unusual_inputs():
    rd = load_reduce()
    flows = [1.0, 1.5, 2.0]
    nan = float("nan")
    v, _ = rd.judge([_cmp(q, nan, 1.0) for q in flows], _grid(0.1, 0.1), flows, 5.0)
    assert v == {"r_heater_mean_k_w": None, "dp_ports_pa": True}
    v, _ = rd.judge([_cmp(q, 1.0, 1.0) for q in flows], {"resolved": {}}, flows, 5.0)   # no grid study at all
    assert v == {"r_heater_mean_k_w": None, "dp_ports_pa": None}
    ints = [np.int32(1), np.int32(2)]                                       # NumPy integer flows match 1.0 / 2.0
    v, _ = rd.judge([_cmp(1.0, 1.0, 1.0), _cmp(2.0, 1.0, 1.0)], _grid(0.1, 0.1, (1.0, 2.0)), ints, 5.0)
    assert v == {"r_heater_mean_k_w": True, "dp_ports_pa": True}


def test_nan_on_any_grid_is_not_established():
    rd = load_reduce()
    for pos in range(3):
        vals = [1080.0, 1081.0, 1082.0]
        vals[pos] = float("nan")
        runs = [{"model": "resolved", "grid": g, "flow_l_min": 1.0, "x": v} for g, v in zip(rd.GRIDS, vals)]
        s = rd.study(runs, "resolved", 1.0, "x")
        assert not np.isfinite(rd.uncertainty_pct(s)), pos                # max/min skip a medium NaN
    flows = [1.0, 1.5, 2.0]
    grid = _grid(0.1, 0.1)
    for q in flows:                                                       # finite U but NaN reference values
        grid["resolved"][str(q)]["dp_ports_pa"]["values"] = [1080.0, float("nan"), 1082.0]
    v, basis = rd.judge([_cmp(q, 1.0, 3.0) for q in flows], grid, flows, 5.0)
    assert v == {"r_heater_mean_k_w": True, "dp_ports_pa": None}
    assert "not finite" in basis["dp_ports_pa"]


def test_negative_uncertainty_is_refused():
    rd = load_reduce()
    flows = [1.0, 1.5, 2.0]
    v, _ = rd.judge([_cmp(q, 5.5, 1.0) for q in flows], _grid(-1.0, 0.1), flows, 5.0)
    assert v == {"r_heater_mean_k_w": None, "dp_ports_pa": True}          # 5.5 + (-1) would pass
