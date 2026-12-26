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
    return {"resolved": {str(q): {"r_heater_mean_k_w": {"gci_fine_pct": u_r, "values": [1., 1., 1.]},
                                  "dp_ports_pa": {"state": "no order", "half_range_pct": u_dp, "values": [1., 1., 1.]}} for q in flows}}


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


@pytest.mark.parametrize("value", [None, [], [1], [1, 2], [1, 2, 3, 4], [1, 2, True],
                                   [1, "2", 3], [0, 1, 2], [1, -1, 2], [1, None, 2]])
def test_verdict_requires_three_positive_grid_values(value):
    grid = _grid(.1, .1)
    grid["resolved"]["1.0"]["dp_ports_pa"]["values"] = value
    verdict, _ = load_reduce().judge([_cmp(1., 1., 1.)], grid, [1.], 5.)
    assert verdict == {"r_heater_mean_k_w": True, "dp_ports_pa": None}


@pytest.mark.parametrize("bad", [True, False, "1", None, [], float("inf"), 10**400])
def test_verdict_does_not_coerce_bad_inputs(bad):
    rd = load_reduce()
    for q, err, u, limit in [(bad, .1, .1, 5), (1., bad, .1, 5), (1., .1, bad, 5), (1., .1, .1, bad)]:
        verdict, _ = rd.judge([_cmp(q, err, err)], _grid(u, u), [1.], limit)
        assert all(v is None for v in verdict.values())


def test_verdict_rejects_duplicate_points_and_unmatched_grids():
    rd = load_reduce()
    point = _cmp(1., 0., 0.)
    for points in [[_cmp(1., 9., 9.), point], [dict(point, porous_grid="medium")]]:
        assert rd.judge(points, _grid(.1, .1), [1.], 5.)[0]["dp_ports_pa"] is None


def test_grid_study_cannot_mask_invalid_data():
    rd = load_reduce()
    for bad in [True, "1", None, -1, 0, float("inf")]:
        runs = [dict(model="resolved", grid=g, flow_l_min=1., x=x)
                for g, x in zip(rd.GRIDS, [1., bad, 1.])]
        assert not np.isfinite(rd.uncertainty_pct(rd.study(runs, "resolved", 1., "x")))


def test_rejudge_rejects_stale_comparison(tmp_path):
    path = tmp_path / "results.json"
    data = json.loads((CASE / path.name).read_text(encoding="utf-8"))
    data["porous_against_resolved"][0]["r_heater_mean_k_w_porous"] *= 2
    path.write_text(json.dumps(data), encoding="utf-8")
    assert load_reduce().rejudge(path)["r_heater_mean_k_w"] is None


def test_verdict_decimal_boundary():
    rd = load_reduce()
    # Exactly five percent from 105 / 100, and a lower uncertainty bound of five.
    err = 100 * (105 / 100 - 1)
    v, _ = rd.judge([_cmp(1., err, 5.15)], _grid(0., .15), [1.], 5.)
    assert v == {"r_heater_mean_k_w": True, "dp_ports_pa": None}


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, None, "1", [], 0, -1, 1e308, 10**400])
def test_case_rejects_bad_flow(bad):
    with pytest.raises(ValueError, match="flow"):
        load().channel_flow(bad)


def test_generator_rejects_invalid_controls_before_writing(tmp_path):
    m = load()
    for model, end, ranks in [(None, 10, 4), ("porous", 0, 4), ("resolved", 10, -1),
                              ("porous", True, 4), ("porous", 10, 10**100)]:
        with pytest.raises(ValueError):
            m.write(tmp_path, model, "coarse", 1., end, ranks)
    assert not list(tmp_path.iterdir())
    with pytest.raises(ValueError, match="budget"):
        m.solve(tmp_path, float("nan"))


def test_failed_mesh_stops_before_solver(tmp_path, monkeypatch):
    m = load()

    def foam(cmd, case, log):
        if cmd.startswith("checkMesh"):
            (case / log).write_text("cells: 42\nFailed 1 mesh checks.\n", encoding="utf-8")
        return 0.

    monkeypatch.setattr(m.of, "foam", foam)
    monkeypatch.setattr(sys, "argv", ["make_case.py", str(tmp_path), "--model", "resolved",
                                      "--grid", "coarse", "--flow", "1", "--run"])
    with pytest.raises(RuntimeError, match="checkMesh"):
        m.main()


def test_solver_error_at_last_write_is_not_finished(tmp_path, monkeypatch):
    from unittest.mock import MagicMock

    m = load()
    (tmp_path / "system").mkdir()
    (tmp_path / "system/controlDict").write_text("stopAt endTime;", encoding="utf-8")
    manifest = dict(end=500, chunks=[], ranks=4, wall_s={}, cells_total=277984)
    (tmp_path / "manifest.json").write_text(json.dumps(manifest), encoding="utf-8")
    steps = iter([0, 500])
    monkeypatch.setattr(m, "latest_step", lambda _: next(steps))
    process = MagicMock()
    process.__enter__.return_value.poll.return_value = 1
    process.__enter__.return_value.returncode = 1
    monkeypatch.setattr(m.subprocess, "Popen", lambda *args, **kwargs: process)
    assert m.solve(tmp_path, 540.)["finished"] is False


def test_monitor_needs_a_full_window(tmp_path):
    rd = load_reduce()
    folder = tmp_path / "postProcessing/copper/heater/0"
    folder.mkdir(parents=True)
    path = folder / "data.dat"
    path.write_text("500 300\n", encoding="utf-8")
    with pytest.raises(ValueError, match="heater"):
        rd.settled(tmp_path, "copper", "heater")
    path.write_text("".join(f"{i} {i}\n" for i in range(300, 501, 10)), encoding="utf-8")
    assert rd.settled(tmp_path, "copper", "heater") == (405., 190.)

def test_rejudge_keeps_the_case_limit(tmp_path):
    path = tmp_path / "results.json"
    data = json.loads((CASE / path.name).read_text(encoding="utf-8"))
    data["pass_limit_pct"] = 25.
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="pass_limit_pct"):
        load_reduce().rejudge(path)


def test_unusable_mid_plane_cannot_report_a_split(tmp_path):
    rd = load_reduce()
    folder = tmp_path / "postProcessing/split/500"
    folder.mkdir(parents=True)
    (folder / "U_mid.raw").write_text("0.02 0.001 0.003 0 0 0\n" * 2, encoding="utf-8")
    with pytest.raises(ValueError, match="mid-plane"):
        rd.flow_split(tmp_path, "porous", "fine")


def test_case_inputs_do_not_silently_default(tmp_path):
    m = load()
    with pytest.raises(ValueError, match="model"):
        m.mesh_cmds(None)
    with pytest.raises(ValueError, match="model"):
        load_reduce().y_edges("other", "fine")
    with pytest.raises(ValueError, match="kappa"):
        m.solid_thermo(tmp_path / "properties", [156., float("nan"), 156.])
    with pytest.raises(ValueError, match="region"):
        m.mapped(None, "floor")
    with pytest.raises(ValueError, match="case"):
        m.install_fields("")


def test_published_bounds():
    data = json.loads((CASE / "results.json").read_text(encoding="utf-8"))
    errors = [abs(c["r_heater_mean_k_w_error_pct"]) for c in data["porous_against_resolved"]]
    swings = [r["swing_pct"]["r_heater_mean"] for r in data["runs"]]
    text = (CASE / "README.md").read_text(encoding="utf-8")
    assert max(errors) <= .72 and "within 0.72 %" in text
    assert max(swings) <= .09 and "0.09 % or less" in text


def test_rebuild_from_run_summaries():
    rd = load_reduce()
    record = json.loads((CASE / "results.json").read_text(encoding="utf-8"))
    rebuilt = rd.summarize(record["runs"])
    assert rebuilt["pass_basis"] == record["pass_basis"]
    # Independent unequal-grid Richardson extrapolation, fine pair, Celik et al. (2008).
    for q, p, pressure in [(1., 1.23493011, 1153.46), (1.5, .80077216, 1920.62), (2., .68536842, 2729.94)]:
        study = rebuilt["grid_study"]["resolved"][str(q)]["dp_ports_pa"]
        _, medium, fine = study["values"]
        correction = (fine - medium) / ((4 / 3)**p - 1)
        assert fine + correction == pytest.approx(pressure, abs=.005)
        assert study["gci_fine_pct"] == pytest.approx(125 * correction / fine)
    incomplete = [r for r in record["runs"] if r["run"] != "por_fine_q1.0"]
    assert rd.summarize(incomplete)["pass"]["r_heater_mean_k_w"] is None


def test_channel_friction_against_rectangular_duct_series():
    import math

    # Integrate the fully developed Poiseuille solution over a 1:10 rectangle.
    series = sum(math.tanh(5 * n * math.pi) / n**5 for n in range(1, 500, 2))
    exact = 24 / (1.1**2 * (1 - 19.2 * series / math.pi**5))
    assert load().channel_flow(1.)["f_re"] == pytest.approx(exact, rel=.0004)


def test_verdict_rejects_stale_grid_uncertainty():
    rd = load_reduce()
    record = json.loads((CASE / "results.json").read_text(encoding="utf-8"))
    grid = record["grid_study"]
    for ref in grid["resolved"].values():
        ref["dp_ports_pa"]["gci_fine_pct"] = 0.
    verdict, _ = rd.judge(record["porous_against_resolved"], grid, [1., 1.5, 2.], 5.)
    assert verdict == {"r_heater_mean_k_w": True, "dp_ports_pa": None}
