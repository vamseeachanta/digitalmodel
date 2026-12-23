"""DC-07 data centre (Kuzay et al. 2022): grid mapping, source terms, the interval check and the stored record.

No solver runs here and the Zenodo data is not needed; the stored results are checked against themselves.
"""
from __future__ import annotations

import importlib
import json
import math
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
dc = importlib.import_module("dc07_data_centre")
CFG = dc.load()
RESULTS_PATH = dc.DOC / "results.json"


def test_table1_is_the_2kw_scenario():
    # Kuzay et al. (2022), Data in Brief 45:108587, Table 1: ten active servers, 1999 W in total
    assert len(CFG["table1"]) == 10
    assert sum(r[3] for r in CFG["table1"]) == 1999
    assert sum(r[4] for r in CFG["table1"]) == pytest.approx(0.3063)
    assert [1, 38, 1, 84, 0.0074] in CFG["table1"]


def test_band_is_the_ladder_rung_7_band():
    band = CFG["band"]
    assert (band["per_sensor_k"], band["mean_bias_k"], band["coverage_k"]) == (1.5, 0.5, 2.0)


def test_grids_are_a_refinement_family_anchored_at_the_rack_base():
    lo, hi = np.array([-11.75, 9.09, 0.0677]), np.array([-6.61, 11.91, 2.82])
    cells = {}
    for grid, level in CFG["grid"]["levels"].items():
        origin, n, h = dc.lattice(CFG, grid, lo, hi)
        assert h[2] == pytest.approx(0.04445 / level)
        assert h[0] / h[2] == pytest.approx(1.5, rel=0.01)
        planes = (0.3657 - origin[2]) / h[2]
        assert planes == pytest.approx(round(planes), abs=1e-9)
        assert origin[2] <= lo[2] and origin[2] + n[2] * h[2] >= hi[2]
        cells[grid] = np.prod(n)
    assert cells["medium"] / cells["coarse"] == pytest.approx(1.5 ** 3, rel=0.05)
    assert cells["fine"] / cells["medium"] == pytest.approx((2 / 1.5) ** 3, rel=0.05)


def test_inside_follows_the_source_cells():
    C = np.array([[0.5, 0.5, 0.5], [1.5, 0.5, 0.5]])
    V = np.ones(2)
    pts = np.array([[0.1, 0.9, 0.5], [1.9, 0.2, 0.2], [2.7, 0.5, 0.5], [0.5, 1.8, 0.5]])
    assert dc.inside(pts, C, V, k=2).tolist() == [True, True, False, False]


def test_a_thin_zone_keeps_one_layer_and_overlaps_go_to_the_deeper_box():
    z = (np.arange(10) + 0.5) * 0.1
    centres = np.column_stack([np.zeros(10), np.zeros(10), z])
    fluid = np.ones(10, bool)
    boxes = {"low": ([-1, -1, 0.0], [1, 1, 0.42]), "high": ([-1, -1, 0.38], [1, 1, 0.8]),
             "thin": ([-1, -1, 0.86], [1, 1, 0.88])}
    zones = dc.zone_cells(centres, fluid, boxes)
    assert zones["low"].tolist() == [0, 1, 2, 3]
    assert zones["high"].tolist() == [4, 5, 6, 7]
    assert zones["thin"].tolist() == [8]


def test_a_plate_marks_one_grid_plane():
    # a 0.4 x 0.4 m plate at z = 0.51 m, both faces, on a 0.1 m lattice: plane 5, the 16 faces under it
    xs = np.arange(0.305, 0.705, 0.01)
    gx, gy = np.meshgrid(xs, xs)
    cen = np.column_stack([gx.ravel(), gy.ravel(), np.full(gx.size, 0.51)])
    area = np.tile([0, 0, 1e-4], (gx.size, 1))
    geo = {"bf_names": np.array(["objects", "inrowInlet"]), "bf_pid": np.zeros(2 * gx.size, int),
           "bf_cen": np.vstack([cen, cen + [0, 0, 0.004]]), "bf_area": np.vstack([area, -area])}
    cover = dc.mark_baffles(geo, np.zeros(3), [10, 10, 10], np.full(3, 0.1))
    assert cover[2].sum() == 16 and cover[2][5].sum() == 16
    assert cover[0].sum() == 0 and cover[1].sum() == 0


def _mesh_and_opts():
    names = [f"rack{r}fr{f}CellZone" for r, f, *_ in CFG["table1"]] + ["rack3fr33CellZone", "rack3fr37CellZone",
                                                                       "rack3backCellZone"]
    auth = {"zones": {z: {"volume_m3": 0.0446, "lo": [0, 9.944, 0], "hi": [0.6, 10.745, 0.0889]} for z in names}}
    mesh = {"zones": {z: {"cells": 100, "volume_m3": 0.05, "depth_m": 0.8} for z in names}}
    opts = {f"rack{r}fr{f}CellZone": {"heat_w_m3": 1000.0, "u": [0, -0.5, 0]} for r, f, *_ in CFG["table1"]
            if (r, f) != (3, 35)}
    opts["rack3fr33CellZone"] = {"heat_w_m3": 5776.8, "u": [0, -0.4754, 0]}
    opts["rack3fr35CellZone"] = {"d": [9271.68] * 3, "f": [57.18] * 3}
    opts["rack3fr37CellZone"] = {"d": [4691.75] * 3, "f": [40.68] * 3}
    opts["rack3backCellZone"] = {"d": [15052727.71, 1505272.771, 15052727.71], "f": [838.98, 83.898, 838.98]}
    return mesh, auth, opts


def test_table1_sources_keep_power_and_flow():
    mesh, auth, opts = _mesh_and_opts()
    body, servers = dc.sources(CFG, "table1", mesh, auth, opts)
    assert sum(s["power_w"] for s in servers) == pytest.approx(1999)
    for s in servers:  # fixed velocity x zone frontal area = Table 1 flow
        assert s["u_m_s"] * 0.05 / 0.8 == pytest.approx(s["flow_m3_s"])
    assert "rack3fr35Heat" in body and "rack3fr35Porosity" not in body
    idle = body["rack3fr33Porosity"]["explicitPorositySourceCoeffs"]  # the authors' active server, idle in Table 1
    assert idle["d"].split()[0] == f"({4691.75 * 0.0446 / 0.05:.8g}"
    door = body["rack3backPorosity"]["explicitPorositySourceCoeffs"]
    assert float(door["d"].strip("()").split()[1]) == pytest.approx(1505272.771 * 0.0446 / 0.05)


def test_authors_file_sources_use_their_zone_volume():
    mesh, auth, opts = _mesh_and_opts()
    _, servers = dc.sources(CFG, "authors_file", mesh, auth, opts)
    by = {s["zone"]: s for s in servers}
    assert by["rack3fr33CellZone"]["power_w"] == pytest.approx(5776.8 * 0.0446)
    assert by["rack3fr33CellZone"]["flow_m3_s"] == pytest.approx(0.4754 * 0.0446 / 0.801)
    assert "rack3fr35CellZone" not in by


@pytest.mark.parametrize(("error", "u_num", "u_d", "verdict"), [
    (0.2, 0.1, 0.5, "pass"),           # 0.2 + 2 x 0.51 = 1.22 <= 1.5
    (0.6, 0.1, 0.5, "fail"),           # 0.6 + 1.02 > 1.5
    (0.0, 0.2, 1.155, "unresolved"),   # 2 x 1.17 > 1.5 whatever the error
])
def test_interval_rule(error, u_num, u_d, verdict):
    out = dc.interval_check(error, u_num, u_d, 1.5, 2.0)
    assert out["verdict"] == verdict
    assert out["u_val"] == pytest.approx(math.hypot(u_num, u_d))


def test_sensor_log_means(tmp_path):
    rows = ["192.168.0.1 SERVER VALUES"]
    for t, (a, b) in enumerate([(32.8, 24.1), (32.6, 24.3)]):
        rows.append("{'2022-06-03 12:40:%02d': [{'Temperature (1)': 0.0}, {'Temperature (Cabin 3 - Back - 34U)': %s}, "
                    "{'Temperature (Cabin 3 - Back -42U)': %s}]}" % (10 * t, a, b))
    path = tmp_path / "log.txt"
    path.write_text("\n".join(rows) + "\n", encoding="utf-8")
    out = dc.sensor_log(path)
    assert out["unit"] == [34, 42]
    assert out["mean_c"] == pytest.approx([32.7, 24.2])
    assert out["samples"] == 2


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_stored_comparison_is_consistent():
    res = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    meas = res["measured"]
    assert meas["samples"] == 721 and meas["unit"] == CFG["sensors"]["rack_unit"]
    assert meas["mean_c"][7] == pytest.approx(32.95, abs=0.01)    # 34U, door-closed log
    comp = res["comparison"]
    band = CFG["band"]
    for row in comp["rows"]:
        assert row["E_k"] == pytest.approx(row["cfd_c"][-1] - row["measured_c"], abs=1e-4)
        # no grid order: the spread diagnostic uses the 3 x spread interval that compare keeps
        u_num = row["check"]["u_num"] if row["check"]["u_num"] is not None else row["screening_diagnostic"]["u_num"]
        check = dc.interval_check(row["E_k"], u_num, row["check"]["u_D"], band["per_sensor_k"], band["coverage_k"])
        assert check["verdict"] == row["check"]["local_verdict"]
        assert row["check"]["verdict"] == "unresolved"
        assert row["check"]["monotone_verdict"] == (check["verdict"] if row["monotone"] else "unresolved")
    errors = [r["E_k"] for r in comp["rows"]]
    assert comp["mean_bias"]["E"] == pytest.approx(np.mean(errors), abs=1e-4)
    assert comp["max_abs_error_k"] == pytest.approx(max(map(abs, errors)), abs=1e-4)
    for run in res["runs"].values():  # adiabatic walls: the cooler takes out what the servers put in
        assert abs(run["cooler_heat_w"] - run["power_w"]) / run["power_w"] < 0.01


def test_exposed_faces_become_a_wall(tmp_path):
    # subsetMesh -patch writes the exposed faces as an empty patch, which left the first runs with no
    # solution directions (no momentum solve); the builder turns it into a wall
    text = ("2\n(\n    walls\n    {\n        type            wall;\n        inGroups        List<word> 1(wall);\n"
            "        nFaces          10;\n        startFace       90;\n    }\n"
            "    solids\n    {\n        type            empty;\n        inGroups        List<word> 1(empty);\n"
            "        nFaces          5;\n        startFace       100;\n    }\n)\n")
    path = tmp_path / "boundary"
    path.write_text(text, encoding="utf-8")
    dc.wall_type(path, "solids")
    out = path.read_text(encoding="utf-8")
    assert "empty" not in out
    assert out.count("type            wall;") == 2


# ----------------------------------------------------- review of PR 5882, points 2 and 3 ---
def test_authors_line_is_not_extrapolated_above_its_last_point():
    # the authors' data.csv runs from arc length 0 to 1.900 m (28.714 degC); 42U is asked at 1.9569 m
    line = np.array([[20.979, 0.0], [25.0, 1.0], [28.714, 1.9]])
    got = dc.authors_at(np.array([0.979, 1.9, 1.9569]), line)
    assert got[0] == pytest.approx(20.979 + 0.979 * (25.0 - 20.979))
    assert got[1] == pytest.approx(28.714)
    assert got[2] is None
    with pytest.raises(ValueError):
        dc.authors_at(np.array([0.5]), line[::-1])


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_stored_authors_line_comparison_uses_the_11_sensors_it_reaches():
    res = json.loads(RESULTS_PATH.read_text())
    top = res["authors_cfd_line"]["z_rel_extent_m"][1]
    assert top == pytest.approx(1.9)
    z = CFG["sensors"]["Z_m"]
    assert [v is None for v in res["authors_cfd_c"]] == [zi > top for zi in z] == [False] * 11 + [True]
    e = np.array(res["authors_cfd_c"][:11]) - np.array(res["measured"]["mean_c"][:11])
    s = res["comparison"]["error_summary"]["authors' CFD line (OpenFOAM 8)"]
    # reviewer's figures without 42U: MAE 1.974 K, bias -0.351 K, max 5.521 K, 6 of 11 within 1.5 K
    assert (s["n"], s["within_1p5_k"]) == (11, 6)
    assert s["mean_abs_k"] == pytest.approx(np.abs(e).mean(), abs=1e-4) == pytest.approx(1.974, abs=1e-3)
    assert s["bias_k"] == pytest.approx(e.mean(), abs=1e-4) == pytest.approx(-0.351, abs=1e-3)
    assert s["max_abs_k"] == pytest.approx(5.521, abs=1e-3)


def _mesh_root(tmp_path):
    np.savez(tmp_path / "geometry.npz", fluid=np.zeros(1))
    sentinel = tmp_path / "mesh-coarse" / "sentinel"
    sentinel.parent.mkdir()
    sentinel.write_text("not a mesh")
    return sentinel


class _Removed(Exception):
    pass


def test_mesh_rebuild_refuses_a_folder_it_did_not_write(tmp_path, monkeypatch):
    sentinel = _mesh_root(tmp_path)

    def rmtree(path, *a, **k):
        raise _Removed(path)

    monkeypatch.setattr(dc.shutil, "rmtree", rmtree)
    with pytest.raises(RuntimeError, match="not a coarse mesh written by this script"):
        dc.build_mesh(tmp_path, CFG, "coarse")
    (sentinel.parent / "mesh.json").write_text(json.dumps({"grid": "fine"}))     # another grid's record
    with pytest.raises(RuntimeError, match="not a coarse mesh"):
        dc.build_mesh(tmp_path, CFG, "coarse")
    assert sentinel.read_text() == "not a mesh"


@pytest.mark.parametrize("files", [
    {"mesh.json": {"grid": "coarse"}},                                    # review round 3, point 2
    {"mesh.json": {"grid": "coarse", "cells": 10}, dc.MESH_MARK: {"grid": "coarse"}},   # marker without writer
    {dc.MESH_MARK: {"grid": "fine", "writer": dc.MESH_WRITER}},           # the driver's marker, another grid
])
def test_mesh_rebuild_refuses_a_same_grid_folder_without_the_drivers_marker(tmp_path, monkeypatch, files):
    sentinel = _mesh_root(tmp_path)
    for name, body in files.items():
        (sentinel.parent / name).write_text(json.dumps(body))

    def rmtree(path, *a, **k):
        raise _Removed(path)

    monkeypatch.setattr(dc.shutil, "rmtree", rmtree)
    with pytest.raises(RuntimeError, match="not a coarse mesh written by this script"):
        dc.build_mesh(tmp_path, CFG, "coarse")
    assert sentinel.read_text() == "not a mesh"


def test_patch_value_of_an_empty_history_is_missing(tmp_path):
    out = tmp_path / "postProcessing/inrowInletFlow/0"
    out.mkdir(parents=True)
    (out / "surfaceFieldValue.dat").write_text("# Time sum(phi)\n")          # headers only
    assert math.isnan(dc.patch_value(tmp_path, "inrowInletFlow", 20, 20))
    (out / "surfaceFieldValue.dat").write_text("# Time sum(phi)\n10 0.4\n20 nan\n")
    assert math.isnan(dc.patch_value(tmp_path, "inrowInletFlow", 20, 20))
    (out / "surfaceFieldValue.dat").write_text("# Time sum(phi)\n10 0.4\n20 0.6\n")
    assert dc.patch_value(tmp_path, "inrowInletFlow", 20, 20) == pytest.approx(0.5)
    # review round 6, point 3: the window must run through the requested end at every scheduled iteration
    assert math.isnan(dc.patch_value(tmp_path, "inrowInletFlow", 30, 20))           # stops at 20, not 30
    (out / "surfaceFieldValue.dat").write_text("# Time sum(phi)\n10 0.4\n25 0.6\n30 0.6\n")
    assert math.isnan(dc.patch_value(tmp_path, "inrowInletFlow", 30, 20))           # 25 is not scheduled
    (out / "surfaceFieldValue.dat").write_text("# Time sum(phi)\nnan 0.4\n20 0.6\n30 0.8\n")
    assert math.isnan(dc.patch_value(tmp_path, "inrowInletFlow", 30, 20))           # a non-finite iteration
    (out / "surfaceFieldValue.dat").write_text("# Time sum(phi)\n10 0.4\n20 0.6\n30 0.8\n")
    assert dc.patch_value(tmp_path, "inrowInletFlow", 30, 20) == pytest.approx(0.7)   # 10 is before the window
    (out / "surfaceFieldValue.dat").write_text("# Time sum(phi)\n10 0.4\n20 0.6\n30 0.8 0.1\n")
    assert math.isnan(dc.patch_value(tmp_path, "inrowInletFlow", 30, 20))           # a row with two values


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_ladder_verdict_is_unresolved_where_the_grids_do_not_converge_monotonically():
    comp = json.loads(RESULTS_PATH.read_text())["comparison"]
    rows = {r["unit"]: r for r in comp["rows"]}
    # R = (medium - fine) / (coarse - medium) from the stored temperatures (review round 3, point 5)
    assert rows[24]["convergence_ratio"] == pytest.approx((24.985 - 25.0917) / (25.1217 - 24.985), abs=1e-3)
    assert rows[24]["convergence_ratio"] == pytest.approx(-0.781, abs=1e-3)
    assert rows[26]["convergence_ratio"] == pytest.approx(1.020, abs=1e-3)
    for unit in (24, 26):
        assert rows[unit]["check"]["local_verdict"] == "fail"
        assert rows[unit]["check"]["monotone_verdict"] == "unresolved" and not rows[unit]["monotone"]
    mono = sorted(u for u, r in rows.items() if r["monotone"])
    assert mono == [20, 36] and all(0 < rows[u]["convergence_ratio"] < 1 for u in mono)
    assert comp["local_verdict_counts"] == {"pass": 0, "fail": 4, "unresolved": 8}
    assert comp["monotone_verdict_counts"] == {"pass": 0, "fail": 2, "unresolved": 10}
    assert [u for u, r in rows.items() if r["check"]["monotone_verdict"] == "fail"] == [20, 36]
    assert comp["outside_band_beyond_monotone_uncertainty"] == [20]
    assert comp["outside_band_beyond_local_uncertainty"] == [20, 38]
    # review round 4, point 1: the ratios differ (1.498623 then 1.340670), so no ladder verdict
    gs = comp["grid_set"]
    assert gs["ratios_coarse_to_fine"] == pytest.approx([(551449 / 163843) ** (1 / 3), (1328835 / 551449) ** (1 / 3)], rel=1e-5)   # 6 significant figures stored
    assert gs["ratios_coarse_to_fine"] == pytest.approx([1.49862, 1.34067], abs=1e-5)
    assert gs["ratio_at_least_1p3"] and not gs["constant_ratio"] and not gs["met"]
    assert comp["verdict_counts"] == {"pass": 0, "fail": 0, "unresolved": 12}
    assert comp["mean_bias"]["verdict"] == "unresolved" and comp["rung"] == "unresolved"
    assert comp["outside_band_beyond_uncertainty"] == []
    again = dc.apply_grid_requirement(json.loads(json.dumps(comp)), gs["cells"])   # idempotent on a stored record
    for key in ("verdict_counts", "monotone_verdict_counts", "local_verdict_counts", "rung"):
        assert again[key] == comp[key]


def _constant_ratio_out(offsets_k):
    """Review round 5, point 2: the stored record on a constant-ratio grid set (ratios 1.5 and 1.4999998),
    with 20U set to the measured mean plus ``offsets_k`` (coarse, medium, fine)."""
    out = json.loads(RESULTS_PATH.read_text())
    for g, cells, off in zip(("coarse", "medium", "fine"), (100000, 337500, 1139062), offsets_k):
        run = out["runs"][f"table1-{g}"]
        run["cells"] = cells
        run["sensor_c"][0] = out["measured"]["mean_c"][0] + off
    return out


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_a_constant_ratio_grid_set_still_gives_no_ladder_verdict():
    # R = (0.01 - 0) / (0.10 - 0.01) = 1/9, so p = ln 9 / ln 1.5 = 5.419, far above the first-order upwind
    # scheme's formal order 1; capping p at 2 cannot show convergence at that order (llm-wiki PR 1197)
    out = _constant_ratio_out((0.10, 0.01, 0.0))
    assert math.log(9) / math.log(1.5) == pytest.approx(5.419, abs=1e-3)
    comp = dc.compare(CFG, out)
    row = comp["rows"][0]
    assert comp["grid_set"]["met"] and row["convergence_ratio"] == pytest.approx(1 / 9, rel=1e-6)
    assert row["check"]["local_verdict"] == "pass"                     # the local diagnostic alone
    assert row["check"]["verdict"] == "unresolved"
    assert comp["verdict_counts"] == {"pass": 0, "fail": 0, "unresolved": 12}
    assert comp["rung"] == "unresolved" and comp["mean_bias"]["verdict"] == "unresolved"
    assert comp["outside_band_beyond_uncertainty"] == []
    assert any("observed order" in why for why in comp["ladder_unresolved_because"])
    assert not dc.grid_set([100000, 120000, 144000])["met"]          # constant 1.2^(1/3) = 1.063 < 1.3


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_a_relabelled_stored_comparison_keeps_no_ladder_verdict():
    comp = json.loads(RESULTS_PATH.read_text())["comparison"]
    out = dc.apply_grid_requirement(json.loads(json.dumps(comp)), [100000, 337500, 1139062])
    assert out["grid_set"]["met"]
    assert out["verdict_counts"] == {"pass": 0, "fail": 0, "unresolved": 12} and out["rung"] == "unresolved"
    assert out["monotone_verdict_counts"] == {"pass": 0, "fail": 2, "unresolved": 10}     # diagnostics kept


class _Gone(Exception):
    pass


def _case_root(tmp_path, monkeypatch, record):
    """Review round 4, point 3: an unrelated folder carrying a case_setup.json at the case path."""
    (tmp_path / "mesh-coarse").mkdir()
    (tmp_path / "mesh-coarse/mesh.json").write_text("{}")
    case = tmp_path / "table1-coarse"
    case.mkdir()
    (case / "keep").write_text("unrelated")
    (case / "case_setup.json").write_text(json.dumps(record))
    monkeypatch.setattr(dc, "fv_options", lambda path: {})

    def rmtree(path, *a, **k):
        raise _Gone(path)

    monkeypatch.setattr(dc.shutil, "rmtree", rmtree)
    return case


@pytest.mark.parametrize("record", [{}, {"grid": "coarse", "variant": "table1"},
                                    {"writer": "dc07_data_centre.py setup", "grid": "fine", "variant": "table1"}])
def test_setup_refuses_a_folder_it_cannot_identify(tmp_path, monkeypatch, record):
    case = _case_root(tmp_path, monkeypatch, record)
    with pytest.raises(RuntimeError, match="remove it by hand"):
        dc.setup(tmp_path, CFG, "coarse", "table1")
    assert (case / "keep").read_text() == "unrelated"


def test_setup_replaces_its_own_case_by_writer(tmp_path, monkeypatch):
    case = _case_root(tmp_path, monkeypatch, {"writer": dc.SETUP_WRITER, "grid": "coarse", "variant": "table1"})
    with pytest.raises(_Gone) as hit:
        dc.setup(tmp_path, CFG, "coarse", "table1")
    assert hit.value.args[0] == case


def test_mesh_rebuild_replaces_its_own_folder(tmp_path, monkeypatch):
    sentinel = _mesh_root(tmp_path)
    (sentinel.parent / dc.MESH_MARK).write_text(json.dumps({"grid": "coarse", "writer": dc.MESH_WRITER}))

    def rmtree(path, *a, **k):
        raise _Removed(path)

    monkeypatch.setattr(dc.shutil, "rmtree", rmtree)
    with pytest.raises(_Removed) as hit:
        dc.build_mesh(tmp_path, CFG, "coarse")
    assert hit.value.args[0] == sentinel.parent


# ------------------------------------------------------------- review round 5 ---
N_RACK = len(CFG["sensors"]["Z_m"])
FULL = [298.15] * N_RACK + [310.15] * dc.LINE_N          # 25 degC at the rack sensors, 37 degC on the line
EVERY_10 = list(range(10, 4010, 10))


def _probe_case(tmp_path, iters, columns, end=4000):
    """Point 1: a finished medium case whose probes wrote ``columns`` values at each of ``iters``.

    Return air at the logged 25.58883 degC; mass flow = power / (cp x rise), so the cooler heat equals the power.
    """
    case = tmp_path / "table1-medium"
    (case / "postProcessing/sensors/0").mkdir(parents=True)
    (case / "postProcessing/sensors/0/T").write_text(
        "# Probe 0\n# Time\n" + "".join(" ".join(map(str, [i, *columns])) + "\n" for i in iters))
    t_ret = 25.58883 + 273.15
    m = 1999.0 / (CFG["air"]["cp"] * (t_ret - CFG["cooler"]["supply_k"]))
    for func, val in (("inrowInletFlow", m), ("inrowInletT", t_ret)):
        (case / "postProcessing" / func / "0").mkdir(parents=True)
        (case / "postProcessing" / func / "0/surfaceFieldValue.dat").write_text(
            "# Time v\n" + "".join(f"{i} {val}\n" for i in iters))
    (case / "case_setup.json").write_text(json.dumps({"variant": "table1", "grid": "medium", "iterations": end,
                                                      "total_power_w": 1999.0, "servers": [],
                                                      "mesh": {"cells": 551449}}))
    (case / "manifest.json").write_text(json.dumps({"iterations": end}))   # round 7: must match the set-up
    (case / "log.buoyantSimpleFoam").write_text("")
    return case


def test_a_full_probe_history_gives_every_rack_and_line_value(tmp_path):
    rec = dc.run_record(_probe_case(tmp_path, EVERY_10, FULL), CFG)
    assert rec["sensor_c"] == pytest.approx([25.0] * N_RACK) and len(rec["line_c"]) == dc.LINE_N == 198
    assert rec["line_c"] == pytest.approx([37.0] * 198)
    assert rec["sensor_drift_k"] == [0.0] * N_RACK
    assert rec["cooler_heat_w"] == pytest.approx(1999.0)


def test_a_missing_rack_column_is_refused(tmp_path):
    # 11 rack values and all 198 line values: 209 of 210 columns; the first 12 would take a line probe as 42U
    case = _probe_case(tmp_path, EVERY_10, [298.15] * (N_RACK - 1) + [310.15] * dc.LINE_N)
    with pytest.raises(ValueError, match="210 probes"):
        dc.run_record(case, CFG)


@pytest.mark.parametrize("iters, match", [
    ([2990, 4000], "samples"),                                         # one sample in each window
    (list(range(10, 3010, 10)), "end at iteration 3000"),            # stops before the requested 4000
    (EVERY_10[:3] + [EVERY_10[2]] + EVERY_10[3:], "increase"),        # a repeated row, as a restored history gives
    (EVERY_10[:300] + list(range(3901, 4001)), "samples"),             # review round 6, point 4: a 900-iteration gap
    (EVERY_10[:-1] + [3995, 4000], "samples"),                         # an unscheduled sample, 101 rows in the last window
])
def test_a_history_without_both_full_windows_is_refused(tmp_path, iters, match):
    # 4000 iterations, probes every 10, window 1000: each of the last two windows needs 100 samples
    assert 1000 // dc.PROBE_EVERY == 100
    with pytest.raises(ValueError, match=match):
        dc.run_record(_probe_case(tmp_path, iters, FULL), CFG)


def test_an_unset_sample_in_the_earlier_window_spoils_only_the_drift():
    # the review's case: unset only at 2510 gives mean 25, half-range 0 and NaN drift; the drift still blocks
    it = np.arange(10, 4010, 10, dtype=float)
    temps = np.full((it.size, 1), 25.0)
    temps[it == 2510] = -1e300
    st = dc.window_stats(it, temps, 1000, dc.PROBE_EVERY)
    assert st["mean"][0] == 25.0 and st["half_range"][0] == 0.0 and np.isnan(st["drift"][0])




# ---- review round 2 (Codex, 22 Dec 2026) ----

# Fine, medium, coarse temperature rises (K) stored for the PR's three grids
CELLS = [163843, 551449, 1328835]
RISES = {24: [4.15185, 4.01515, 4.12184], 26: [4.33565, 4.21150, 4.08476]}   # coarse, medium, fine


def test_authors_line_is_not_extrapolated_past_its_end():
    # data.csv ends at 1.9000 m with 28.714 degC; the 42U sensor is at 1.9569 m, 56.9 mm higher
    out = dc.line_at(np.array([1.881, 1.89, 1.9, 1.9569]), np.array([0.0, 1.881, 1.9]),
                     np.array([20.979, 28.676, 28.714]))
    assert out[0] == pytest.approx(28.676) and out[2] == pytest.approx(28.714)
    assert out[1] == pytest.approx(28.676 + 0.038 * 0.009 / 0.019)
    assert out[3] is None


@pytest.mark.parametrize("unit", [24, 26])
def test_no_grid_order_gives_no_uncertainty_and_no_verdict(unit):
    # R = (medium - fine)/(coarse - medium): 24U -0.7805 (oscillatory), 26U 1.0209 (divergent)
    c, m, f = RISES[unit]
    r = (m - f) / (c - m)
    assert r == pytest.approx({24: -0.7805, 26: 1.0209}[unit], abs=1e-4)
    num = dc.numerical_uncertainty(CELLS, RISES[unit])
    assert num["status"] != "monotone"
    assert num["U_num_k"] is None and num["u_num_k"] is None
    assert num["U_num_screening_k"] > 0                        # 3 x spread kept as a diagnostic
    check = dc.interval_check({24: 0.527, 26: 1.312}[unit], num["u_num_k"], 0.5774, 1.5, 2.0)
    assert check["verdict"] == "unresolved"


def test_a_monotone_sequence_keeps_its_gci():
    num = dc.numerical_uncertainty(CELLS, [0.534475, 0.8628, 0.967753])    # 20U
    assert num["status"] == "monotone" and num["u_num_k"] == pytest.approx(num["U_num_k"] / 2)


def test_build_mesh_leaves_an_unowned_directory_alone(tmp_path, monkeypatch):
    np.savez(tmp_path / "geometry.npz", C=np.zeros((1, 3)), V=np.ones(1))
    case = tmp_path / "mesh-coarse"
    case.mkdir()
    (case / "sentinel.txt").write_text("keep me", encoding="utf-8")

    def boom(*_a, **_k):
        raise AssertionError("rmtree reached on an unowned directory")
    monkeypatch.setattr(dc.shutil, "rmtree", boom)
    with pytest.raises(RuntimeError, match="not written by this script"):
        dc.build_mesh(tmp_path, CFG, "coarse")
    assert (case / "sentinel.txt").read_text(encoding="utf-8") == "keep me"


def test_build_mesh_replaces_its_own_directory(tmp_path):
    case = tmp_path / "mesh-medium"
    dc.claim_mesh_dir(case)
    (case / "old.txt").write_text("stale", encoding="utf-8")
    dc.claim_mesh_dir(case)
    assert not (case / "old.txt").exists() and (case / dc.MESH_MARK).is_file()


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_stored_authors_comparison_counts_only_covered_sensors():
    res = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    assert res["authors_cfd_line"]["z_rel_extent_m"][1] == pytest.approx(1.9)
    assert res["authors_cfd_c"][11] is None and None not in res["authors_cfd_c"][:11]
    e = res["comparison"]["error_summary"]["authors' CFD line (OpenFOAM 8)"]
    assert e["n"] == 11 and e["excluded_units"] == [42] and e["within_1p5_k"] == 6
    assert (e["bias_k"], e["mean_abs_k"], e["max_abs_k"]) == pytest.approx((-0.351, 1.974, 5.521), abs=1e-3)
    for name, s in res["comparison"]["error_summary"].items():
        if name.startswith(("table1", "authors_file")):
            assert s["n"] == 12                                  # every new run keeps all 12 sensors


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_stored_verdicts_follow_the_grid_order_gate():
    # the grid-order gate's verdicts are kept as the monotone-grid diagnostic; every ladder verdict is
    # unresolved (PR 5882, review round 5)
    comp = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))["comparison"]
    assert comp["verdict_counts"] == {"pass": 0, "fail": 0, "unresolved": 12}
    assert comp["monotone_verdict_counts"] == {"pass": 0, "fail": 2, "unresolved": 10}
    assert comp["grid_status_counts"] == {"monotone": 2, "oscillatory": 8, "no order": 2}
    by = {r["unit"]: r for r in comp["rows"]}
    assert by[24]["check"]["monotone_verdict"] == by[26]["check"]["monotone_verdict"] == "unresolved"
    assert [u for u, r in by.items() if r["check"]["monotone_verdict"] == "fail"] == [20, 36]
    assert by[38]["numerical"]["U_num_k"] is None
    assert comp["outside_band_beyond_uncertainty"] == []
    assert comp["outside_band_beyond_monotone_uncertainty"] == [20]
    assert comp["rung"] == "unresolved"


def test_results_tables_have_matching_cell_counts():
    import re
    text = (dc.DOC / "results.md").read_text(encoding="utf-8")
    for block in re.split(r"\n\s*\n", text):
        rows = [r for r in block.splitlines() if r.startswith("|")]
        if not rows:
            continue
        counts = {len(re.split(r"(?<!\\)\|", r)) for r in rows}
        assert len(counts) == 1, block.splitlines()[0]


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_previous_window_statistics_are_named_for_what_they_hold():
    res = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    a, b = res["runs"]["authors_file-medium"], res["runs"]["authors_file-authors"]
    units = res["measured"]["unit"]
    prev = [(x - dx) - (y - dy) for x, dx, y, dy in
            zip(a["sensor_c"], a["sensor_drift_k"], b["sensor_c"], b["sensor_drift_k"])]
    m = res["comparison"]["mapping_check_medium_vs_authors_mesh"]
    assert m["previous_window_per_sensor_k"] == pytest.approx(prev, abs=1e-6)
    assert m["max_abs_unit"] == 38                                  # last window's largest |difference|
    assert m["previous_delta_at_last_max_unit_k"] == pytest.approx(prev[units.index(38)], abs=1e-6)
    assert m["previous_delta_at_last_max_unit_k"] == pytest.approx(-0.1229374, abs=1e-6)
    assert m["max_abs_previous_window_k"] == pytest.approx(max(map(abs, prev)), abs=1e-6)
    assert m["max_abs_previous_window_k"] == pytest.approx(0.4352182, abs=1e-6)
    assert m["max_abs_previous_window_unit"] == 30


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_screening_diagnostic_carries_no_verdict():
    rows = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))["comparison"]["rows"]
    assert all("verdict" not in r["screening_diagnostic"] for r in rows)
    assert all(r["screening_diagnostic"]["k_u_val"] is not None for r in rows)


# ---- review round 4 (Codex, 23 Dec 2026) ----

def test_geometry_never_writes_into_an_existing_case(tmp_path):
    # the reviewer's sentinel: an unowned authors-mesh case must survive geometry() untouched
    case = tmp_path / "authors-mesh"
    (case / "constant/polyMesh").mkdir(parents=True)
    (case / "system").mkdir()
    file = case / "system/controlDict"
    file.write_text("keep me", encoding="utf-8")
    try:
        dc.geometry(tmp_path, dc.load())
    except (FileNotFoundError, RuntimeError):
        pass
    assert file.read_text(encoding="utf-8") == "keep me"
    assert sorted(p.name for p in case.rglob("*")) == ["constant", "controlDict", "polyMesh", "system"]


def test_geometry_with_the_archive_present_uses_a_throwaway_case(tmp_path, monkeypatch):
    # archive files present, solver stopped at its first call: the existing case is untouched, the
    # scratch case is removed and its mesh link pointed at the archive
    case = tmp_path / "authors-mesh"
    (case / "system").mkdir(parents=True)
    keep = case / "system/fvSchemes"
    keep.write_text("keep me", encoding="utf-8")
    src = tmp_path / "ref" / dc.CASE_REL
    (src / "constant/polyMesh").mkdir(parents=True)
    (src / "system").mkdir()
    for name in ("fvSchemes", "fvSolution"):
        (src / "system" / name).write_text(name, encoding="utf-8")
    seen = {}

    def stop(where, env, tag, cmd):
        seen["case"] = where
        seen["link"] = (where / "constant/polyMesh").resolve()
        raise RuntimeError("solver not run in tests")

    monkeypatch.setattr(dc.ht, "foam_env", lambda: {})
    monkeypatch.setattr(dc.ht, "sh", stop)
    with pytest.raises(RuntimeError):
        dc.geometry(tmp_path, dc.load())
    assert keep.read_text(encoding="utf-8") == "keep me"
    assert seen["case"] != case and seen["case"].parent == tmp_path
    assert seen["link"] == (src / "constant/polyMesh").resolve()
    assert not seen["case"].exists()


# ---- review round 5 (Codex, 23 Dec 2026) ----

def _no_rmtree(*_a, **_k):
    raise AssertionError("rmtree reached on a case this script does not own")


@pytest.mark.parametrize("text", [
    "",                                                                   # empty
    "not json",                                                           # invalid
    '{"grid": "fine", "config": {}}',                                     # HT-05 style, foreign
    '{"tool": "dc07_data_centre", "grid": "fine", "variant": "authors_file"}',   # DC-07, other grid
    '{"tool": "dc07_data_centre", "grid": "authors", "variant": "table1"}',      # DC-07, other variant
    '{"grid": "authors", "variant": "authors_file"}',                     # no DC-07 identifier
])
def test_setup_refuses_a_case_it_does_not_own(tmp_path, monkeypatch, text):
    case = tmp_path / "authors_file-authors"
    case.mkdir()
    (case / "case_setup.json").write_text(text, encoding="utf-8")
    (case / "keep.txt").write_text("keep me", encoding="utf-8")
    monkeypatch.setattr(dc, "fv_options", lambda _p: {})
    monkeypatch.setattr(dc.shutil, "rmtree", _no_rmtree)
    with pytest.raises(RuntimeError, match="not a DC-07 authors_file-authors case"):
        dc.setup(tmp_path, CFG, "authors", "authors_file")
    assert (case / "keep.txt").read_text(encoding="utf-8") == "keep me"


def test_setup_refuses_a_directory_without_a_record(tmp_path, monkeypatch):
    case = tmp_path / "table1-fine"
    case.mkdir()
    monkeypatch.setattr(dc, "fv_options", lambda _p: {})
    monkeypatch.setattr(dc.shutil, "rmtree", _no_rmtree)
    with pytest.raises(RuntimeError, match="not a DC-07 table1-fine case"):
        dc.setup(tmp_path, CFG, "fine", "table1")


def test_setup_replaces_its_own_case(tmp_path, monkeypatch):
    case = tmp_path / "authors_file-authors"
    case.mkdir()
    (case / "case_setup.json").write_text(json.dumps(
        {"tool": dc.TOOL_ID, "grid": "authors", "variant": "authors_file"}), encoding="utf-8")
    removed = []

    def stop(path):
        removed.append(path)
        raise KeyboardInterrupt
    monkeypatch.setattr(dc, "fv_options", lambda _p: {})
    monkeypatch.setattr(dc.shutil, "rmtree", stop)
    with pytest.raises(KeyboardInterrupt):
        dc.setup(tmp_path, CFG, "authors", "authors_file")
    assert removed == [case]


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_reduce_with_missing_runs_leaves_the_benchmark_alone(tmp_path, monkeypatch):
    doc = tmp_path / "doc"
    doc.mkdir()
    saved = RESULTS_PATH.read_bytes()
    (doc / "results.json").write_bytes(saved)
    monkeypatch.setattr(dc, "DOC", doc)
    root = tmp_path / "run"
    (root / "ref").mkdir(parents=True)                    # fetched root, no solver manifests
    with pytest.raises(RuntimeError, match="5 problem"):
        dc.reduce(root, CFG)
    assert (doc / "results.json").read_bytes() == saved
    assert sorted(p.name for p in doc.iterdir()) == ["results.json"]
    partial = json.loads((root / "results.partial.json").read_text(encoding="utf-8"))
    assert partial["runs"] == {} and len(partial["problems"]) == 5


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_finish_refuses_a_depleted_record(tmp_path, monkeypatch):
    doc = tmp_path / "doc"
    doc.mkdir()
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    d["runs"].pop("table1-fine")
    (doc / "results.json").write_text(json.dumps(d), encoding="utf-8")
    before = (doc / "results.json").read_bytes()
    monkeypatch.setattr(dc, "DOC", doc)
    with pytest.raises(RuntimeError, match="table1-fine"):
        dc.recompare(tmp_path, CFG)
    assert (doc / "results.json").read_bytes() == before


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_stored_record_holds_all_five_runs():
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    assert sorted(d["runs"]) == sorted(dc.RUNS) and "comparison" in d


def test_table3_caption_names_the_full_gci_and_its_half():
    text = (dc.DOC / "results.md").read_text(encoding="utf-8")
    caption = next(line for line in text.splitlines() if line.startswith("Table 3."))
    assert "U_num = GCI with factor 1.25 and order capped at 2 (shown)" in caption
    assert "u_num = U_num / 2" in caption and "halved" not in caption


# ---- review round 6 (Codex, 23 Dec 2026) ----

BENCH_FILES = ("results.json", "results.md", "profiles.png")


def _bench_doc(tmp_path, monkeypatch):
    """Copies of the three benchmark files in a scratch DOC; returns it and their bytes."""
    doc = tmp_path / "doc"
    doc.mkdir()
    saved = {}
    for name in BENCH_FILES:
        saved[name] = (dc.DOC / name).read_bytes()
        (doc / name).write_bytes(saved[name])
    monkeypatch.setattr(dc, "DOC", doc)
    return doc, saved


def _line_csv(d):
    line = d["authors_cfd_line"]
    return np.column_stack((line["t_c"], line["z_rel_m"]))


def _misfile(d, mode):
    if mode == "smoke":
        d["runs"]["table1-fine"]["manifest"]["iterations"] = 30
    else:                                        # medium record copied into the authors' mesh slot
        d["runs"]["authors_file-authors"] = json.loads(json.dumps(d["runs"]["authors_file-medium"]))


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("mode", ["smoke", "duplicate"])
def test_finish_refuses_a_smoke_run_or_a_misfiled_record(tmp_path, monkeypatch, mode):
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    _misfile(d, mode)
    assert sorted(d["runs"]) == sorted(dc.RUNS)            # all five names present
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    monkeypatch.setattr(dc.np, "genfromtxt", lambda *_a, **_k: _line_csv(d))
    monkeypatch.setattr(dc, "plot", lambda *_a: (_ for _ in ()).throw(AssertionError("plot reached")))
    with pytest.raises(RuntimeError, match="table1-fine: 30 iterations|authors_file-authors: holds"):
        dc.finish(tmp_path, CFG, d)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved


def _fake_root(tmp_path, d, last):
    """Five run cases rebuilt from the stored records, probes every 10 iterations up to ``last[name]``."""
    root = tmp_path / "run"
    for name, rec in d["runs"].items():
        case = root / name
        (case / "postProcessing/sensors/0").mkdir(parents=True)
        (case / "case_setup.json").write_text(json.dumps(
            {"tool": dc.TOOL_ID, "grid": rec["grid"], "variant": rec["variant"], "servers": rec["servers"],
             "total_power_w": rec["power_w"], "mesh": {"cells": rec["cells"]}}), encoding="utf-8")
        man = dict(rec["manifest"], iterations=last[name])
        (case / "manifest.json").write_text(json.dumps(man), encoding="utf-8")
        temps = [v + 273.15 for v in rec["sensor_c"]] + [300.0] * dc.LINE_N
        rows = [" ".join([str(i)] + [f"{t:.4f}" for t in temps]) for i in range(10, last[name] + 1, 10)]
        (case / "postProcessing/sensors/0/T").write_text("\n".join(rows) + "\n", encoding="utf-8")
    return root


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("mode", ["smoke", "duplicate"])
def test_reduce_refuses_a_smoke_run_or_a_misfiled_case(tmp_path, monkeypatch, mode):
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    last = {name: rec["manifest"]["iterations"] for name, rec in d["runs"].items()}
    if mode == "smoke":
        last["table1-fine"] = 30
    else:
        d["runs"]["authors_file-authors"] = json.loads(json.dumps(d["runs"]["authors_file-medium"]))
        last["authors_file-authors"] = 4000
    root = _fake_root(tmp_path, d, last)
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    pub = np.column_stack((CFG["sensors"]["rack_unit"], np.zeros(12), d["published_file"]["previous_column_c"],
                           d["published_file"]["retrofitted_column_c"]))
    monkeypatch.setattr(dc, "sensor_log", lambda _p: d["measured"])
    monkeypatch.setattr(dc, "cooler_log", lambda _p: d["cooler_log"])
    monkeypatch.setattr(dc.np, "genfromtxt", lambda p, **_k: pub if "exhaust" in str(p) else _line_csv(d))
    monkeypatch.setattr(dc, "patch_series", lambda *_a: np.full(100, 300.0))
    monkeypatch.setattr(dc.ht, "final_residuals", lambda _p: {})
    monkeypatch.setattr(dc, "plot", lambda *_a: (_ for _ in ()).throw(AssertionError("plot reached")))
    with pytest.raises(RuntimeError, match="probes end at iteration 30|authors_file-authors: not this driver's"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved
    assert (root / "results.partial.json").is_file()


def test_run_record_needs_both_windows_filled(tmp_path):
    case = tmp_path / "table1-fine"
    (case / "postProcessing/sensors/0").mkdir(parents=True)
    (case / "case_setup.json").write_text(json.dumps({"grid": "fine", "variant": "table1"}), encoding="utf-8")
    rows = [" ".join([str(i)] + ["300"] * (12 + dc.LINE_N)) for i in (1000, 2500, 4000)]   # 1 sample per window
    (case / "postProcessing/sensors/0/T").write_text("\n".join(rows) + "\n", encoding="utf-8")
    with pytest.raises(ValueError, match="hold 2 probe rows, 2 distinct; need each of the 200"):
        dc.run_record(case, CFG)


def test_smoke_iterations_never_change_the_benchmark_counts(monkeypatch):
    monkeypatch.setattr(sys, "argv", ["dc07", "reduce", "--iterations", "30"])
    seen = {}
    monkeypatch.setattr(dc, "reduce", lambda root, cfg: seen.update(cfg=cfg))
    dc.main()
    assert seen["cfg"]["iterations"] == {"coarse": 4000, "medium": 4000, "fine": 4000, "authors": 1500}
    assert dc.benchmark_iterations() == seen["cfg"]["iterations"]
    assert dc.run_problems(json.loads(RESULTS_PATH.read_text(encoding="utf-8"))["runs"]) == []


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_reduce_accepts_the_five_benchmark_runs(tmp_path, monkeypatch):
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    root = _fake_root(tmp_path, d, {name: rec["manifest"]["iterations"] for name, rec in d["runs"].items()})
    doc, _ = _bench_doc(tmp_path, monkeypatch)
    pub = np.column_stack((CFG["sensors"]["rack_unit"], np.zeros(12), d["published_file"]["previous_column_c"],
                           d["published_file"]["retrofitted_column_c"]))
    monkeypatch.setattr(dc, "sensor_log", lambda _p: d["measured"])
    monkeypatch.setattr(dc, "cooler_log", lambda _p: d["cooler_log"])
    monkeypatch.setattr(dc.np, "genfromtxt", lambda p, **_k: pub if "exhaust" in str(p) else _line_csv(d))
    monkeypatch.setattr(dc, "patch_series", lambda *_a: np.full(100, 300.0))
    monkeypatch.setattr(dc.ht, "final_residuals", lambda _p: {})
    monkeypatch.setattr(dc, "plot", lambda *_a: None)
    out = dc.reduce(root, CFG)
    for n in dc.RUNS:
        assert out["runs"][n]["sensor_c"] == pytest.approx(d["runs"][n]["sensor_c"], abs=1e-3)
    assert json.loads((doc / "results.json").read_text(encoding="utf-8"))["runs"]["authors_file-authors"]["manifest"]["iterations"] == 1500


def _reduce_mocks(monkeypatch, d):
    pub = np.column_stack((CFG["sensors"]["rack_unit"], np.zeros(12), d["published_file"]["previous_column_c"],
                           d["published_file"]["retrofitted_column_c"]))
    monkeypatch.setattr(dc, "sensor_log", lambda _p: d["measured"])
    monkeypatch.setattr(dc, "cooler_log", lambda _p: d["cooler_log"])
    monkeypatch.setattr(dc.np, "genfromtxt", lambda p, **_k: pub if "exhaust" in str(p) else _line_csv(d))
    monkeypatch.setattr(dc, "patch_series", lambda *_a: np.full(100, 300.0))
    monkeypatch.setattr(dc.ht, "final_residuals", lambda _p: {})
    monkeypatch.setattr(dc, "plot", lambda *_a: (_ for _ in ()).throw(AssertionError("plot reached")))


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("keep", [300, 325])     # 300: 3260-3500 old, 3010-3250 missing; 325: all old kept
def test_reduce_refuses_restart_rows_that_overlap(tmp_path, monkeypatch, keep):
    """Review r7 point 1: a restart directory repeating iterations is refused, not averaged twice."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    root = _fake_root(tmp_path, d, {name: rec["manifest"]["iterations"] for name, rec in d["runs"].items()})
    s = root / "table1-fine/postProcessing/sensors"
    p = s / "0/T"
    rows = p.read_text(encoding="utf-8").splitlines(True)
    hot = []
    for row in rows[325:350]:                    # iterations 3260-3500, 1 K hotter
        i, *v = row.split()
        hot.append(" ".join([i] + [str(float(x) + 1) for x in v]) + "\n")
    p.write_text("".join(rows[:keep] + hot), encoding="utf-8")
    (s / "3250").mkdir()
    (s / "3250/T").write_text("".join(rows[325:]), encoding="utf-8")     # restart: 3260-4000
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    _reduce_mocks(monkeypatch, d)
    with pytest.raises(RuntimeError, match="table1-fine: iterations 2010-4000 hold"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved
    assert "table1-fine" not in json.loads((root / "results.partial.json").read_text(encoding="utf-8"))["runs"]


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_reduce_refuses_probe_rows_without_the_line(tmp_path, monkeypatch):
    """Review r7 point 2: rows with the 12 sensors but no line points stop reduce before any write."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    root = _fake_root(tmp_path, d, {name: rec["manifest"]["iterations"] for name, rec in d["runs"].items()})
    p = root / "table1-fine/postProcessing/sensors/0/T"
    rows = p.read_text(encoding="utf-8").splitlines()
    p.write_text("".join(" ".join(r.split()[:13]) + "\n" for r in rows), encoding="utf-8")
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    _reduce_mocks(monkeypatch, d)
    with pytest.raises(RuntimeError, match="table1-fine: 0/T line 1 has 13 columns, need 211"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("key, n", [("line_c", 0), ("line_c", 197), ("sensor_c", 11)])
def test_finish_refuses_records_of_the_wrong_length(tmp_path, monkeypatch, key, n):
    """Review r7 point 2, the recompare path: the shared publication check counts every array."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    assert None in d["runs"]["table1-medium"]["line_c"]       # an out-of-mesh line point stays legal
    d["runs"]["table1-fine"][key] = d["runs"]["table1-fine"][key][:n]
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    monkeypatch.setattr(dc.np, "genfromtxt", lambda *_a, **_k: _line_csv(d))
    monkeypatch.setattr(dc, "plot", lambda *_a: (_ for _ in ()).throw(AssertionError("plot reached")))
    with pytest.raises(RuntimeError, match=f"table1-fine: {key} holds {n} values"):
        dc.finish(tmp_path, CFG, d)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("run, col, value", [("table1-coarse", 3, "-1e300"), ("table1-fine", 1, "nan")])
def test_reduce_refuses_an_unset_sensor(tmp_path, monkeypatch, run, col, value):
    """Review r8 point 1: an unset 24U probe (-VGREAT) or a NaN 20U column stops reduce before any write."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    root = _fake_root(tmp_path, d, {name: rec["manifest"]["iterations"] for name, rec in d["runs"].items()})
    p = root / run / "postProcessing/sensors/0/T"
    rows = [s.split() for s in p.read_text(encoding="utf-8").splitlines()]
    for row in rows:
        row[col] = value                         # column 1 is 20U, 3 is 24U
    p.write_text("".join(" ".join(r) + "\n" for r in rows), encoding="utf-8")
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    _reduce_mocks(monkeypatch, d)
    unit = CFG["sensors"]["rack_unit"][col - 1]
    with pytest.raises(RuntimeError, match=rf"{run}: sensor\(s\) at \[{unit}\]U have \d+ unset or nonfinite"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved
    assert run not in json.loads((root / "results.partial.json").read_text(encoding="utf-8"))["runs"]


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("key, value", [("sensor_c", -1e300), ("sensor_c", float("nan")), ("sensor_c", None),
                                        ("sensor_half_range_k", float("inf")), ("sensor_drift_k", -1e300),
                                        ("line_c", float("nan"))])
def test_finish_refuses_a_record_without_a_reading(tmp_path, monkeypatch, key, value):
    """Review r8 point 1, the recompare path: every reduced value is checked, line nulls stay legal."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    assert None in d["runs"]["table1-medium"]["line_c"]
    d["runs"]["table1-coarse"][key][2] = value
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    monkeypatch.setattr(dc.np, "genfromtxt", lambda *_a, **_k: _line_csv(d))
    monkeypatch.setattr(dc, "plot", lambda *_a: (_ for _ in ()).throw(AssertionError("plot reached")))
    with pytest.raises(RuntimeError, match=rf"table1-coarse: {key} has no finite reading at index \[2\]"):
        dc.finish(tmp_path, CFG, d)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved


def test_run_record_refuses_an_empty_probe_file(tmp_path):
    case = tmp_path / "table1-fine"
    (case / "postProcessing/sensors/0").mkdir(parents=True)
    (case / "case_setup.json").write_text(json.dumps({"grid": "fine", "variant": "table1"}), encoding="utf-8")
    (case / "postProcessing/sensors/0/T").write_text("# Probe 0\n", encoding="utf-8")
    with pytest.raises(ValueError, match="table1-fine: no probe rows"):
        dc.run_record(case, CFG)



# ---- review round 7 of PR 5882 (Codex, 23 Dec 2026) ----

@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_three_times_the_spread_everywhere_leaves_38u_alone():
    """Point 1: the caption's "3 x spread for every sensor" list (20U, 38U) used the GCI at the monotone sensors."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    c, fine = d["comparison"], d["runs"]["table1-fine"]
    band, n = CFG["band"], d["measured"]["samples"]
    beyond = []
    for i, r in enumerate(c["rows"]):
        spread3 = 3 * (max(r["cfd_c"]) - min(r["cfd_c"]))
        u = math.sqrt((spread3 / 2) ** 2 + fine["sensor_half_range_k"][i] ** 2
                      + (band["sensor_accuracy_k"] / math.sqrt(3)) ** 2 + (r["measured_std_k"] / math.sqrt(n)) ** 2)
        if abs(r["E_k"]) - band["coverage_k"] * u > band["per_sensor_k"]:
            beyond.append(r["unit"])
        if r["unit"] == 20:      # 3 x (21.9376 - 21.5043) = 1.2999 K; 1.5 + 1.73910 = 3.23910 K > 2.7686 K
            assert spread3 == pytest.approx(1.2999, abs=1e-3)
            assert band["coverage_k"] * u == pytest.approx(1.73910, abs=1e-4)
    assert beyond == [38]
    assert c["outside_band_beyond_local_uncertainty"] == [20, 38]       # GCI where monotone, spread elsewhere
    assert "outside_band_beyond_screening_diagnostic" not in c
    caption = next(ln for ln in (dc.DOC / "results.md").read_text(encoding="utf-8").splitlines()
                   if ln.startswith("Table 3."))
    assert "for every sensor" not in caption and "spread diagnostic 20U, 38U." in caption
    assert "0 pass, 2 fail, 10 unresolved" in caption and "0 pass, 4 fail, 8 unresolved" in caption


def _cooler_files(case, iters, m=0.5, t=298.0):
    for func, val in (("inrowInletFlow", m), ("inrowInletT", t)):
        d = case / "postProcessing" / func / "0"
        d.mkdir(parents=True, exist_ok=True)
        (d / "surfaceFieldValue.dat").write_text("# Time v\n" + "".join(f"{i} {val}\n" for i in iters),
                                                 encoding="utf-8")


def _real_cooler_root(tmp_path, d):
    """The five benchmark cases with real cooler histories (each run's stored mass flow and return)."""
    last = {name: rec["manifest"]["iterations"] for name, rec in d["runs"].items()}
    root = _fake_root(tmp_path, d, last)
    for name, rec in d["runs"].items():
        _cooler_files(root / name, range(10, last[name] + 1, 10), rec["return_mass_flow_kg_s"],
                      rec["return_c"] + 273.15)
    return root


def _reduce_mocks_real_cooler(monkeypatch, d):
    _reduce_mocks(monkeypatch, d)
    monkeypatch.setattr(dc, "patch_series", REAL_PATCH_SERIES)


REAL_PATCH_SERIES = getattr(dc, "patch_series", None)      # the real reader, kept from before any mock


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_reduce_with_real_cooler_histories_publishes_the_benchmark(tmp_path, monkeypatch):
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    root = _real_cooler_root(tmp_path, d)
    doc, _ = _bench_doc(tmp_path, monkeypatch)
    _reduce_mocks_real_cooler(monkeypatch, d)
    monkeypatch.setattr(dc, "plot", lambda *_a: None)
    out = dc.reduce(root, CFG)
    fine = out["runs"]["table1-fine"]
    assert fine["return_c"] == pytest.approx(d["runs"]["table1-fine"]["return_c"], abs=1e-4)
    assert out["cooler_heat_basis"] == dc.HEAT_PAIRED
    json.loads((doc / "results.json").read_text(encoding="utf-8"), parse_constant=pytest.fail)


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_reduce_refuses_a_set_up_shorter_than_its_manifest(tmp_path, monkeypatch):
    """Point 6: fine set-up 30 iterations, rows 10-30 only, manifest 4000: the benchmark was written."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    root = _real_cooler_root(tmp_path, d)
    case = root / "table1-fine"
    rec = json.loads((case / "case_setup.json").read_text(encoding="utf-8")) | {"iterations": 30}
    (case / "case_setup.json").write_text(json.dumps(rec), encoding="utf-8")
    p = case / "postProcessing/sensors/0/T"
    p.write_text("".join(p.read_text(encoding="utf-8").splitlines(True)[:3]), encoding="utf-8")
    _cooler_files(case, (10, 20, 30), d["runs"]["table1-fine"]["return_mass_flow_kg_s"],
                  d["runs"]["table1-fine"]["return_c"] + 273.15)
    assert json.loads((case / "manifest.json").read_text(encoding="utf-8"))["iterations"] == 4000
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    _reduce_mocks_real_cooler(monkeypatch, d)
    with pytest.raises(RuntimeError, match="table1-fine: manifest records 4000 iterations, the set-up 30"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_reduce_refuses_a_missing_cooler_history_and_writes_no_nan(tmp_path, monkeypatch):
    """Point 6: only iteration 10 in each fine cooler file replaced the report with nan cells."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    root = _real_cooler_root(tmp_path, d)
    _cooler_files(root / "table1-fine", (10,))
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    _reduce_mocks_real_cooler(monkeypatch, d)
    with pytest.raises(RuntimeError, match="table1-fine: the cooler return history"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved
    partial = json.loads((root / "results.partial.json").read_text(encoding="utf-8"), parse_constant=pytest.fail)
    assert "table1-fine" not in partial["runs"] and len(partial["runs"]) == 4


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("change", [{"return_c": float("nan")}, {"cooler_heat_w": None}, "drop return_mass_flow_kg_s",
                                    {"manifest_iterations": 4000.0}, {"manifest_iterations": True}])
def test_run_problems_refuse_missing_cooler_values_and_non_whole_counts(change):
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    rec = d["runs"]["table1-fine"]
    if change == "drop return_mass_flow_kg_s":                      # a fully missing column
        rec.pop("return_mass_flow_kg_s")
    elif "manifest_iterations" in change:
        rec["manifest"]["iterations"] = change["manifest_iterations"]
    else:
        rec |= change
    assert any(p.startswith("table1-fine:") for p in dc.run_problems(d["runs"]))


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_run_problems_take_numpy_integer_counts():
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    for rec in d["runs"].values():
        rec["manifest"]["iterations"] = np.int32(rec["manifest"]["iterations"])
        rec["manifest"]["cells"] = rec["cells"] = np.int64(rec["cells"])
        rec["power_w"] = np.float32(rec["power_w"])
    assert dc.run_problems(d["runs"]) == []


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_stored_heat_basis_is_disclosed():
    """Point 4: the stored runs were reduced as the product of the window means; the captions say so."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    assert "cooler_heat_basis" not in d
    md = (dc.DOC / "results.md").read_text(encoding="utf-8")
    assert "which the stored means cannot recover" in md


# ---- review round 8 of PR 5882 (the second reader, 23 Dec 2026) ----

def _five_runs(tmp_path, monkeypatch):
    """The five benchmark cases, a scratch DOC and the reduce stubs; plotting is stubbed."""
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    root = _fake_root(tmp_path, d, {name: rec["manifest"]["iterations"] for name, rec in d["runs"].items()})
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    _reduce_mocks(monkeypatch, d)
    monkeypatch.setattr(dc, "plot", lambda *_a: None)
    return d, root, doc, saved


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("extra", [{"dc07b_variant": "log_load", "total_power_w": 4432.46647},
                                   {"dc07b_variant": "cooler_balance"}, {"extended_from": 4000}])
def test_reduce_refuses_a_dc07b_run_in_a_base_slot(tmp_path, monkeypatch, extra):
    """Point 1: DC-07b's log_load fine case (4432.47 W) in table1-fine was published as the DC-07 baseline."""
    d, root, doc, saved = _five_runs(tmp_path, monkeypatch)
    rec_path = root / "table1-fine/case_setup.json"
    rec_path.write_text(json.dumps(json.loads(rec_path.read_text(encoding="utf-8")) | extra), encoding="utf-8")
    with pytest.raises(RuntimeError, match="table1-fine: not this driver's table1 fine run"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved
    partial = json.loads((root / "results.partial.json").read_text(encoding="utf-8"), parse_constant=pytest.fail)
    assert "table1-fine" not in partial["runs"] and len(partial["runs"]) == 4


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("wall", ["drop", float("nan"), -1.0, "12.0", True, None])
def test_reduce_refuses_a_manifest_without_a_wall_time(tmp_path, monkeypatch, wall):
    """Point 4: a medium manifest without solver_wall_s raised KeyError after results.json was replaced."""
    d, root, doc, saved = _five_runs(tmp_path, monkeypatch)
    man_path = root / "table1-medium/manifest.json"
    man = json.loads(man_path.read_text(encoding="utf-8"))
    if wall == "drop":
        man.pop("solver_wall_s")
    else:
        man["solver_wall_s"] = wall
    man_path.write_text(json.dumps(man), encoding="utf-8")
    with pytest.raises(RuntimeError, match="table1-medium: no finite solver_wall_s"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_run_problems_take_a_numpy_wall_time():
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    for rec in d["runs"].values():
        rec["manifest"]["solver_wall_s"] = np.float32(rec["manifest"]["solver_wall_s"])
    d["runs"]["table1-fine"]["manifest"]["solver_wall_s"] = np.int32(7)
    assert dc.run_problems(d["runs"]) == []


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_a_failed_plot_leaves_the_stored_files_alone(tmp_path, monkeypatch):
    """Point 4: nothing is replaced until the tables and the figure are made."""
    d, root, doc, saved = _five_runs(tmp_path, monkeypatch)
    monkeypatch.setattr(dc, "plot", lambda *_a: (_ for _ in ()).throw(OSError("plot failed")))
    with pytest.raises(OSError, match="plot failed"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_an_undefined_ratio_is_stored_as_null_and_shown_as_unavailable(tmp_path, monkeypatch):
    """Point 5: medium probes equal to coarse give R = (21.5043 - 21.9376) / 0, stored as a bare Infinity."""
    d, root, doc, _ = _five_runs(tmp_path, monkeypatch)
    for rel in ("postProcessing/sensors/0/T",):
        (root / "table1-medium" / rel).write_bytes((root / "table1-coarse" / rel).read_bytes())
    out = dc.reduce(root, CFG)
    stored = json.loads((doc / "results.json").read_text(encoding="utf-8"), parse_constant=pytest.fail)
    ratios = [r["convergence_ratio"] for r in stored["comparison"]["rows"]]
    assert ratios == [None] * 12 and [r["convergence_ratio"] for r in out["comparison"]["rows"]] == ratios
    rows = [ln for ln in (doc / "results.md").read_text(encoding="utf-8").splitlines() if ln.startswith("| 20 |")]
    assert rows[-1].split(" | ")[3] == "n/a"                         # the R column of the 20U row in Table 3
    dc.retable(tmp_path, CFG)                                         # and the stored null survives a retable
    json.loads((doc / "results.json").read_text(encoding="utf-8"), parse_constant=pytest.fail)


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_retable_reproduces_the_stored_files(tmp_path, monkeypatch):
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    monkeypatch.setattr(dc, "plot", lambda *_a: None)
    dc.retable(tmp_path, CFG)                                         # no ref: the stored authors' line is kept
    for name in ("results.json", "results.md"):                       # text: Windows writes CRLF
        assert (doc / name).read_text(encoding="utf-8") == saved[name].decode("utf-8")


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_retable_keeps_the_stored_grid_decisions(tmp_path, monkeypatch):
    """Point 3's fault in DC-07: retable recomputed R and the monotone decision from 6-figure stored values."""
    doc, _ = _bench_doc(tmp_path, monkeypatch)
    d = json.loads((doc / "results.json").read_text(encoding="utf-8"))
    row = d["comparison"]["rows"][0]
    kept = (row["convergence_ratio"], row["monotone"], row["check"]["monotone_verdict"])
    assert row["monotone"]                                            # 20U is monotone in the stored record
    row["numerical"]["values_fine_to_coarse"] = [1.0, 1.0, 1.0]       # recomputed, R would be undefined
    (doc / "results.json").write_text(json.dumps(d), encoding="utf-8")
    monkeypatch.setattr(dc, "plot", lambda *_a: None)
    out = dc.retable(tmp_path, CFG)
    row = out["comparison"]["rows"][0]
    assert (row["convergence_ratio"], row["monotone"], row["check"]["monotone_verdict"]) == kept


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("change", ["shift", "drop", "nan", "int32", "string"])
def test_finish_and_retable_need_the_configured_units(tmp_path, monkeypatch, change):
    """Point 2 in DC-07: the units and means of the measured record must be the 12 configured sensors."""
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    d = json.loads((doc / "results.json").read_text(encoding="utf-8"))
    meas = d["measured"]
    if change == "shift":
        meas["unit"] = [u + 2 for u in meas["unit"]]
    elif change == "drop":
        meas["mean_c"] = meas["mean_c"][:-1]
    elif change == "nan":
        meas["mean_c"][3] = float("nan")
    elif change == "int32":
        meas["unit"] = [np.int32(u) for u in meas["unit"]]
    else:
        meas["unit"] = [str(u) for u in meas["unit"]]
    monkeypatch.setattr(dc.np, "genfromtxt", lambda *_a, **_k: _line_csv(d))
    monkeypatch.setattr(dc, "plot", lambda *_a: None)
    if change == "int32":                                             # NumPy integers are the same units
        assert dc.measured_problems(meas, CFG) == []
        return
    assert dc.measured_problems(meas, CFG)
    with pytest.raises(RuntimeError, match="measured"):
        dc.finish(tmp_path, CFG, json.loads(json.dumps(d)))
    (doc / "results.json").write_text(json.dumps(d), encoding="utf-8")
    stored = (doc / "results.json").read_bytes()
    with pytest.raises(RuntimeError, match="measured"):
        dc.retable(tmp_path, CFG)
    assert (doc / "results.json").read_bytes() == stored
    assert (doc / "results.md").read_bytes() == saved["results.md"]