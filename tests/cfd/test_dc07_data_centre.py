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
    path.write_text("\n".join(rows) + "\n")
    out = dc.sensor_log(path)
    assert out["unit"] == [34, 42]
    assert out["mean_c"] == pytest.approx([32.7, 24.2])
    assert out["samples"] == 2


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_stored_comparison_is_consistent():
    res = json.loads(RESULTS_PATH.read_text())
    meas = res["measured"]
    assert meas["samples"] == 721 and meas["unit"] == CFG["sensors"]["rack_unit"]
    assert meas["mean_c"][7] == pytest.approx(32.95, abs=0.01)    # 34U, door-closed log
    comp = res["comparison"]
    band = CFG["band"]
    for row in comp["rows"]:
        assert row["E_k"] == pytest.approx(row["cfd_c"][-1] - row["measured_c"], abs=1e-4)
        check = dc.interval_check(row["E_k"], row["check"]["u_num"], row["check"]["u_D"], band["per_sensor_k"],
                                  band["coverage_k"])
        assert check["verdict"] == row["check"]["local_verdict"]
        assert row["check"]["verdict"] == (check["verdict"] if row["grid_requirement_met"] else "unresolved")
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
    path.write_text(text)
    dc.wall_type(path, "solids")
    out = path.read_text()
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
    top = res["authors_cfd_z_range_m"][1]
    assert top == pytest.approx(1.9)
    z = CFG["sensors"]["Z_m"]
    assert [v is None for v in res["authors_cfd_c"]] == [zi > top for zi in z] == [False] * 11 + [True]
    e = np.array(res["authors_cfd_c"][:11]) - np.array(res["measured"]["mean_c"][:11])
    s = res["comparison"]["error_summary"]["authors' CFD line (OpenFOAM 8)"]
    # reviewer's figures without 42U: MAE 1.974 K, bias -0.351 K, max 5.521 K, 6 of 11 within 1.5 K
    assert (s["sensors_compared"], s["within_1p5_k"]) == (11, 6)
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
    assert math.isnan(dc.patch_value(tmp_path, "inrowInletFlow"))
    (out / "surfaceFieldValue.dat").write_text("# Time sum(phi)\n10 0.4\n20 nan\n")
    assert math.isnan(dc.patch_value(tmp_path, "inrowInletFlow"))
    (out / "surfaceFieldValue.dat").write_text("# Time sum(phi)\n10 0.4\n20 0.6\n")
    assert dc.patch_value(tmp_path, "inrowInletFlow") == pytest.approx(0.5)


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
    assert not any(r["grid_requirement_met"] for r in rows.values())
    assert comp["mean_bias"]["verdict"] == "unresolved" and comp["rung"] == "unresolved"
    assert comp["outside_band_beyond_uncertainty"] == []
    again = dc.apply_grid_requirement(json.loads(json.dumps(comp)), gs["cells"])   # idempotent on a stored record
    for key in ("verdict_counts", "monotone_verdict_counts", "local_verdict_counts", "rung"):
        assert again[key] == comp[key]


def test_a_constant_ratio_grid_set_keeps_the_ladder_verdict():
    comp = json.loads(RESULTS_PATH.read_text())["comparison"] if RESULTS_PATH.is_file() else None
    if comp is None:
        pytest.skip("no stored results")
    # 1.5^3 = 3.375: 100 000, 337 500, 1 139 062 cells give ratios 1.5 and 1.4999999
    out = dc.apply_grid_requirement(json.loads(json.dumps(comp)), [100000, 337500, 1139062])
    assert out["grid_set"]["met"]
    assert out["verdict_counts"] == out["monotone_verdict_counts"] == {"pass": 0, "fail": 2, "unresolved": 10}
    assert out["rung"] == "fail"
    assert not dc.grid_set([100000, 120000, 144000])["met"]          # constant 1.2^(1/3) = 1.063 < 1.3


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


def test_setup_replaces_its_own_case(tmp_path, monkeypatch):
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
