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
        check = dc.interval_check(row["E_k"], row["check"]["u_num"], row["check"]["u_D"], band["per_sensor_k"],
                                  band["coverage_k"])
        assert check["verdict"] == row["check"]["verdict"]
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
    comp = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))["comparison"]
    assert comp["verdict_counts"] == {"pass": 0, "fail": 2, "unresolved": 10}
    assert comp["grid_status_counts"] == {"monotone": 2, "oscillatory": 8, "no order": 2}
    by = {r["unit"]: r for r in comp["rows"]}
    assert by[24]["check"]["verdict"] == by[26]["check"]["verdict"] == "unresolved"
    assert [u for u, r in by.items() if r["check"]["verdict"] == "fail"] == [20, 36]
    assert by[38]["numerical"]["U_num_k"] is None
    assert comp["outside_band_beyond_uncertainty"] == [20]
    assert comp["rung"] == "fail"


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
        _write_t(case, _fixed(CFG["cooler"]["supply_k"]))     # the supply boundary setup writes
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
    monkeypatch.setattr(dc, "patch_value", lambda *_a: 300.0)
    monkeypatch.setattr(dc.ht, "final_residuals", lambda _p: {})
    monkeypatch.setattr(dc, "plot", lambda *_a: (_ for _ in ()).throw(AssertionError("plot reached")))
    with pytest.raises(RuntimeError, match="probes end at iteration 30|authors_file-authors: holds"):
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
    monkeypatch.setattr(dc, "patch_value", lambda *_a: 300.0)
    monkeypatch.setattr(dc.ht, "final_residuals", lambda _p: {})
    monkeypatch.setattr(dc, "plot", lambda _c, _o, dest: (dest / "profiles.png").write_bytes(b"png"))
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
    monkeypatch.setattr(dc, "patch_value", lambda *_a: 300.0)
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


# ---- #5964: time basis of the measured means, atomic report writes ----
@pytest.mark.parametrize("meas, want", [
    ({"start": "2022-06-03 12:40:00", "end": "2022-06-03 14:40:00", "samples": 721}, "2 h mean (721 samples"),
    ({"start": "2022-06-03 12:40:00", "end": "2022-06-03 12:40:10", "samples": np.int32(2)}, "10 s mean (2 samples"),
    ({"start": "2022-06-03 12:40:00", "end": "2022-06-03 12:55:00", "samples": 91}, "15 min mean (91 samples"),
    ({"samples": 3}, "mean over an unrecorded window (3 samples"),
    ({"start": "not a time", "end": float("nan"), "samples": 5}, "mean over an unrecorded window (5 samples"),
])
def test_measured_window_states_the_span_averaged(meas, want):
    assert dc.measured_window(meas).startswith(want)


def test_tables_label_the_window_actually_averaged(tmp_path, monkeypatch):
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    d["measured"].update(start="2022-06-03 12:40:00", end="2022-06-03 12:40:10", samples=2)
    monkeypatch.setattr(dc, "DOC", tmp_path)
    dc.write_tables(CFG, d)
    text = (tmp_path / "results.md").read_text(encoding="utf-8")
    assert "2-hour" not in text and "721 samples" not in text
    assert text.count("10 s mean (2 samples") == 2           # Table 2 and Table 4 captions


def test_cooler_log_records_its_window(tmp_path):
    rows = ["192.168.0.2 SERVER VALUES"]
    for t, s in enumerate([20.9, 21.1]):
        rows.append("{'2022-06-03 12:40:%02d': [{'airIRG2GroupStatusAirFlowMetric[L/s]': 8.0}, "
                    "{'SupplyAirTemp[C]': %s}]}" % (10 * t, s))
    path = tmp_path / "cooler.txt"
    path.write_text("\n".join(rows) + "\n", encoding="utf-8")
    out = dc.cooler_log(path)
    assert out["supply_c"] == pytest.approx(21.0)
    assert (out["start"], out["end"], out["samples"]) == ("2022-06-03 12:40:00", "2022-06-03 12:40:10", 2)
    assert dc.measured_window(out).startswith("10 s mean (2 samples")


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_a_late_write_failure_leaves_the_stored_report_whole(tmp_path, monkeypatch):
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    d["cooler_log"]["supply_c"] += 1.0                         # results.json would differ if written
    d["measured"]["end"] = "2022-06-03 12:40:10"               # so would results.md
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    monkeypatch.setattr(dc.np, "genfromtxt", lambda *_a, **_k: _line_csv(d))
    monkeypatch.setattr(dc, "plot", lambda *_a: (_ for _ in ()).throw(OSError("disk full")))
    with pytest.raises(OSError, match="disk full"):
        dc.finish(tmp_path, CFG, d)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved
    assert sorted(p.name for p in doc.parent.iterdir()) == ["doc"]     # no staging directory left behind


# ---- #5964 point 1: the run's own supply boundary, never the current configuration ----
def _write_t(case, outlet):
    """0/T as setup writes it, with ``outlet`` as the inrowOutlet entry (None: no such entry)."""
    patches = {f'"{dc.WALLS}"': {"type": "zeroGradient"}, '"inrowInlet"': {"type": "zeroGradient"}}
    if outlet is not None:
        patches['"inrowOutlet"'] = outlet
    dc.ht.write_field(case / "0/T", "scalar", "[0 0 0 1 0 0 0]", "uniform 300", patches)


def _supply_case(tmp_path, monkeypatch, outlet):
    """A finished table1-fine case that passes every probe check; its 0/T inrowOutlet entry is ``outlet``."""
    case = tmp_path / "table1-fine"
    (case / "postProcessing/sensors/0").mkdir(parents=True)
    (case / "case_setup.json").write_text(json.dumps(
        {"grid": "fine", "variant": "table1", "servers": [], "total_power_w": 2000.0, "mesh": {"cells": 8}}),
        encoding="utf-8")
    (case / "manifest.json").write_text("{}", encoding="utf-8")
    rows = [" ".join([str(i)] + ["300"] * (12 + dc.LINE_N)) for i in range(10, 4001, 10)]
    (case / "postProcessing/sensors/0/T").write_text("\n".join(rows) + "\n", encoding="utf-8")
    if outlet != "no file":
        _write_t(case, outlet)
    monkeypatch.setattr(dc, "patch_value", lambda _c, fn: 0.5 if fn.endswith("Flow") else 300.0)
    monkeypatch.setattr(dc.ht, "final_residuals", lambda _p: {})
    return case


def _fixed(value):
    return {"type": "fixedValue", "value": f"uniform {value}"}


@pytest.mark.parametrize("outlet, why", [
    (_fixed(CFG["cooler"]["supply_k"] + 3.0), "differs from the configured"),
    (_fixed(float("nan")), "not a finite"),
    ({"type": "fixedValue"}, "no uniform value"),                       # the value entry missing entirely
    ({"type": "zeroGradient", "value": "uniform 291"}, "not fixedValue"),
    (None, "no inrowOutlet entry"),
    ("no file", "no 0/T file"),
])
def test_run_record_withholds_a_run_whose_supply_cannot_be_established(tmp_path, monkeypatch, outlet, why):
    case = _supply_case(tmp_path, monkeypatch, outlet)
    with pytest.raises(ValueError, match=f"table1-fine: supply boundary: {why}"):
        dc.run_record(case, CFG)


@pytest.mark.parametrize("supply", [CFG["cooler"]["supply_k"], np.int32(291)])
def test_run_record_takes_the_duty_from_the_recorded_supply(tmp_path, monkeypatch, supply):
    cfg = json.loads(json.dumps(CFG))
    cfg["cooler"]["supply_k"] = supply                          # NumPy integer from a caller is accepted
    case = _supply_case(tmp_path, monkeypatch, _fixed(supply))
    rec = dc.run_record(case, cfg)
    assert rec["supply_c"] == pytest.approx(float(supply) - 273.15, rel=1e-12, abs=0)
    assert rec["cooler_heat_w"] == pytest.approx(0.5 * CFG["air"]["cp"] * (300.0 - float(supply)), rel=1e-12, abs=0)


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_reduce_withholds_the_comparison_when_a_run_had_another_supply(tmp_path, monkeypatch):
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    root = _fake_root(tmp_path, d, {name: rec["manifest"]["iterations"] for name, rec in d["runs"].items()})
    _write_t(root / "table1-coarse", _fixed(CFG["cooler"]["supply_k"] - 2.5))
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    _reduce_mocks(monkeypatch, d)
    with pytest.raises(RuntimeError, match="table1-coarse: supply boundary: differs from the configured"):
        dc.reduce(root, CFG)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved


# ---- PR #6152 round 2: only the active (uncommented) supply counts, as OpenFOAM reads it ----
def _raw_outlet_case(tmp_path, monkeypatch, body):
    """A _supply_case whose 0/T inrowOutlet entry is the raw text ``body`` (comments kept verbatim)."""
    case = _supply_case(tmp_path, monkeypatch, {"type": "fixedValue"})
    path = case / "0/T"
    text = path.read_text(encoding="utf-8")
    head, tail = text.split('"inrowOutlet"', 1)
    path.write_text(head + body + tail.split("}", 1)[1], encoding="utf-8")
    return case


def _cfg_supply(k):
    cfg = json.loads(json.dumps(CFG))
    cfg["cooler"]["supply_k"] = k
    return cfg


COMMENTED_291_ACTIVE_294 = '''"inrowOutlet"
    {
        type fixedValue;
        /*
        value uniform 291;
        */
        value uniform 294;
    }'''


@pytest.mark.parametrize("body, why", [
    (COMMENTED_291_ACTIVE_294, "differs from the configured supply: 0/T 294.0 K"),       # the second reader's repro
    ('"inrowOutlet"\n{\n type fixedValue;\n // value uniform 291;\n value uniform 294;\n}',
     "differs from the configured supply: 0/T 294.0 K"),
    ('"inrowOutlet"\n{\n type fixedValue;\n value uniform 291; /* 294 */ value uniform 294;\n}',
     "2 active values"),                                                                   # two values on one line
    ('"inrowOutlet"\n{\n type fixedValue;\n value uniform 291;\n value uniform 294;\n}', "2 active values"),
    ('"inrowOutlet"\n{\n type fixedValue;\n value uniform 291;\n /* never closed\n}', "unclosed /\\* comment"),
    ('/* "inrowOutlet"\n{\n type fixedValue;\n value uniform 291;\n} */', "no inrowOutlet entry"),
    ('"inrowOutlet"\n{\n type fixedValue;\n type zeroGradient;\n value uniform 291;\n}', "not fixedValue"),
    ('"inrowOutlet"\n{\n // type fixedValue;\n type zeroGradient;\n value uniform 291;\n}', "not fixedValue"),
    ('"inrowOutlet"\n{\n type fixedValue; value nonuniform List<scalar> 1(291);\n}', "no uniform value"),
    ('"inrowOutlet"\n{\n type fixedValue; value uniform 291 K;\n}', "no uniform value"),
    ('"inrowOutlet"\n{\n type fixedValue;\n value uniform 291;\n}\n"inrowOutlet"\n{\n type fixedValue;\n'
     ' value uniform 294;\n}', "2 active inrowOutlet entries"),
])
def test_run_record_reads_only_the_active_supply(tmp_path, monkeypatch, body, why):
    case = _raw_outlet_case(tmp_path, monkeypatch, body)
    with pytest.raises(ValueError, match=f"table1-fine: supply boundary: {why}"):
        dc.run_record(case, _cfg_supply(291.0))


@pytest.mark.parametrize("body", [
    '"inrowOutlet"\n{\n type fixedValue;\n /*\n value uniform 294;\n */\n value uniform 291;\n}',
    '"inrowOutlet"\n{\n type fixedValue; // set by setup\n // value uniform 294;\n value uniform 291; // K\n}',
])
def test_a_commented_alternative_does_not_hide_the_active_supply(tmp_path, monkeypatch, body):
    rec = dc.run_record(_raw_outlet_case(tmp_path, monkeypatch, body), _cfg_supply(np.int32(291)))
    assert rec["supply_c"] == pytest.approx(291.0 - 273.15, rel=1e-12, abs=0)            # 17.85 C
    assert rec["cooler_heat_w"] == pytest.approx(4500.0, rel=1e-12, abs=0)            # 0.5 * 1000 * (300 - 291)


def test_the_duty_uses_the_recorded_supply_not_the_configured_one(tmp_path, monkeypatch):
    """0/T 291.0000005 K within the 1e-6 K text tolerance of a configured 291 K: the recorded value is used."""
    rec = dc.run_record(_supply_case(tmp_path, monkeypatch, _fixed("291.0000005")), _cfg_supply(291.0))
    assert rec["supply_c"] == pytest.approx(17.8500005, rel=1e-12, abs=0)
    assert rec["cooler_heat_w"] == pytest.approx(4499.99975, rel=1e-12, abs=0)       # 0.5 * 1000 * 8.9999995


NESTED_291_PATCH_294 = '''"inrowOutlet"
    {
        type fixedValue;
        reference { type fixedValue; value uniform 291; }
        value uniform 294;
    }'''


def test_nested_value_is_not_the_supply(tmp_path, monkeypatch):
    """Second reader's round-3 repro: a nested dict's ``value`` must not stand in for the patch's own
    value (294 K here, 3 K above case.yaml), which would book 4,500 W instead of 3,000 W."""
    case = _raw_outlet_case(tmp_path, monkeypatch, NESTED_291_PATCH_294)
    with pytest.raises(ValueError, match="supply boundary"):
        dc.run_record(case, _cfg_supply(291.0))


@pytest.mark.parametrize("body", [
    NESTED_291_PATCH_294.replace("294", "291"),                                    # nested, patch value agrees
    '"inrowOutlet"\n    {\n        type fixedValue;\n        sub { inner { x 1; } }\n        value uniform 291;\n    }',
    '"inrowOutlet"\n    {\n        type fixedValue;\n        value uniform 291;\n        extra { a 1;\n    }',   # unbalanced
])
def test_a_nested_or_unbalanced_supply_entry_is_refused(tmp_path, monkeypatch, body):
    case = _raw_outlet_case(tmp_path, monkeypatch, body)
    with pytest.raises(ValueError, match="supply boundary.*(nested|unbalanced|unclosed)"):
        dc.run_record(case, _cfg_supply(np.int32(291)))


def test_an_entry_never_closed_is_refused(tmp_path):
    """0/T cut off inside the inrowOutlet entry: no closing brace anywhere after it."""
    case = tmp_path / "cut"
    (case / "0").mkdir(parents=True)
    (case / "0/T").write_text('boundaryField\n{\n"inrowOutlet"\n{\n type fixedValue;\n value uniform 291;\n',
                              encoding="utf-8")
    with pytest.raises(ValueError, match="supply boundary: unbalanced braces"):
        dc.recorded_supply_k(case, np.int32(291))


# ---- PR #6152 round 4: the supply is boundaryField -> inrowOutlet -> value, whatever the line breaks ----
def test_saved_outlet_is_not_the_supply(tmp_path, monkeypatch):
    """Second reader's round-4 repro: a saved 291 K entry outside boundaryField, with the real 294 K patch on
    one line, must not stand in for the patch (4,500 W booked instead of 500 * 6 = 3,000 W)."""
    case = _supply_case(tmp_path, monkeypatch, _fixed(294))
    path = case / "0/T"
    head, body = path.read_text(encoding="utf-8").split("boundaryField")
    saved = "reference {\n    inrowOutlet { type fixedValue; value uniform 291; }\n}\n"
    path.write_text(head + saved + "boundaryField " + " ".join(body.split()), encoding="utf-8")
    with pytest.raises(ValueError, match="supply boundary"):
        dc.run_record(case, _cfg_supply(291.0))


def _one_line_case(tmp_path, monkeypatch, supply, before=""):
    """A _supply_case with the whole of 0/T on one line, ``before`` inserted ahead of boundaryField."""
    case = _supply_case(tmp_path, monkeypatch, _fixed(supply))
    path = case / "0/T"
    head, body = path.read_text(encoding="utf-8").split("boundaryField")
    path.write_text(" ".join((head + before + " boundaryField" + body).split()), encoding="utf-8")
    return case


@pytest.mark.parametrize("supply", [291, np.int32(291), "291.0"])
def test_the_supply_is_read_from_boundary_field_on_one_line(tmp_path, monkeypatch, supply):
    rec = dc.run_record(_one_line_case(tmp_path, monkeypatch, supply), _cfg_supply(np.int32(291)))
    assert rec["supply_c"] == pytest.approx(17.85, rel=1e-12, abs=0)                    # 291 - 273.15
    assert rec["cooler_heat_w"] == pytest.approx(4500.0, rel=1e-12, abs=0)             # 0.5 * 1000 * 9


def test_a_saved_outlet_beside_the_real_one_does_not_shift_the_duty(tmp_path, monkeypatch):
    """Saved 294 K outside boundaryField, real 291 K inside: the real patch is read, 4,500 W."""
    saved = "reference { inrowOutlet { type fixedValue; value uniform 294; } }"
    rec = dc.run_record(_one_line_case(tmp_path, monkeypatch, 291, saved), _cfg_supply(291.0))
    assert rec["cooler_heat_w"] == pytest.approx(4500.0, rel=1e-12, abs=0)


@pytest.mark.parametrize("text, why", [
    ("FoamFile { version 2.0; } inrowOutlet { type fixedValue; value uniform 291; }", "no boundaryField dictionary"),
    ("boundaryField { } boundaryField { inrowOutlet { type fixedValue; value uniform 291; } }",
     "2 boundaryField entries"),
    ("boundaryField uniform 291;", "no boundaryField dictionary"),
    ("boundaryField { inrowOutlet uniform 291; }", "inrowOutlet is not a dictionary"),
    ("boundaryField { inrowOutlet { type fixedValue; value uniform 291; } } }", "unbalanced braces"),
    ("boundaryField { #include \"saved\" inrowOutlet { type fixedValue; value uniform 291; } }",
     "cannot establish"),
    ("boundaryField { inrowOutlet { $saved; type fixedValue; value uniform 291; } }", "cannot establish"),
    ("boundaryField { inrowOutlet { type fixedValue value uniform 291; } }", "not fixedValue"),
    ("boundaryField { inrow Outlet { type fixedValue; value uniform 291; } }", "cannot establish"),
    ("boundaryField { inrowOutlet { type fixedValue; value uniform 291 } }", "cannot establish"),
    ('boundaryField { "inrowOutlet { type fixedValue; value uniform 291; } }', "cannot establish"),
    ("boundaryField { inrowOutlet { type fixedValue; value uniform nan; } }", "not a finite"),
    ("", "no boundaryField dictionary"),
])
def test_a_0t_whose_structure_cannot_be_established_is_refused(tmp_path, text, why):
    (tmp_path / "0").mkdir()
    (tmp_path / "0/T").write_text(text, encoding="utf-8")
    with pytest.raises(ValueError, match=f"supply boundary: {why}"):
        dc.recorded_supply_k(tmp_path, np.int32(291))


# ---- #6044 after-merge read: per-metric cooler windows, all-or-nothing report replacement ----
def _cooler_file(tmp_path, records):
    rows = ["192.168.0.2 SERVER VALUES"]
    rows += ["{%r: [%s]}" % (stamp, ", ".join("{%r: %s}" % kv for kv in vals.items())) for stamp, vals in records]
    path = tmp_path / "cooler.txt"
    path.write_text("\n".join(rows) + "\n", encoding="utf-8")
    return path


def test_cooler_window_counts_only_the_readings_each_mean_holds(tmp_path):
    # 12:40:00 holds only the flow; :10 and :20 only the supply: (20.9 + 21.1) / 2 = 21.0 degC over 2 samples, 10 s
    path = _cooler_file(tmp_path, [("2022-06-03 12:40:00", {"airIRG2GroupStatusAirFlowMetric[L/s]": 8}),
                                   ("2022-06-03 12:40:10", {"SupplyAirTemp[C]": 20.9}),
                                   ("2022-06-03 12:40:20", {"SupplyAirTemp[C]": 21.1})])
    out = dc.cooler_log(path)
    assert out["supply_c"] == pytest.approx(21.0)
    assert out["flow_metric"] == 8.0
    assert out["windows"]["supply_c"] == {"start": "2022-06-03 12:40:10", "end": "2022-06-03 12:40:20", "samples": 2}
    assert out["windows"]["flow_metric"] == {"start": "2022-06-03 12:40:00", "end": "2022-06-03 12:40:00", "samples": 1}
    assert "samples" not in out and "start" not in out    # no shared window: the metrics cover different stamps
    assert dc.measured_window(out["windows"]["supply_c"]).startswith("10 s mean (2 samples")


def test_cooler_window_skips_a_non_finite_reading(tmp_path):
    # 1e999 parses as inf: (20.9 + 21.1) / 2 = 21.0 over :00 and :20; the flow, 8 at all three, keeps 3 stamps
    path = _cooler_file(tmp_path, [
        ("2022-06-03 12:40:00", {"SupplyAirTemp[C]": 20.9, "airIRG2GroupStatusAirFlowMetric[L/s]": 8}),
        ("2022-06-03 12:40:10", {"SupplyAirTemp[C]": "1e999", "airIRG2GroupStatusAirFlowMetric[L/s]": 8}),
        ("2022-06-03 12:40:20", {"SupplyAirTemp[C]": 21.1, "airIRG2GroupStatusAirFlowMetric[L/s]": 8})])
    out = dc.cooler_log(path)
    assert out["supply_c"] == pytest.approx(21.0)
    assert out["windows"]["supply_c"]["samples"] == 2
    assert out["windows"]["flow_metric"]["samples"] == 3
    assert "samples" not in out


def test_cooler_means_take_numpy_numbers_and_refuse_nan_and_flags():
    recs = [("2022-06-03 12:40:00", {"SupplyAirTemp[C]": np.float64("nan"), "GroupStatusAirFlowMetric": np.int64(8),
                                     "ReturnAirTemp[C]": True}),
            ("2022-06-03 12:40:10", {"SupplyAirTemp[C]": np.float32(21.0), "GroupStatusAirFlowMetric": np.int32(8),
                                     "ReturnAirTemp[C]": np.bool_(True)})]
    out = dc.cooler_means(recs)
    assert out["flow_metric"] == 8.0 and type(out["flow_metric"]) is float      # (8 + 8) / 2
    assert out["supply_c"] == pytest.approx(21.0)
    assert out["windows"]["supply_c"]["samples"] == 1 and out["windows"]["flow_metric"]["samples"] == 2
    assert "return_c" not in out and "return_c" not in out["windows"]          # flags are not readings
    assert "cool_output" not in out and "cool_output" not in out["windows"]    # a fully missing column
    json.dumps(out)                                                            # every value is a plain type


def test_cooler_shared_window_needs_the_same_stamps_for_every_mean(tmp_path):
    # complete fixture: flow (8 + 8) / 2 = 8 L/s and supply 21.0 degC over the same two stamps, 10 x 0 and 10 x 1 s
    path = _cooler_file(tmp_path, [
        ("2022-06-03 12:40:00", {"airIRG2GroupStatusAirFlowMetric[L/s]": 8.0, "SupplyAirTemp[C]": 20.9}),
        ("2022-06-03 12:40:10", {"airIRG2GroupStatusAirFlowMetric[L/s]": 8.0, "SupplyAirTemp[C]": 21.1})])
    out = dc.cooler_log(path)
    assert out["flow_metric"] == 8.0
    assert (out["start"], out["end"], out["samples"]) == ("2022-06-03 12:40:00", "2022-06-03 12:40:10", 2)
    assert "return_c" not in out["windows"]


def test_an_empty_cooler_log_reports_no_window(tmp_path):
    out = dc.cooler_log(_cooler_file(tmp_path, []))
    assert out == {"windows": {}}


def _failing_replace(monkeypatch, dst, *, when):
    """os.replace that raises PermissionError for ``dst`` on the calls ``when`` picks; the others run."""
    real, calls = dc.os.replace, []

    def replace(src, d):
        if Path(d) == dst:
            calls.append(src)
            if when(len(calls), Path(src)):
                raise PermissionError(f"denied: {d}")
        return real(src, d)
    monkeypatch.setattr(dc.os, "replace", replace)


def _changed_results(tmp_path, monkeypatch):
    d = json.loads(RESULTS_PATH.read_text(encoding="utf-8"))
    d["cooler_log"]["supply_c"] += 1.0                         # 20.97 -> 21.97 degC: results.json differs
    d["measured"]["end"] = "2022-06-03 12:40:10"               # results.md differs
    monkeypatch.setattr(dc.np, "genfromtxt", lambda *_a, **_k: _line_csv(d))
    monkeypatch.setattr(dc, "plot", lambda _c, _o, dest: (dest / "profiles.png").write_bytes(b"new plot"))
    return d


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
@pytest.mark.parametrize("target", BENCH_FILES)
def test_a_failed_move_leaves_every_previous_file(tmp_path, monkeypatch, target):
    d = _changed_results(tmp_path, monkeypatch)
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    _failing_replace(monkeypatch, doc / target, when=lambda n, _src: n == 1)   # the forward move only
    with pytest.raises(PermissionError, match=target):
        dc.finish(tmp_path, CFG, d)
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == saved
    assert sorted(p.name for p in doc.parent.iterdir()) == ["doc"]


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_a_failed_move_removes_a_file_that_was_not_there_before(tmp_path, monkeypatch):
    d = _changed_results(tmp_path, monkeypatch)
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    (doc / "results.md").unlink()
    _failing_replace(monkeypatch, doc / "profiles.png", when=lambda n, _src: n == 1)
    with pytest.raises(PermissionError):
        dc.finish(tmp_path, CFG, d)
    assert sorted(p.name for p in doc.iterdir()) == ["profiles.png", "results.json"]
    assert {n: (doc / n).read_bytes() for n in ("results.json", "profiles.png")} == \
        {n: saved[n] for n in ("results.json", "profiles.png")}


@pytest.mark.skipif(not RESULTS_PATH.is_file(), reason="no stored results")
def test_a_failed_rollback_keeps_the_previous_bytes_and_says_where(tmp_path, monkeypatch):
    d = _changed_results(tmp_path, monkeypatch)
    doc, saved = _bench_doc(tmp_path, monkeypatch)
    _failing_replace(monkeypatch, doc / "profiles.png", when=lambda n, _src: n == 1)
    _failing_replace(monkeypatch, doc / "results.json", when=lambda n, _src: n == 2)  # the restore of move one
    with pytest.raises(RuntimeError, match="previous report kept in") as err:
        dc.finish(tmp_path, CFG, d)
    kept = Path(str(err.value).split("previous report kept in ")[1].split(";")[0])
    assert (kept / "results.json").read_bytes() == saved["results.json"]
    assert (doc / "results.md").read_bytes() == saved["results.md"]          # restored
    assert (doc / "profiles.png").read_bytes() == saved["profiles.png"]      # never replaced


# ---- #6144 round 2: interrupts during the report replacement; out-of-order stamps ----
def _old_doc(tmp_path, monkeypatch):
    """A scratch DOC holding b"old" in each report file, with writers that emit b"new"."""
    doc = tmp_path / "doc"
    doc.mkdir()
    for name in BENCH_FILES:
        (doc / name).write_bytes(b"old")
    monkeypatch.setattr(dc, "DOC", doc)
    monkeypatch.setattr(dc.ht, "write_json", lambda path, _o: Path(path).write_bytes(b"new"))
    monkeypatch.setattr(dc, "write_tables", lambda _c, _o, dest: (dest / "results.md").write_bytes(b"new"))
    monkeypatch.setattr(dc, "plot", lambda _c, _o, dest: (dest / "profiles.png").write_bytes(b"new"))
    return doc


def _replace_hook(monkeypatch, hook):
    """os.replace that calls ``hook(src, dst, n, real)`` with the per-destination call count ``n``."""
    real, calls = dc.os.replace, {}

    def replace(src, dst):
        n = calls[Path(dst).name] = calls.get(Path(dst).name, 0) + 1
        return hook(Path(src), Path(dst), n, real)
    monkeypatch.setattr(dc.os, "replace", replace)


@pytest.mark.parametrize("target", BENCH_FILES)
def test_an_interrupt_after_a_committed_move_puts_back_every_file(tmp_path, monkeypatch, target):
    # the rename has committed but the next statement has not run: the moment the second reader traced
    doc = _old_doc(tmp_path, monkeypatch)

    def hook(src, dst, n, real):
        real(src, dst)
        if dst == doc / target and n == 1:
            raise KeyboardInterrupt
    _replace_hook(monkeypatch, hook)
    with pytest.raises(KeyboardInterrupt):
        dc.publish({}, {})
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == dict.fromkeys(BENCH_FILES, b"old")
    assert sorted(p.name for p in doc.parent.iterdir()) == ["doc"]     # verified rollback: staging removed


def test_an_interrupt_during_the_rollback_keeps_the_backup_and_names_it(tmp_path, monkeypatch):
    # move three is denied; the first restore (results.json) is interrupted
    doc = _old_doc(tmp_path, monkeypatch)

    def hook(src, dst, n, real):
        if dst == doc / "profiles.png" and n == 1:
            raise PermissionError(f"denied: {dst}")
        if dst == doc / "results.json" and n == 2:
            raise KeyboardInterrupt
        return real(src, dst)
    _replace_hook(monkeypatch, hook)
    with pytest.raises(KeyboardInterrupt) as err:
        dc.publish({}, {})
    note = " ".join(getattr(err.value, "__notes__", []))
    assert "previous report kept in" in note
    kept = Path(note.split("previous report kept in ")[1].split(";")[0])
    assert {n: (kept / n).read_bytes() for n in BENCH_FILES} == dict.fromkeys(BENCH_FILES, b"old")


def test_a_clean_publish_replaces_all_three_and_leaves_no_staging(tmp_path, monkeypatch):
    doc = _old_doc(tmp_path, monkeypatch)
    dc.publish({}, {})
    assert {n: (doc / n).read_bytes() for n in BENCH_FILES} == dict.fromkeys(BENCH_FILES, b"new")
    assert sorted(p.name for p in doc.parent.iterdir()) == ["doc"]


@pytest.mark.parametrize("order", [(0, 2, 1), (2, 1, 0)])
def test_cooler_window_runs_from_the_earliest_to_the_latest_reading(order):
    # 20.9, 21.1, 21.0 degC at :00, :20, :10: mean 63 / 3 = 21.0 degC, flow 24 / 3 = 8 L/s, :00 to :20 = 20 s
    rows = [("2022-06-03 12:40:00", 20.9), ("2022-06-03 12:40:10", 21.0), ("2022-06-03 12:40:20", 21.1)]
    recs = [(rows[i][0], {"SupplyAirTemp[C]": rows[i][1], "GroupStatusAirFlowMetric": 8}) for i in order]
    out = dc.cooler_means(recs)
    assert out["supply_c"] == pytest.approx(21.0) and out["flow_metric"] == 8.0
    want = {"start": "2022-06-03 12:40:00", "end": "2022-06-03 12:40:20", "samples": 3}
    assert out["windows"]["supply_c"] == want and out["windows"]["flow_metric"] == want
    assert (out["start"], out["end"], out["samples"]) == (want["start"], want["end"], 3)
    assert dc.measured_window(out).startswith("20 s mean (3 samples")


def test_cooler_means_refuse_a_stamp_that_is_not_a_date():
    with pytest.raises(ValueError, match="not a date"):
        dc.cooler_means([("noon", {"SupplyAirTemp[C]": 21.0})])


def test_sensor_log_window_runs_from_the_earliest_to_the_latest_row(tmp_path):
    rows = ["192.168.0.1 SERVER VALUES"]
    for sec, t in ((20, 32.6), (0, 32.8), (10, 32.7)):
        rows.append("{'2022-06-03 12:40:%02d': [{'Temperature (Cabin 3 - Back - 34U)': %s}]}" % (sec, t))
    path = tmp_path / "log.txt"
    path.write_text("\n".join(rows) + "\n", encoding="utf-8")
    out = dc.sensor_log(path)
    assert (out["start"], out["end"], out["samples"]) == ("2022-06-03 12:40:00", "2022-06-03 12:40:20", 3)
    assert out["mean_c"] == pytest.approx([32.7])          # (32.6 + 32.8 + 32.7) / 3


def _interrupt_at(k):
    """A tracer that raises KeyboardInterrupt on the k-th line event inside publish or _roll_back."""
    codes, seen = {dc.publish.__code__, dc._roll_back.__code__}, [0]

    def local(frame, event, _arg):
        if event == "line":
            seen[0] += 1
            if seen[0] == k:
                raise KeyboardInterrupt
        return local

    def tracer(frame, _event, _arg):
        return local if frame.f_code in codes else None
    return tracer, seen


@pytest.mark.parametrize("deny_third", [False, True])
def test_an_interrupt_at_any_line_leaves_a_whole_report_or_a_named_backup(tmp_path, monkeypatch, deny_third):
    # second reader's method (sys.settrace), swept over every line of the replacement and the rollback
    if sys.gettrace() is not None:
        pytest.skip("another tracer (coverage or a debugger) is active")
    real = dc.os.replace
    k = 0
    while True:
        k += 1
        case = tmp_path / str(k)
        case.mkdir()
        doc = _old_doc(case, monkeypatch)
        if deny_third:
            def replace(src, dst, _doc=doc):
                if Path(dst) == _doc / "profiles.png" and Path(src).parent.name == "new":
                    raise PermissionError(f"denied: {dst}")
                return real(src, dst)
            monkeypatch.setattr(dc.os, "replace", replace)
        tracer, seen = _interrupt_at(k)
        sys.settrace(tracer)
        try:
            dc.publish({}, {})
            err = None
        except BaseException as e:    # noqa: BLE001 - the interrupt or the denied move
            err = e
        finally:
            sys.settrace(None)
        files = {n: (doc / n).read_bytes() for n in BENCH_FILES}
        if set(files.values()) == {b"new"}:
            assert not deny_third, k  # the denied move never lands
        elif set(files.values()) != {b"old"}:      # a mixed report: the backup must be kept whole and named
            stages = [p for p in case.iterdir() if p.name != "doc"]
            assert len(stages) == 1 and err is not None, (k, files)
            text = str(err) + " ".join(getattr(err, "__notes__", []))
            assert str(stages[0] / "old") in text, k
            assert {n: (stages[0] / "old" / n).read_bytes() for n in BENCH_FILES} == \
                dict.fromkeys(BENCH_FILES, b"old"), k
        if seen[0] < k:               # the run finished before line k: every point has been tried
            break
    assert k > 20


@pytest.mark.parametrize("bare", ["2022-06-03", "20220603"])
def test_cooler_means_refuse_a_contributing_stamp_without_a_time(bare):
    # A bare date would read as midnight: 12 x 3600 + 40 x 60 + 10 = 45,610 s instead of an unknown span.
    with pytest.raises(ValueError, match="no time"):
        dc.cooler_means([(bare, {"SupplyAirTemp[C]": 20.9}),
                         ("2022-06-03 12:40:10", {"SupplyAirTemp[C]": 21.1})])


def test_cooler_means_ignore_a_bare_date_that_contributes_no_reading():
    out = dc.cooler_means([("2022-06-03", {"SupplyAirTemp[C]": float("nan")}),
                           ("2022-06-03 12:40:10", {"SupplyAirTemp[C]": np.int32(21)})])
    assert out["supply_c"] == 21.0 and (out["start"], out["samples"]) == ("2022-06-03 12:40:10", 1)


def test_cooler_means_accept_an_explicit_midnight():
    out = dc.cooler_means([("2022-06-03 00:00:00", {"SupplyAirTemp[C]": 20.9}),
                           ("2022-06-03T00:00:10", {"SupplyAirTemp[C]": 21.1})])
    assert out["supply_c"] == pytest.approx(21.0)          # (20.9 + 21.1) / 2 = 42 / 2
    assert dc.measured_window(out).startswith("10 s mean (2 samples")


def _sensor_rows(tmp_path, stamps):
    rows = ["192.168.0.1 SERVER VALUES"]
    for stamp, t in zip(stamps, (32.6, 32.8)):
        rows.append("{'%s': [{'Temperature (Cabin 3 - Back - 34U)': %s}]}" % (stamp, t))
    path = tmp_path / "log.txt"
    path.write_text("\n".join(rows) + "\n", encoding="utf-8")
    return path


def test_sensor_log_refuses_a_row_without_a_time(tmp_path):
    with pytest.raises(ValueError, match="no time"):
        dc.sensor_log(_sensor_rows(tmp_path, ["2022-06-03", "2022-06-03 12:40:10"]))


def test_sensor_log_accepts_an_explicit_midnight(tmp_path):
    out = dc.sensor_log(_sensor_rows(tmp_path, ["2022-06-03 00:00:00", "2022-06-03 00:00:10"]))
    assert (out["start"], out["end"], out["samples"]) == ("2022-06-03 00:00:00", "2022-06-03 00:00:10", 2)
    assert out["mean_c"] == pytest.approx([32.7])          # (32.6 + 32.8) / 2 = 65.4 / 2
    assert dc.measured_window(out).startswith("10 s mean")


def test_measured_window_does_not_time_a_stored_bare_date():
    meas = {"start": "2022-06-03", "end": "2022-06-03 12:40:10", "samples": 2}
    assert dc.measured_window(meas) == "mean over an unrecorded window (2 samples)"
