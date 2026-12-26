"""cav-02 tall cavity: the post-processing, checked on a small stored OpenFOAM result.

No solver runs here. The fixture is the coarse-mesh mid-height profile, wall heat
flow and y+ from docs/domains/cfd/runs/cav-02-tall-cavity. The measured profiles of
Betts and Bokhari (2000) are not in git; the check against them runs only where the
OpenFOAM tutorial is installed.
"""
from __future__ import annotations

import csv
import importlib.util
import math
import shutil
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
DOC = ROOT / "docs/domains/cfd/runs/cav-02-tall-cavity"
FIX = Path(__file__).resolve().parent / "fixtures/cav02"

_spec = importlib.util.spec_from_file_location("cav02_postprocess", DOC / "postprocess.py")
pp = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(pp)


def _stored(name: str, mesh: str = "coarse") -> list[dict]:
    with (DOC / "results" / name).open(encoding="utf-8") as fh:
        return [r for r in csv.DictReader(fh) if r["mesh"] == mesh]


@pytest.fixture(scope="module")
def sample():
    return pp.read_sample(FIX / "coarse_3000_y0.5_T_U.xy")


def _reference(tmp_path: Path) -> tuple[np.ndarray, np.ndarray]:
    """A hand-made reference profile in the format of the ERCOFTAC files."""
    (tmp_path / "mt_z0_50_lo.dat").write_text("# x (mm) T (deg C)\n  2.0 18.0\n 38.0 25.0\n 74.0 32.0\n")
    (tmp_path / "mv_z0_50_lo.dat").write_text("# x (mm) V (m/s)\n  2.0 -0.050\n  5.0 -0.150\n 38.0 0.000\n 71.0 0.150\n 74.0 0.050\n", encoding="utf-8")
    return (pp.read_expt(p) for p in pp.expt_files(tmp_path, 5))


def test_air_conductivity_and_plate_difference():
    # k = mu cp / Pr with the tutorial air: 1.831e-5 * 1004.4 / 0.705
    assert pp.K_AIR == pytest.approx(0.026086, rel=1e-4)
    assert pp.DT_K == pytest.approx(19.6)


def test_sample_reader(sample):
    # 35 cells across give 36 face points; the end points are the plate temperatures, no slip
    assert sample.shape == (36, 5)
    assert sample[0, 0] == 0 and sample[0, 1] == pytest.approx(288.15) and sample[0, 3] == 0
    assert sample[-1, 0] == pytest.approx(0.076) and sample[-1, 1] == pytest.approx(307.75)


def test_reference_reader_converts_units(tmp_path):
    t_ref, v_ref = _reference(tmp_path)
    assert t_ref[0] == pytest.approx([0.002, 291.15])
    assert v_ref[1] == pytest.approx([0.005, -0.150])


def test_comparison_by_hand(sample, tmp_path):
    t_ref, v_ref = _reference(tmp_path)
    r = pp.compare_height(sample, t_ref, v_ref)
    x, t, v = sample[:, 0], sample[:, 1], sample[:, 3]
    # peaks: magnitudes, + means the CFD jet is faster than the reference
    assert r["v_down_cfd"] == pytest.approx(v.min())
    assert r["v_down_diff_pct"] == pytest.approx(100 * (abs(v.min()) - 0.15) / 0.15)
    assert r["v_up_diff_pct"] == pytest.approx(100 * (v.max() - 0.15) / 0.15)
    # temperature errors in % of the 19.6 K plate difference; core = middle half of the gap
    dt = np.interp(t_ref[:, 0], x, t) - t_ref[:, 1]
    assert r["t_rms_pct_dT"] == pytest.approx(100 * math.sqrt(np.mean(dt**2)) / 19.6)
    assert r["t_core_exp_K"] == pytest.approx(298.15)
    assert r["t_core_diff_pct_dT"] == pytest.approx(100 * (np.interp(0.038, x, t) - 298.15) / 19.6)
    dv = np.interp(v_ref[:, 0], x, v) - v_ref[:, 1]
    assert r["v_rms_pct_peak"] == pytest.approx(100 * math.sqrt(np.mean(dv**2)) / 0.15)


def test_stored_cfd_peaks_match_fixture(sample):
    stored = next(row for row in _stored("comparison.csv") if float(row["height"]) == 0.5)
    assert float(stored["v_down_cfd"]) == pytest.approx(sample[:, 3].min(), rel=1e-5)
    assert float(stored["v_up_cfd"]) == pytest.approx(sample[:, 3].max(), rel=1e-5)


@pytest.mark.skipif(not pp.EXPT_DIR.is_dir(), reason="OpenFOAM buoyantCavity tutorial data not installed")
def test_comparison_matches_stored_table(sample):
    t_exp, v_exp = (pp.read_expt(p) for p in pp.expt_files(pp.EXPT_DIR, 5))
    # Betts and Bokhari (2000), y/H = 0.5: -0.135 m/s near the cold wall, +0.140 m/s near the hot wall
    assert v_exp[:, 1].min() == pytest.approx(-0.135) and v_exp[:, 1].max() == pytest.approx(0.140)
    stored = next(row for row in _stored("comparison.csv") if float(row["height"]) == 0.5)
    for key, value in pp.compare_height(sample, t_exp, v_exp).items():
        assert float(stored[key]) == pytest.approx(value, rel=1e-5, abs=1e-9), key


def test_nusselt_and_y_plus_from_stored_logs():
    q = pp.read_wall_heat_flux(FIX / "wallHeatFlux.dat")
    yp = pp.read_yplus(FIX / "yPlus.dat")
    assert set(q) == {"hot", "cold"}
    # Nu = q W / (A k dT) for the 3000th iteration, by hand
    assert pp.nusselt(q["hot"]) == pytest.approx(35.9424 / (2.18 * 0.52) * 0.076 / (0.026086 * 19.6), rel=1e-4)
    stored = _stored("mesh_summary.csv")[0]
    assert pp.nusselt(q["hot"]) == pytest.approx(float(stored["nu_hot"]), rel=1e-5)
    assert pp.nusselt(q["cold"]) == pytest.approx(float(stored["nu_cold"]), rel=1e-5)
    assert yp["hot"][2] == pytest.approx(float(stored["yplus_hot_avg"]), rel=1e-5)
    # heat in at the hot wall leaves at the cold wall within 1.1 %
    assert abs(q["hot"] + q["cold"]) / abs(q["hot"]) < 0.011
    # drift over the stored window (2999 to 3000)
    assert abs(pp.heat_flow_drift(FIX / "wallHeatFlux.dat", window=1)["pct"]) < 0.01


def test_grid_uncertainty():
    # monotone: errors 0.2 then 0.1 with r = 2 gives p = 1, GCI = 1.25 * 0.1 / 1 / f1
    g = pp.grid_uncertainty(1.0, 1.1, 1.3, cells=(8000, 1000, 125))
    assert g["kind"].startswith("GCI, p = 1.00")
    assert g["u_pct"] == pytest.approx(12.5)
    # differences that do not shrink (oscillating): three times the spread
    g = pp.grid_uncertainty(1.0, 1.1, 0.95, cells=(8000, 1000, 125))
    assert g["u_pct"] == pytest.approx(45.0)


# ---------------------------------------------------------------- review round 1 (Codex), 22 Dec 2026
CELLS = (651000, 216090, 78750)  # fine, medium, coarse


def test_refinement_ratios_from_cell_counts():
    # effective spacing ~ cells^(-1/3): a = (651000/216090)^(1/3), b = (216090/78750)^(1/3)
    a, b = ((CELLS[0] / CELLS[1]) ** (1 / 3), (CELLS[1] / CELLS[2]) ** (1 / 3))
    assert a == pytest.approx(1.444271, abs=1e-6) and b == pytest.approx(1.400000, abs=1e-6)


@pytest.mark.parametrize("key, p, u_pct, expt, times_u", [
    ("nu_mean", 2.90, 0.215, 5.85, 121.8),
    ("v_down_mid", 1.98, 1.357, -0.135, 16.1),
    ("v_up_mid", 2.59, 0.824, 0.140, 23.9),
])
def test_gci_uses_the_two_actual_refinement_ratios(key, p, u_pct, expt, times_u):
    # (c-m)/(m-f) = (b^p-1)/(1-a^-p); GCI% = 125 |m-f| / (|f| (a^p-1)); values from mesh_summary.csv
    rows = {r["mesh"]: float(r[key]) for r in csv.DictReader((DOC / "results/mesh_summary.csv").open())}
    f, m, c = rows["fine"], rows["medium"], rows["coarse"]
    g = pp.grid_uncertainty(f, m, c, cells=CELLS)
    assert g["p"] == pytest.approx(p, abs=0.005)
    assert g["u_pct"] == pytest.approx(u_pct, abs=0.0005)
    a = (CELLS[0] / CELLS[1]) ** (1 / 3)
    assert g["u_pct"] == pytest.approx(125 * abs(m - f) / (abs(f) * (a ** g["p"] - 1)), rel=1e-9)
    # comparison error and grid uncertainty in the same unit: |f - expt| / (|f| GCI)
    assert pp.error_to_uncertainty(f, expt, g["u_pct"]) == pytest.approx(times_u, abs=0.05)


def test_gci_equal_ratios_by_hand():
    # cells 8000, 1000, 125 -> r = 2 per step; errors 0.1 then 0.2 -> p = 1, GCI = 1.25 * 0.1 / 1 / 1.0
    g = pp.grid_uncertainty(1.0, 1.1, 1.3, cells=(8000, 1000, 125))
    assert g["p"] == pytest.approx(1.0) and g["u_pct"] == pytest.approx(12.5)


def test_heat_flow_drift_needs_a_real_pair(tmp_path):
    # only time 1000 in the heat log: no pair, so no drift (was 0 %, comparing 1000 with itself)
    log = tmp_path / "wallHeatFlux.dat"
    log.write_text("# Time patch min max integral\n1000 hot 0 1 35.9\n1000 cold -1 0 -35.5\n")
    d = pp.heat_flow_drift(log)
    assert d["pct"] is None and d["window"] == ""
    # the stored fixture holds 2999 and 3000: one iteration is not 500
    d = pp.heat_flow_drift(FIX / "wallHeatFlux.dat")
    assert d["pct"] is None
    d = pp.heat_flow_drift(FIX / "wallHeatFlux.dat", window=1)
    assert d["window"] == "2999-3000"
    assert d["pct"] == pytest.approx(100 * (35.9424 - 35.94112) / 35.94112, rel=1e-6)


def _fake_case(root: Path, sample_times: list[str], heat_times: list[str] | None = None,
               yplus_times: list[str] | None = None) -> tuple[Path, Path]:
    """A run folder with the stored mid-height profile at every height and time, plus reference files.

    The heat-flow and y+ logs hold rows at `heat_times` / `yplus_times` (default: the last sample time).
    """
    heat_times = heat_times or sample_times[-1:]
    yplus_times = yplus_times or sample_times[-1:]
    case, expt = root / "coarse", root / "expt"
    expt.mkdir(parents=True)
    profile = (FIX / "coarse_3000_y0.5_T_U.xy").read_text()
    for t in sample_times:
        (case / "postProcessing/sample" / t).mkdir(parents=True)
        for i in pp.HEIGHTS:
            (case / "postProcessing/sample" / t / f"y0.{i}_T_U.xy").write_text(profile)
    for i in pp.HEIGHTS:
        (expt / f"mt_z0_{i}0_lo.dat").write_text("2.0 18.0\n38.0 25.0\n74.0 32.0\n")
        (expt / f"mv_z0_{i}0_lo.dat").write_text("2.0 -0.050\n5.0 -0.150\n38.0 0.000\n71.0 0.150\n74.0 0.050\n", encoding="utf-8")
    for name in ("wallHeatFlux", "yPlus"):
        (case / "postProcessing" / name / "0").mkdir(parents=True)
    (case / "postProcessing/wallHeatFlux/0/wallHeatFlux.dat").write_text(
        "".join(f"{t} hot 0 1 35.9\n{t} cold -1 0 -35.5\n" for t in heat_times))
    (case / "postProcessing/yPlus/0/yPlus.dat").write_text(
        "".join(f"{t} hot 0.1 2.8 2.3\n{t} cold 0.1 5.1 2.4\n" for t in yplus_times))
    (case / "log.checkMesh").write_text("    cells:            78750\n")
    (case / "system").mkdir()
    (case / "system/blockMeshDict").write_text("    hex (0 1 2 3 4 5 6 7) (35 150 15) simpleGrading (1 1 1)\n")
    return case, expt


def test_profile_drift_unavailable_without_an_earlier_write(tmp_path):
    # sample times 0 and 1000: time 0 is the initial field, so there is no drift pair
    case, expt = _fake_case(tmp_path, ["0", "1000"])
    s, _, _ = pp.reduce_mesh(case, expt)
    assert s["drift_T_K"] is None and s["drift_V_mps"] is None and s["drift_window"] == ""
    assert s["drift_q_pct"] is None and s["drift_q_window"] == ""


def test_profile_drift_with_two_writes(tmp_path):
    case, expt = _fake_case(tmp_path, ["1000", "2000"])
    s, _, _ = pp.reduce_mesh(case, expt)
    assert s["drift_window"] == "1000-2000" and s["drift_T_K"] == 0.0
    # heat flow and y+ come from the same iteration as the profiles
    assert s["iterations"] == 2000
    assert s["nu_hot"] == pytest.approx(pp.nusselt(35.9)) and s["yplus_cold_max"] == pytest.approx(5.1)


# ---------------------------------------------------------------- review round 2 (Codex), 22 Dec 2026
def test_reduce_rejects_heat_and_yplus_logs_from_an_earlier_iteration(tmp_path):
    # samples at 1000 and 2000, both logs end at 1000: the old code labelled the 1000 heat
    # flow (Nu 4.707 / 4.655, imbalance 1.114 %) as iteration 2000
    case, expt = _fake_case(tmp_path, ["1000", "2000"], heat_times=["1000"], yplus_times=["1000"])
    with pytest.raises(pp.IncompleteCase, match="final sample time 2000"):
        pp.reduce_mesh(case, expt)


@pytest.mark.parametrize("heat, yplus", [(["1000"], ["2000"]), (["2000"], ["1000"])])
def test_reduce_rejects_either_log_alone_from_another_iteration(tmp_path, heat, yplus):
    case, expt = _fake_case(tmp_path, ["1000", "2000"], heat_times=heat, yplus_times=yplus)
    with pytest.raises(pp.IncompleteCase):
        pp.reduce_mesh(case, expt)


def test_logs_running_past_the_last_sample_use_the_sample_row(tmp_path):
    # heat log every iteration to 2001, samples to 2000: the 2000 rows are used, not 2001
    case, expt = _fake_case(tmp_path, ["1000", "2000"], heat_times=["1000", "2000", "2001"],
                            yplus_times=["2000", "2001"])
    # give 2001 other values (round 3 note), so taking it would show
    for rel, row in (("wallHeatFlux/0/wallHeatFlux.dat", "2001 hot 0 1 40.0\n2001 cold -1 0 -39.0\n"),
                     ("yPlus/0/yPlus.dat", "2001 hot 0.1 9.0 8.0\n2001 cold 0.1 9.9 8.5\n")):
        f = case / "postProcessing" / rel
        f.write_text("".join(l for l in f.read_text().splitlines(keepends=True) if not l.startswith("2001"))
                     + row)
    s, _, _ = pp.reduce_mesh(case, expt)
    assert s["iterations"] == 2000 and s["drift_q_window"] == "1000-2000"
    assert s["nu_hot"] == pytest.approx(pp.nusselt(35.9)) and s["nu_cold"] == pytest.approx(pp.nusselt(-35.5))
    assert s["yplus_cold_max"] == pytest.approx(5.1) and s["yplus_hot_avg"] == pytest.approx(2.3)


def test_main_writes_no_tables_from_an_incomplete_case(tmp_path):
    case, expt = _fake_case(tmp_path, ["1000", "2000"], heat_times=["1000"], yplus_times=["1000"])
    out = tmp_path / "out"
    with pytest.raises(SystemExit, match="not reduced"):
        pp.main(["--run-root", str(tmp_path), "--expt-dir", str(expt), "--out", str(out)])
    assert not (out / "mesh_summary.csv").exists()


def test_check_case_needs_every_profile_after_time_zero(tmp_path):
    case, _ = _fake_case(tmp_path, ["0"])
    with pytest.raises(pp.IncompleteCase, match="initial field"):
        pp.check_case(case)
    (case / "postProcessing/sample/3000").mkdir()
    with pytest.raises(pp.IncompleteCase, match="missing"):
        pp.check_case(case)


def test_three_spread_fallback_is_the_ht01_convention():
    # oscillating 1, 1.1, 0.95: 300 x (1.1 - 0.95) / 1 = 45 %, the same as HT-01's htlib.gci
    import sys
    sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
    import htlib
    g = pp.grid_uncertainty(1.0, 1.1, 0.95, cells=(8000, 1000, 125))
    assert g["u_pct"] == pytest.approx(45.0)
    ht = htlib.gci([8000, 1000, 125], [1.0, 1.1, 0.95])
    assert ht["uncertainty_basis"] == "3 x spread of the three grids"
    assert g["u_pct"] == pytest.approx(ht["uncertainty_pct"])
    assert "HT-01" in g["kind"]
    doc = pp.grid_uncertainty.__doc__
    assert "htlib.py" in doc and "does not prescribe" in doc


# ---------------------------------------------------------------- review round 3 (Codex), 22 Dec 2026
def _damage(path: Path, how: str) -> None:
    """Break a stored 36-point profile the ways the round 3 review found accepted."""
    lines = path.read_text(encoding="utf-8").splitlines(keepends=True)
    if how == "two-rows":           # x 0 to 2.17143 mm of the 76 mm gap
        path.write_text("".join(lines[:2]), encoding="utf-8")
    elif how == "nan-peak":         # the up peak 0.180199 m/s replaced by nan
        path.write_text(path.read_text(encoding="utf-8").replace("0.180199", "nan"), encoding="utf-8")
    elif how == "short-of-hot-wall":  # 36 points, x scaled to 0 to 38 mm
        a = np.loadtxt(path)
        a[:, 0] *= 0.5
        np.savetxt(path, a)
    elif how == "remove":
        path.unlink()
    elif how == "duplicate-face":   # round 4: row 32 (69.4857 mm) replaced by row 31 (67.3143 mm)
        lines[32] = lines[31]
        path.write_text("".join(lines), encoding="utf-8")


@pytest.mark.parametrize("how", ["two-rows", "nan-peak", "short-of-hot-wall", "remove", "duplicate-face"])
def test_check_rejects_damaged_final_profiles(tmp_path, how):
    # round 3 point 1: two rows passed the check and reduced to an up peak of 0 instead of 0.180199
    case, expt = _fake_case(tmp_path, ["2000"])
    (case / "log.buoyantSimpleFoam").write_text("Time = 2000\n")
    mid = case / "postProcessing/sample/2000/y0.5_T_U.xy"
    assert "0.180199" in mid.read_text()
    _damage(mid, how)
    with pytest.raises(pp.IncompleteCase):
        pp.check_case(case)
    with pytest.raises(SystemExit, match="incomplete"):
        pp.main(["--check", str(case), "--expt-dir", str(expt)])


def test_profile_must_have_nx_plus_one_points_from_wall_to_wall(sample, tmp_path):
    # 35 cells across: 36 points, x = 0 at the cold wall to 0.076 m at the hot wall
    f = tmp_path / "p.xy"
    f.write_text((FIX / "coarse_3000_y0.5_T_U.xy").read_text())
    assert pp.read_profile(f, 35).shape == (36, 5)
    with pytest.raises(pp.IncompleteCase, match="expected 50"):
        pp.read_profile(f, 49)


@pytest.mark.parametrize("damage", ["earlier-write", "checkMesh"])
def test_check_reads_every_file_the_reduction_reads(tmp_path, damage):
    # round 3 point 2: a missing 1000 profile (FileNotFoundError) and "No mesh data"
    # (AttributeError) both passed the check and failed only in the reduction
    case, expt = _fake_case(tmp_path, ["1000", "2000"])
    (case / "log.buoyantSimpleFoam").write_text("Time = 2000\n")
    pp.main(["--check", str(case), "--expt-dir", str(expt)])     # intact: passes
    if damage == "earlier-write":
        (case / "postProcessing/sample/1000/y0.5_T_U.xy").unlink()
    else:
        (case / "log.checkMesh").write_text("No mesh data\n")
    with pytest.raises(SystemExit, match="incomplete"):
        pp.main(["--check", str(case), "--expt-dir", str(expt)])


def test_check_mesh_cells_must_match_the_block_mesh(tmp_path):
    case, _ = _fake_case(tmp_path, ["2000"])
    (case / "log.checkMesh").write_text("    cells:            216090\n")
    with pytest.raises(pp.IncompleteCase, match="blockMeshDict gives 78750"):
        pp.check_case(case)


def test_figure_stays_inside_a_custom_out_dir(tmp_path, monkeypatch):
    # round 3 point 3: --out results/ and --out trial/ both wrote <script dir>/profiles.png
    doc = tmp_path / "doc"
    doc.mkdir()
    run_root = tmp_path / "runs"
    run_root.mkdir()
    _, expt = _fake_case(run_root, ["1000", "2000"])
    monkeypatch.setattr(pp, "HERE", doc)
    seen = []
    monkeypatch.setattr(pp, "plot", lambda rows, expt_dir, path: seen.append(path))
    base = ["--run-root", str(run_root), "--expt-dir", str(expt)]
    pp.main(base)                                              # default --out: published figure
    pp.main(base + ["--out", str(doc / "results")])            # the same folder, spelled out
    pp.main(base + ["--out", str(doc / "trial")])
    pp.main(base + ["--out", str(tmp_path / "elsewhere")])
    assert seen == [doc / "profiles.png", doc / "profiles.png",
                    doc / "trial/profiles.png", tmp_path / "elsewhere/profiles.png"]


# ---------------------------------------------------------------- run_all.sh: existing data
_STUBS = ("blockMesh", "checkMesh", "decomposePar", "mapFields", "reconstructPar", "postProcess",
          "buoyantSimpleFoam")


def _run_all(tmp_path: Path, run_root: Path, solver_ok: bool, mesh: str = "coarse",
             samples: bool = True, heat_last: str = "3000", damage: str | None = None,
             cells_text: str = "cells: 78750", nonfinite: str | None = None):
    """run_all.sh with stub OpenFOAM and the real postprocess.py.

    The solver stub ends at 3000 and writes the stored heat-flow (2999, 3000) and y+ logs;
    `heat_last` other than 3000 renames the 3000 heat rows. postProcess exits 0 and writes
    the stored profile at every height for time 3000 only if `samples`, and 2000 too;
    `damage` breaks the 3000 mid-height profile (see _damage) or, as "earlier-write",
    leaves 2000 without it. checkMesh prints `cells_text`. `nonfinite` puts nan or inf
    into one input (see _NONFINITE).
    """
    import subprocess
    import sys
    stub = tmp_path / "bin"
    stub.mkdir(exist_ok=True)
    for name in _STUBS:
        (stub / name).write_text(f"#!/usr/bin/env bash\necho '{cells_text if name == 'checkMesh' else 'ok'}'\n")
    heat = (FIX / "wallHeatFlux.dat").read_text().replace("\n3000 ", f"\n{heat_last} ")
    yplus = (FIX / "yPlus.dat").read_text()
    if nonfinite == "heat":
        heat = heat.replace("3.594240e+01", "nan")
    elif nonfinite == "yplus":
        yplus = yplus.replace("5.108433e+00", "inf")
    (tmp_path / "yplus.dat").write_text(yplus)
    (tmp_path / "heat.dat").write_text(heat)
    (stub / "mpirun").write_text(
        "#!/usr/bin/env bash\necho 'Time = 2999'\necho 'Time = 3000'\n"
        "mkdir -p postProcessing/wallHeatFlux/0 postProcessing/yPlus/0\n"
        f"cp '{tmp_path / 'heat.dat'}' postProcessing/wallHeatFlux/0/wallHeatFlux.dat\n"
        f"cp '{tmp_path / 'yplus.dat'}' postProcessing/yPlus/0/yPlus.dat\n"
        + ("exit 0\n" if solver_ok else "exit 1\n"))
    prof = FIX / "coarse_3000_y0.5_T_U.xy"
    if damage and damage not in ("earlier-write", "remove"):
        prof = tmp_path / f"{damage}.xy"
        prof.write_text((FIX / "coarse_3000_y0.5_T_U.xy").read_text())
        _damage(prof, damage)
    sample = ""
    for t in ("2000", "3000"):
        sample += (f"mkdir -p postProcessing/sample/{t}\n"
                   f"for i in {' '.join(map(str, pp.HEIGHTS))}; do "
                   f"cp '{FIX / 'coarse_3000_y0.5_T_U.xy'}' postProcessing/sample/{t}/y0.${{i}}_T_U.xy; done\n")
    if damage == "earlier-write":
        sample += "rm postProcessing/sample/2000/y0.5_T_U.xy\n"
    elif damage == "remove":
        sample += "rm postProcessing/sample/3000/y0.5_T_U.xy\n"
    elif damage:
        sample += f"cp '{prof}' postProcessing/sample/3000/y0.5_T_U.xy\n"
    (stub / "postProcess").write_text("#!/usr/bin/env bash\necho 'warning: read error'\n"
                                      + (sample if samples else "") + "exit 0\n")
    for p in stub.iterdir():
        p.chmod(0o755)
    expt = tmp_path / "expt"
    expt.mkdir(exist_ok=True)
    for i in pp.HEIGHTS:
        (expt / f"mt_z0_{i}0_lo.dat").write_text("2.0 18.0\n38.0 25.0\n74.0 32.0\n")
        (expt / f"mv_z0_{i}0_lo.dat").write_text("2.0 -0.050\n5.0 -0.150\n38.0 0.000\n71.0 0.150\n74.0 0.050\n", encoding="utf-8")
    if nonfinite == "expt":
        (expt / "mt_z0_50_lo.dat").write_text("2.0 18.0\n38.0 nan\n74.0 32.0\n")
    elif nonfinite in _BAD_MEASURED:
        _BAD_MEASURED[nonfinite](expt)
    bashrc = tmp_path / "bashrc"
    bashrc.write_text(f'export PATH="{stub}:$PATH"\n')
    out = tmp_path / "results"
    env = {"PATH": "/usr/bin:/bin", "HOME": str(tmp_path), "FOAM_BASHRC": str(bashrc),
           "CAV02_RUN_ROOT": str(run_root), "CAV02_PYTHON": sys.executable, "CAV02_RESULTS": str(out),
           "CAV02_EXPT_DIR": str(expt), "MPLBACKEND": "Agg"}
    return subprocess.run(["bash", str(DOC / "run_all.sh"), mesh], env=env, capture_output=True, text=True)


def test_run_all_refuses_to_replace_an_unmarked_folder(tmp_path):
    run_root = tmp_path / "runs"
    (run_root / "coarse").mkdir(parents=True)
    (run_root / "coarse/keep.txt").write_text("not a cav-02 run")
    r = _run_all(tmp_path, run_root, solver_ok=True)
    assert r.returncode != 0
    assert (run_root / "coarse/keep.txt").read_text() == "not a cav-02 run"


def test_run_all_keeps_the_previous_result_when_the_solver_fails(tmp_path):
    run_root = tmp_path / "runs"
    first = _run_all(tmp_path, run_root, solver_ok=True)
    assert first.returncode == 0, first.stderr
    (run_root / "coarse/previous.txt").write_text("old result")
    r = _run_all(tmp_path, run_root, solver_ok=False)
    assert r.returncode != 0
    assert (run_root / "coarse/previous.txt").read_text() == "old result"


def test_run_all_replaces_a_marked_run(tmp_path):
    run_root = tmp_path / "runs"
    assert _run_all(tmp_path, run_root, solver_ok=True).returncode == 0
    (run_root / "coarse/previous.txt").write_text("old result")
    r = _run_all(tmp_path, run_root, solver_ok=True)
    assert r.returncode == 0, r.stderr
    assert not (run_root / "coarse/previous.txt").exists()
    assert (run_root / "coarse/system/blockMeshDict").is_file()
    assert sorted(p.name for p in run_root.iterdir()) == ["coarse"]
    # the replacement was reduced from its own samples
    assert (tmp_path / "results/mesh_summary.csv").is_file()


@pytest.mark.parametrize("kw", [{"samples": False}, {"heat_last": "2998"}],
                         ids=["postProcess-exit-0-no-samples", "heat-log-ends-before-sample"])
def test_run_all_keeps_the_previous_result_when_the_new_run_is_incomplete(tmp_path, kw):
    # review round 2, point 1: postProcess can warn on a read error and still exit 0
    run_root = tmp_path / "runs"
    assert _run_all(tmp_path, run_root, solver_ok=True).returncode == 0
    (run_root / "coarse/previous.txt").write_text("old result")
    r = _run_all(tmp_path, run_root, solver_ok=True, **kw)
    assert r.returncode != 0
    assert "staged run incomplete" in r.stderr
    assert (run_root / "coarse/previous.txt").read_text() == "old result"
    assert len(list((run_root / "coarse/postProcessing/sample/3000").iterdir())) == len(pp.HEIGHTS)
    assert (run_root / ".coarse.building").is_dir()


@pytest.mark.parametrize("kw", [{"damage": "two-rows"}, {"damage": "nan-peak"}, {"damage": "short-of-hot-wall"},
                                {"damage": "remove"}, {"damage": "earlier-write"}, {"cells_text": "No mesh data"},
                                {"damage": "duplicate-face"}, {"nonfinite": "heat"}, {"nonfinite": "yplus"},
                                {"nonfinite": "expt"}, {"nonfinite": "inf-x"}, {"nonfinite": "one-jet"},
                                {"nonfinite": "V-stops-in-core"}, {"nonfinite": "T-stops-in-core"},
                                {"nonfinite": "V-ends-at-up-peak"}],
                         ids=["truncated-profile", "nan-profile", "profile-short-of-wall", "final-profile-missing",
                              "earlier-write-missing", "no-cell-count", "duplicate-face", "nan-heat-flow",
                              "inf-yplus", "nan-measured-T", "inf-measured-x", "measured-V-one-jet",
                              "measured-V-stops-in-core", "measured-T-stops-in-core", "measured-V-ends-at-up-peak"])
def test_run_all_keeps_the_previous_result_when_the_new_run_does_not_reduce(tmp_path, kw):
    # review round 3, points 1 and 2: the check passed these, then the old run was deleted
    run_root = tmp_path / "runs"
    assert _run_all(tmp_path, run_root, solver_ok=True).returncode == 0
    (run_root / "coarse/previous.txt").write_text("old result")
    r = _run_all(tmp_path, run_root, solver_ok=True, **kw)
    assert r.returncode != 0
    assert "staged run incomplete" in r.stderr
    assert (run_root / "coarse/previous.txt").read_text() == "old result"
    assert (run_root / ".coarse.building").is_dir()


# ---------------------------------------------------------------- review round 4 (Codex), 22 Dec 2026
def test_check_rejects_a_duplicate_face_in_place_of_an_interior_one(tmp_path):
    # point 1: 36 rows from 0 to 76 mm, 67.3143 mm twice and 69.4857 mm gone. The old check
    # passed it; the up peak fell from 0.180199 to 0.177102 m/s and two identical writes
    # showed 0.929 K / 12.3 mm/s drift. Editing only the earlier write must fail too.
    for t in ("2000", "1000"):
        root = tmp_path / t
        case, expt = _fake_case(root, ["1000", "2000"])
        (case / "log.buoyantSimpleFoam").write_text("Time = 2000\n")
        _damage(case / f"postProcessing/sample/{t}/y0.5_T_U.xy", "duplicate-face")
        with pytest.raises(SystemExit, match="incomplete: .*x positions"):
            pp.main(["--check", str(case), "--expt-dir", str(expt)])
        with pytest.raises(pp.IncompleteCase):
            pp.reduce_mesh(case, expt)


def test_profile_positions_match_the_faces_of_every_committed_mesh():
    # the committed profiles sit within 0.049 um of linspace(0, W, nx + 1); the tolerance is 1 um
    nx = {"coarse": 35, "medium": 49, "fine": 70}
    with (DOC / "results/profiles_cfd.csv").open(encoding="utf-8") as fh:
        rows = list(csv.DictReader(fh))
    for m, n in nx.items():
        for h in {r["y_over_H"] for r in rows if r["mesh"] == m}:
            x = np.array([float(r["x_m"]) for r in rows if r["mesh"] == m and r["y_over_H"] == h])
            pp.check_positions(Path(f"{m}@{h}"), np.sort(x), n)


def _nonfinite(case: Path, expt: Path, where: str) -> None:
    if where == "heat":
        f = case / "postProcessing/wallHeatFlux/0/wallHeatFlux.dat"
        f.write_text(f.read_text().replace("35.9", "nan"))
    elif where == "earlier-heat":       # the drift row only: 1000 hot -> nan, 2000 intact
        f = case / "postProcessing/wallHeatFlux/0/wallHeatFlux.dat"
        f.write_text(f.read_text().replace("1000 hot 0 1 35.9", "1000 hot 0 1 nan"))
    elif where == "yplus":
        f = case / "postProcessing/yPlus/0/yPlus.dat"
        f.write_text(f.read_text().replace("5.1", "inf"))
    elif where == "expt":
        f = expt / "mt_z0_50_lo.dat"
        f.write_text(f.read_text().replace("25.0", "nan"))


@pytest.mark.parametrize("where", ["heat", "earlier-heat", "yplus", "expt"])
def test_check_rejects_nonfinite_wall_drift_and_reference_values(tmp_path, where):
    # point 2: nan heat flow gave nan Nu and imbalance, inf y+ an infinite cold maximum,
    # nan measured T a nan RMS, and --check still said "complete"
    case, expt = _fake_case(tmp_path, ["1000", "2000"], heat_times=["1000", "2000"])
    (case / "log.buoyantSimpleFoam").write_text("Time = 2000\n")
    pp.main(["--check", str(case), "--expt-dir", str(expt)])     # intact: passes
    _nonfinite(case, expt, where)
    with pytest.raises(SystemExit, match="incomplete: .*not finite"):
        pp.main(["--check", str(case), "--expt-dir", str(expt)])


def test_missing_drift_pairs_are_still_allowed(tmp_path):
    # the documented gaps: no earlier write, no heat pair 500 apart -> None, not a failure
    case, expt = _fake_case(tmp_path, ["2000"])
    (case / "log.buoyantSimpleFoam").write_text("Time = 2000\n")
    pp.main(["--check", str(case), "--expt-dir", str(expt)])
    s, _, _ = pp.reduce_mesh(case, expt)
    assert s["drift_T_K"] is None and s["drift_q_pct"] is None


# ---------------------------------------------------------------- review round 5 (Codex), 22 Dec 2026
def _edit_mv50(expt: Path, how) -> None:
    f = expt / "mv_z0_50_lo.dat"
    f.write_text(how(f.read_text()))


# Each edit of the mid-height measured files; all used to pass --check and change the results.
_BAD_MEASURED = {
    # point 1: np.interp holds the hot-wall value 0 at x = inf, so the 5 mm speed -0.1768 m/s
    # became 0 and V RMS at y/H 0.5 rose from 14.926 % to 58.735 % of 0.15 m/s
    "inf-x": lambda e: _edit_mv50(e, lambda t: t.replace("5.0 -0.150", "inf -0.150")),
    "x-beyond-hot-wall": lambda e: _edit_mv50(e, lambda t: t.replace("71.0", "80.0")),
    "x-before-cold-wall": lambda e: _edit_mv50(e, lambda t: t.replace("5.0", "-1.0")),
    "nan-x-T": lambda e: (e / "mt_z0_50_lo.dat").write_text("2.0 18.0\nnan 25.0\n74.0 32.0\n"),
    # point 2: one negative row gives both measured peaks -0.150 m/s; the up error went from
    # +20.13 % to 100 (0.180199 + 0.150) / 0.150 = +220.13 %
    "one-jet": lambda e: _edit_mv50(e, lambda t: "5.0 -0.150\n"),
    "up-jet-only": lambda e: _edit_mv50(e, lambda t: "38.0 0.000\n71.0 0.150\n"),
    # round 6, point 1: a file cut just past the sign change at mid-gap; the core reading
    # +0.012 m/s became the measured up peak
    "V-stops-in-core": lambda e: _edit_mv50(e, lambda t: "5.0 -0.150\n38.0 0.000\n40.0 0.012\n"),
    "T-stops-in-core": lambda e: (e / "mt_z0_50_lo.dat").write_text("2.0 18.0\n38.0 25.0\n"),
    "T-starts-in-core": lambda e: (e / "mt_z0_50_lo.dat").write_text("38.0 25.0\n74.0 32.0\n"),
    "up-peak-in-core": lambda e: _edit_mv50(e, lambda t: "5.0 -0.150\n38.0 0.200\n71.0 0.150\n"),
    "down-peak-in-core": lambda e: _edit_mv50(e, lambda t: "5.0 -0.150\n38.0 -0.200\n71.0 0.150\n"),
    # round 7, point 1: a file that ends (or starts) at a jet peak, both walls within 5 mm and
    # both peaks in their quarters; the true peak may lie beyond the last reading
    "V-ends-at-up-peak": lambda e: _edit_mv50(e, lambda t: t.replace("74.0 0.050\n", "")),
    "V-starts-at-down-peak": lambda e: _edit_mv50(e, lambda t: t.replace("2.0 -0.050\n", "")),
}


def test_round5_repros_changed_the_results_before_the_fix(tmp_path):
    # the arithmetic in the review, from the stored profile without the new reader checks
    s = pp.read_sample(FIX / "coarse_3000_y0.5_T_U.xy")
    x, v = s[:, 0], s[:, 3]
    xe = np.array([0.005, 0.038, 0.071])
    ve = np.array([-0.150, 0.0, 0.150])
    vi = np.interp(xe, x, v)
    assert vi == pytest.approx([-0.17678722, 0.00020184, 0.17803920], abs=1e-8)
    assert 100 * np.sqrt(np.mean((vi - ve) ** 2)) / 0.15 == pytest.approx(14.92595, abs=1e-5)
    vi_inf = np.interp([np.inf, 0.038, 0.071], x, v)
    assert vi_inf[0] == 0.0
    assert 100 * np.sqrt(np.mean((vi_inf - ve) ** 2)) / 0.15 == pytest.approx(58.73511, abs=1e-5)
    assert pp.pct(float(np.max(v)), -0.150) == pytest.approx(220.1327, abs=1e-4)


@pytest.mark.parametrize("how", list(_BAD_MEASURED))
def test_check_rejects_measured_profiles_outside_the_gap_or_without_both_jets(tmp_path, how):
    case, expt = _fake_case(tmp_path, ["1000", "2000"])
    (case / "log.buoyantSimpleFoam").write_text("Time = 2000\n")
    pp.main(["--check", str(case), "--expt-dir", str(expt)])     # intact: passes
    _BAD_MEASURED[how](expt)
    with pytest.raises(SystemExit, match="incomplete: .*(outside 0 to 76 mm|not finite|jet|both walls)"):
        pp.main(["--check", str(case), "--expt-dir", str(expt)])
    with pytest.raises(pp.IncompleteCase):
        pp.reduce_mesh(case, expt)


# ---------------------------------------------------------------- review round 6 (Codex), 22 Dec 2026
def _rows(path: Path) -> list[str]:
    return [r for r in path.read_text(encoding="utf-8").splitlines() if r.strip() and not r.startswith("#")]


@pytest.mark.skipif(not (pp.EXPT_DIR / "mv_z0_50_lo.dat").is_file(), reason="OpenFOAM v2606 tutorial data not installed")
def test_check_rejects_shipped_profiles_cut_short_in_the_core(tmp_path):
    # the reviewer's repro: the shipped mid-height files cut after 15 V / 26 T readings
    case, expt = _fake_case(tmp_path, ["1000", "2000"])
    (case / "log.buoyantSimpleFoam").write_text("Time = 2000\n")
    for f in pp.EXPT_DIR.glob("m*_z0_*_lo.dat"):
        shutil.copyfile(f, expt / f.name)
    pp.main(["--check", str(case), "--expt-dir", str(expt)])     # intact: passes
    v_full = np.loadtxt(expt / "mv_z0_50_lo.dat", comments="#", ndmin=2)
    t_full = np.loadtxt(expt / "mt_z0_50_lo.dat", comments="#", ndmin=2)
    # what the cut did to the results before the fix (arrays, without the reader's checks)
    assert v_full[:, 1].max() == pytest.approx(0.140) and v_full[14, 0] == pytest.approx(38.2)
    assert v_full[:15, 1].max() == pytest.approx(0.012)
    assert pp.pct(0.180199, 0.140) == pytest.approx(28.7136, abs=1e-4)
    assert pp.pct(0.180199, 0.012) == pytest.approx(1401.6583, abs=1e-4)
    def core(a):
        return np.mean(a[(a[:, 0] > 19) & (a[:, 0] < 57), 1]) + 273.15
    assert core(t_full) == pytest.approx(298.36667, abs=1e-5)
    assert core(t_full[:26]) == pytest.approx(297.73625, abs=1e-5)
    for kind, n in [("v", 15), ("t", 26)]:
        f = expt / f"m{kind}_z0_50_lo.dat"
        original = f.read_text()
        f.write_text("\n".join(_rows(f)[:n]) + "\n")
        with pytest.raises(SystemExit, match="both walls"):
            pp.main(["--check", str(case), "--expt-dir", str(expt)])
        f.write_text(original)
    pp.main(["--check", str(case), "--expt-dir", str(expt)])     # restored: passes


@pytest.mark.skipif(not (pp.EXPT_DIR / "mv_z0_50_lo.dat").is_file(), reason="OpenFOAM v2606 tutorial data not installed")
def test_every_shipped_profile_spans_the_gap_and_holds_both_jets():
    for i in pp.HEIGHTS:
        t_exp, v_exp = (pp.read_expt(p) for p in pp.expt_files(pp.EXPT_DIR, i))
        assert t_exp[:, 0].min() <= pp.EXPT_WALL_M and v_exp[:, 0].max() >= pp.WIDTH_M - pp.EXPT_WALL_M


# ---------------------------------------------------------------- review round 7 (Codex), 23 Dec 2026
@pytest.mark.skipif(not (pp.EXPT_DIR / "mv_z0_10_lo.dat").is_file(), reason="OpenFOAM v2606 tutorial data not installed")
def test_check_rejects_a_shipped_profile_cut_before_the_hot_peak(tmp_path):
    # point 1, the reviewer's repro: y/H 0.1 V cut to 27 of 30 readings ends at +0.190 m/s at
    # 71.2 mm, 4.8 mm from the hot wall, and loses the measured peak +0.193 m/s at 73.2 mm
    case, expt = _fake_case(tmp_path, ["1000", "2000"])
    (case / "log.buoyantSimpleFoam").write_text("Time = 2000\n", encoding="utf-8")
    for src in pp.EXPT_DIR.glob("m*_z0_*_lo.dat"):
        shutil.copyfile(src, expt / src.name)
    f = expt / "mv_z0_10_lo.dat"
    rows = _rows(f)
    full = np.loadtxt(f, comments="#", ndmin=2)
    assert len(rows) == 30 and full[:, 1].max() == pytest.approx(0.193)
    assert full[26] == pytest.approx([71.2, 0.190]) and full[:27, 1].max() == pytest.approx(0.190)
    # what the cut did to the fine-mesh up error (stored CFD peak 0.179063 m/s) before the fix
    assert pp.pct(0.179063, 0.193) == pytest.approx(-7.22124, abs=1e-5)
    assert pp.pct(0.179063, 0.190) == pytest.approx(-5.75632, abs=1e-5)
    pp.main(["--check", str(case), "--expt-dir", str(expt)])     # intact: passes
    for n in (27, 26):
        f.write_text("\n".join(rows[:n]) + "\n", encoding="utf-8")
        with pytest.raises(SystemExit, match="incomplete: .*(slower reading|both walls)"):
            pp.main(["--check", str(case), "--expt-dir", str(expt)])
        with pytest.raises(pp.IncompleteCase):
            pp.reduce_mesh(case, expt)
    f.write_text("\n".join(rows) + "\n", encoding="utf-8")
    pp.main(["--check", str(case), "--expt-dir", str(expt)])     # restored: passes
    assert pp.reduce_mesh(case, expt)[1][0]["v_up_exp"] == pytest.approx(0.193)
