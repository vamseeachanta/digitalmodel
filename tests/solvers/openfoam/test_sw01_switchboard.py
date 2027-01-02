"""SW-01 generator and reducer: evidence gates, case safety and the roof correlation (no solver needed).

Review of PR 5875 (round 1): the heat-balance gate must use the integrated exterior flux, a fresh
run must not touch an existing case, and an incomplete run must not give passing evidence.
"""

import importlib.util
import json
import sys
from pathlib import Path

import numpy as np
import pytest

CASE = Path(__file__).resolve().parents[3] / "docs/domains/cfd/runs/sw-01-switchboard-compartment"
SIGMA = 5.670374419e-8


def load(name):
    sys.path.insert(0, str(CASE))
    sys.path.insert(0, str(CASE.parent / "common"))
    spec = importlib.util.spec_from_file_location(f"sw01_{name}", CASE / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


# --------------------------------------------------------------------------- synthetic run folder
TA = 308.15
T_WALL_MEAN = 313.685091                      # coarse grid of results.json: 308.15 + 5.535091
T_ROOF_MEAN = TA + 8.287451398400037          # coarse grid of results.json
POWER = 145.04664726562498


def _dat(path: Path, rows: list[str]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text("# Time value\n" + "\n".join(rows) + "\n", encoding="utf-8")


def fake_run(tmp: Path, end: int = 3000, steps: int = 3000, finished: bool = True, last_time: int | None = None,
             wall_flux_w: float = 146.754034, roof_flux_w: float = 0.0, cells: int = 1000,
             rise_mid: float = 10.0) -> Path:
    """A run folder with constant monitor histories every 10 iterations up to ``last_time``."""
    mc = load("make_case")
    case = tmp / "fine"
    last = end if last_time is None else last_time
    times = range(10, last + 1, 10)
    setup = {"ambient_k": TA, "power": {"total_w": POWER}, "h_out_wall": 2.61, "h_out_roof": 3.81, "iterations": 800,
             "emissivity_bars": 0.5, "emissivity_enclosure": 0.9, "radiation_model": "viewFactor"}
    case.mkdir(parents=True)
    (case / "case_setup.json").write_text(json.dumps(setup), encoding="utf-8")
    (case / "manifest.json").write_text(json.dumps({"steps": steps, "finished": finished, "cells_total": cells,
                                                    "wall_s": {"solver": 100.0}}),
                                        encoding="utf-8")
    pp = case / "postProcessing"
    const = {**{n: TA + 10.0 for n in ("Tz0250", "Tz0500", "Tz0750", "Tz0900", "Tz0975", "airMean")},
             "bars_volAverage": TA + 50.0, "bars_max": TA + 52.0, "T_walls": T_WALL_MEAN, "T_roof": T_ROOF_MEAN}
    const["Tz0500"] = TA + rise_mid
    for name, v in const.items():
        _dat(pp / "air" / name / "0" / "surfaceFieldValue.dat", [f"{t} {v}" for t in times])
    _dat(pp / "bars/q_bars/0/wallHeatFlux.dat", [f"{t} bars_to_air -1 -1 {-POWER}" for t in times])
    rows = []
    for t in times:
        rows += [f"{t} walls -1 -1 {-wall_flux_w}", f"{t} roof -1 -1 {-roof_flux_w}", f"{t} floor 0 0 0",
                 f"{t} air_to_bars 1 1 {POWER}"]
    _dat(pp / "air/q_air/0/wallHeatFlux.dat", rows)
    assert mc.history(case, "T_walls")[-1][0] == last
    return case


# --------------------------------------------------------------------------- review point 1
def test_counterexample_wall_split_is_not_a_pass(tmp_path):
    """Wall halves at 313.685091 +/- 3 K: patch-mean formula gives +0.73 %, the actual flux +1.18 %."""
    r = load("reduce")
    a_w = 2.4
    exact = sum(a_w / 2 * (2.61 * (t - TA) + 0.9 * SIGMA * (t**4 - TA**4)) for t in (T_WALL_MEAN - 3, T_WALL_MEAN + 3))
    mean_formula = a_w * (2.61 * (T_WALL_MEAN - TA) + 0.9 * SIGMA * (T_WALL_MEAN**4 - TA**4))
    assert exact - mean_formula == pytest.approx(a_w * 0.9 * SIGMA * (6 * T_WALL_MEAN**2 * 9 + 81), rel=1e-6)
    roof = 0.36 * (3.81 * (T_ROOF_MEAN - TA) + 0.9 * SIGMA * (T_ROOF_MEAN**4 - TA**4))   # roof held fixed, uniform
    case = fake_run(tmp_path, wall_flux_w=exact, roof_flux_w=roof)
    out = r.reduce_case(case, expected_steps=3000)
    hb = out["heat_balance"]
    assert hb["basis"].startswith("integrated")
    assert hb["outer_surfaces_W"] == pytest.approx(exact + roof, rel=1e-9)
    assert hb["error_pct"] > 1.0
    assert out["outside"]["loss_roof_W"] == pytest.approx(roof, rel=1e-9)
    assert hb["estimate_from_patch_means_W"] == pytest.approx(mean_formula + roof, rel=1e-9)
    assert hb["estimate_from_patch_means_W"] == pytest.approx(146.103225, abs=1e-5)   # +0.7284 %: old gate passed
    assert hb["outer_surfaces_W"] == pytest.approx(146.754034, abs=1e-5)              # +1.1771 %: above 1 %
    assert hb["error_pct"] == pytest.approx(1.1771, abs=1e-4)


def test_heat_balance_not_established_without_integrated_flux():
    """The committed runs recorded no per-face exterior flux: no heat-balance pass is issued."""
    r = load("reduce")
    stored = json.loads((CASE / "results.json").read_text(encoding="utf-8"))
    checks = r.checks(stored)
    assert checks["heat_balance_within_limit"] is None
    assert checks["mid_height_rise_within_limit"] is False                # the nominal miss stands
    assert checks["mid_height_rise_against_iec_pct"] == pytest.approx(-27.55, abs=0.005)
    assert checks["numerical_uncertainty_mid_height_pct"] == pytest.approx(1.718, abs=0.001)
    assert checks["numerical_uncertainty_within_limit"] is None          # round 3: window not recorded
    assert checks["runs_complete"] is None
    assert stored["checks_on_fine_grid"] == checks


# --------------------------------------------------------------------------- review point 2
def test_install_fields_keeps_unrelated_files(tmp_path):
    mc = load("make_case")
    (tmp_path / "0").mkdir()
    (tmp_path / "0/keep").write_text("x", encoding="utf-8")
    (tmp_path / "0.orig").mkdir()
    with pytest.raises(FileExistsError):
        mc.install_fields(tmp_path)
    assert (tmp_path / "0/keep").exists()


def test_install_fields_replaces_split_mesh_output(tmp_path):
    mc = load("make_case")
    (tmp_path / "0/air").mkdir(parents=True)
    (tmp_path / "0/cellToRegion").write_text("x", encoding="utf-8")
    (tmp_path / "0/air/cellToRegion").write_text("x", encoding="utf-8")
    (tmp_path / "0.orig/air").mkdir(parents=True)
    (tmp_path / "0.orig/air/T").write_text("T", encoding="utf-8")
    mc.install_fields(tmp_path)
    assert (tmp_path / "0/air/T").read_text(encoding="utf-8") == "T"
    assert not (tmp_path / "0/cellToRegion").exists()


def test_fresh_write_rejects_nonempty_target(tmp_path):
    mc = load("make_case")
    (tmp_path / "keep").write_text("x", encoding="utf-8")
    with pytest.raises(FileExistsError):
        mc.write(tmp_path, "coarse", 2.61, 3.81, 10, 4)
    assert sorted(p.name for p in tmp_path.iterdir()) == ["keep"]


def test_fresh_write_into_empty_target(tmp_path):
    mc = load("make_case")
    s = mc.write(tmp_path / "new", "coarse", 2.61, 3.81, 10, 4)
    assert s["iterations"] == 10 and (tmp_path / "new/system/controlDict").exists()


def test_execute_refuses_existing_decomposition(tmp_path):
    mc = load("make_case")
    (tmp_path / "processor0/1000").mkdir(parents=True)
    with pytest.raises(FileExistsError):
        mc.execute(tmp_path, 4, None)
    assert (tmp_path / "processor0/1000").exists()


# --------------------------------------------------------------------------- review point 3
@pytest.mark.parametrize("kw", [{"finished": False}, {"steps": 2990}, {"last_time": 2990}])
def test_incomplete_run_is_rejected(tmp_path, kw):
    r = load("reduce")
    case = fake_run(tmp_path, **kw)
    with pytest.raises(r.IncompleteRun):
        r.reduce_case(case, expected_steps=3000)


def test_complete_run_uses_common_final_window(tmp_path):
    r = load("reduce")
    case = fake_run(tmp_path)
    out = r.reduce_case(case, expected_steps=3000)
    assert out["air_rise_K"]["0.5"]["samples"] == 50
    assert out["window"] == {"first": 2510, "last": 3000, "samples": 50}


# --------------------------------------------------------------------------- round 3, point 1
def _stored():
    return json.loads((CASE / "results.json").read_text(encoding="utf-8"))


def test_stored_grids_without_window_are_not_verified():
    r = load("reduce")
    g = _stored()["grids"]
    assert all("window" not in g[k] for k in r.GRIDS)                    # legacy reduction: no window record
    assert [r.complete(g[k], k) for k in r.GRIDS] == [None, None, None]


@pytest.mark.parametrize("window", [{"first": 2500, "last": 2990, "samples": 50},   # the review's repro
                                    {"first": 2510, "last": 3000, "samples": 49},
                                    {"first": 2510.0, "last": float("nan"), "samples": 50},
                                    {"first": "2510", "last": 3000, "samples": 50},
                                    {"first": 2510, "last": 3000}, "2510-3000"])
def test_wrong_window_fails_regate(tmp_path, window):
    """grids.fine.window shifted to 2500-2990 with a 3000-step manifest: not complete, no uncertainty pass."""
    r = load("reduce")
    stored = _stored()
    stored["grids"]["fine"]["window"] = window
    (tmp_path / "results.json").write_text(json.dumps(stored), encoding="utf-8")
    r.regate(str(tmp_path))
    c = json.loads((tmp_path / "results.json").read_text(encoding="utf-8"))["checks_on_fine_grid"]
    assert c["runs_complete"] is False
    assert c["numerical_uncertainty_within_limit"] is None
    assert c["mid_height_rise_within_limit"] is False


def test_expected_window_on_all_grids_allows_the_pass(tmp_path):
    r = load("reduce")
    stored = _stored()
    for k in r.GRIDS:
        stored["grids"][k]["window"] = {"first": np.int32(2510), "last": np.int64(3000), "samples": np.int32(50)}
    assert [r.complete(stored["grids"][k], k) for k in r.GRIDS] == [True, True, True]
    c = r.checks(stored)
    assert c["runs_complete"] is True and c["numerical_uncertainty_within_limit"] is True
    assert type(c["numerical_uncertainty_within_limit"]) is bool


@pytest.mark.parametrize("damage", ["drop_level", "drop_bars_max", "short_samples", "nan_samples"])
def test_missing_or_short_monitor_fails(damage):
    r = load("reduce")
    fine = _stored()["grids"]["fine"]
    fine["window"] = {"first": 2510, "last": 3000, "samples": 50}
    if damage == "drop_level":
        del fine["air_rise_K"]["0.9"]
    elif damage == "drop_bars_max":
        del fine["bars_max_rise_K"]
    elif damage == "short_samples":
        fine["air_mean_rise_K"]["samples"] = 49
    else:
        fine["bars_mean_rise_K"]["samples"] = float("nan")
    assert r.complete(fine, "fine") is False


def test_nan_inputs_give_unknown_not_a_verdict():
    """NaN in the stored summaries the checks are computed from: no verdict either way."""
    r = load("reduce")
    stored = _stored()
    for k in r.GRIDS:
        stored["grids"][k]["window"] = {"first": 2510, "last": 3000, "samples": 50}
    stored["grids"]["fine"]["air_rise_K"]["0.5"]["mean"] = float("nan")
    c = r.checks(stored)
    assert c["numerical_uncertainty_within_limit"] is None
    assert c["mid_height_rise_within_limit"] is None
    assert c["mid_height_rise_against_iec_pct"] is None


def test_new_reduction_records_the_window_and_passes_complete(tmp_path):
    r = load("reduce")
    out = r.reduce_case(fake_run(tmp_path), expected_steps=3000)
    assert r.complete(out, "fine") is True


# --------------------------------------------------------------------------- round 3, point 2
def _published(tmp_path):
    outdir = tmp_path / "out"
    outdir.mkdir()
    for n in ("results.json", "results.md", "profiles.png"):
        (outdir / n).write_bytes((CASE / n).read_bytes())
    return outdir


def test_missing_input_leaves_published_results_intact(tmp_path):
    r = load("reduce")
    outdir = _published(tmp_path)
    before = {n: (outdir / n).read_bytes() for n in ("results.json", "results.md", "profiles.png")}
    with pytest.raises(r.MissingInput):
        r.main(str(tmp_path / "nonexistent"), str(outdir))
    assert {n: (outdir / n).read_bytes() for n in before} == before
    assert sorted(p.name for p in outdir.iterdir()) == sorted(before)


def test_missing_published_sensitivity_case_is_refused(tmp_path):
    """All three grids present but the published sensitivity runs absent: the set is not replaced."""
    r = load("reduce")
    outdir = _published(tmp_path)
    before = (outdir / "results.json").read_bytes()
    runs = tmp_path / "runs"
    for g in r.GRIDS:
        (runs / g).mkdir(parents=True)
        (runs / g / "manifest.json").write_text("{}", encoding="utf-8")
    with pytest.raises(r.MissingInput, match="eps_bars_0p1"):
        r.main(str(runs), str(outdir))
    assert (outdir / "results.json").read_bytes() == before


def test_failed_reduction_leaves_published_results_intact(tmp_path):
    r = load("reduce")
    outdir = tmp_path / "out"
    outdir.mkdir()
    (outdir / "results.json").write_text('{"grids": {}, "sensitivity_coarse": {}}', encoding="utf-8")
    runs = tmp_path / "runs"
    runs.mkdir()
    for g in r.GRIDS:                                                      # fine stopped at 2990 of 3000
        fake_run(tmp_path / f"src_{g}", steps=2990 if g == "fine" else 3000).rename(runs / g)
    with pytest.raises(r.IncompleteRun):
        r.main(str(runs), str(outdir))
    assert sorted(p.name for p in outdir.iterdir()) == ["results.json"]
    assert (outdir / "results.json").read_text(encoding="utf-8") == '{"grids": {}, "sensitivity_coarse": {}}'


def test_cli_missing_input_exits_nonzero(tmp_path):
    import subprocess

    outdir = _published(tmp_path)
    before = (outdir / "results.json").read_bytes()
    p = subprocess.run([sys.executable, str(CASE / "reduce.py"), str(tmp_path / "nonexistent"), str(outdir)],
                       capture_output=True, text=True)
    assert p.returncode != 0 and "unchanged" in p.stderr
    assert (outdir / "results.json").read_bytes() == before


def test_expected_steps_from_case_yaml():
    r = load("reduce")
    assert [r.expected_steps(g) for g in ("coarse", "medium", "fine")] == [3000, 3000, 3000]
    assert {r.expected_steps(k) for k in r.SENSITIVITY} == {1500}


# --------------------------------------------------------------------------- review point 6
def test_roof_correlation_transition_of_lloyd_and_moran():
    mc = load("make_case")
    assert mc.nu_roof(9e6) == pytest.approx(0.15 * 9e6 ** (1 / 3))       # 31.20, turbulent branch
    assert mc.nu_roof(9e6) == pytest.approx(31.20, abs=0.01)
    assert mc.nu_roof(2e6) == pytest.approx(0.54 * 2e6**0.25)
    with pytest.raises(ValueError):
        mc.nu_roof(1e4)                                                   # below 2.2e4: outside the source


def test_roof_correlation_at_the_transition_and_odd_inputs():
    """At exactly 8e6 the upper branch is used (30.000, not 28.719), as README reference 10 now states."""
    mc = load("make_case")
    assert mc.nu_roof(8e6) == pytest.approx(30.000, abs=1e-9)
    assert mc.nu_roof(np.float32(2e6)) == pytest.approx(20.307, abs=1e-3)
    assert mc.nu_roof(np.int32(9_000_000)) == pytest.approx(31.201, abs=1e-3)
    with pytest.raises(ValueError):
        mc.nu_roof(float("nan"))
    with pytest.raises(ValueError):
        mc.nu_roof(1.7e9)                                                 # above the assumed 1.6e9 bound


def test_roof_scalar_domains():
    import datetime

    mc = load("make_case")
    for bad in (True, np.bool_(True), np.ma.masked, np.ma.array(309, mask=True), np.nan, np.inf, None,
                np.timedelta64(309, "D"), np.datetime64("2026-01-01"), datetime.timedelta(days=1),
                datetime.datetime(2026, 1, 1), 309 + 0j, "invalid", np.array([22_000])):
        with pytest.raises((ValueError, TypeError)):
            mc.h_roof(bad)
        with pytest.raises((ValueError, TypeError)):
            mc.nu_roof(bad)
    # case.yaml air properties at 308.575 K give Ra = 225475.72 for a 309 K roof.
    assert mc.h_roof(np.int32(309)) == pytest.approx(2.16566644)
    lo, _, hi = mc.ROOF_RA
    assert mc.nu_roof(lo) == pytest.approx(0.54 * lo**0.25)
    assert mc.nu_roof(hi) == pytest.approx(0.15 * hi**(1 / 3))
    for ra in (lo - 1, hi + 1):
        with pytest.raises(mc.RoofCorrelationOutOfRange):
            mc.nu_roof(ra)


def test_invalid_surface_history_is_not_an_unavailable_suggestion(tmp_path):
    r = load("reduce")
    case = fake_run(tmp_path)
    for name in ("T_roof", "T_walls"):
        column = case / f"postProcessing/air/{name}/0/surfaceFieldValue.dat"
        for bad in ("nan", "", "invalid", "-1", "0"):
            _dat(column, [f"{t} {bad}" for t in r.window_times(3000)])
            with pytest.raises((r.IncompleteRun, ValueError), match=name):
                r.reduce_case(case, np.int32(3000))
        _dat(column, [f"{t} 309" for t in r.window_times(3000)])
    outside = r.reduce_case(case, np.int32(3000))["outside"]
    assert outside["h_roof_suggested"] == pytest.approx(2.16566644)
    assert "h_roof_suggested_reason" not in outside


def test_ambient_surfaces_keep_the_integrated_balance(tmp_path):
    r = load("reduce")
    case = fake_run(tmp_path, wall_flux_w=0)
    for name in ("T_walls", "T_roof"):
        _dat(case / f"postProcessing/air/{name}/0/surfaceFieldValue.dat",
             [f"{t} {TA}" for t in r.window_times(3000)])
    rec = r.reduce_case(case, 3000)
    assert rec["outside"]["h_roof_suggested"] is None
    assert rec["outside"]["radiative_part_of_loss"] is None
    assert rec["heat_balance"]["outer_surfaces_W"] == 0
    assert rec["heat_balance"]["error_pct"] == -100


def test_light_load_reduces_three_generated_grids(tmp_path):
    """At 100 A and 308.20 K roof temperature, Ra = 13314.99 is below the 22000 limit."""
    import subprocess

    pytest.importorskip("matplotlib")
    mc = load("make_case")
    mc.CFG["busbars"]["current_a"] = 100
    runs, dest = tmp_path / "runs", _minimal_out(tmp_path)
    # R = rho_20 (1 + alpha * 50) L/A from case.yaml. Uniform roof loss includes radiation.
    power = 3 * 100**2 * 0.00003094328475
    roof = 0.36 * (3.81 * 0.05 + 0.9 * SIGMA * (308.20**4 - TA**4))
    times = range(2510, 3001, 10)
    for grid in mc.GRIDS:
        case = runs / grid
        setup = mc.write(case, grid, 2.61, 3.81, 3000, 4)
        assert setup["power"]["total_w"] == pytest.approx(power)
        manifest = dict(steps=3000, finished=True, cells_total=sum(setup["cells"].values()), wall_s={"solver": 1})
        (case / "manifest.json").write_text(json.dumps(manifest), encoding="utf-8")
        pp = case / "postProcessing"
        for name in ("Tz0250", "Tz0500", "Tz0750", "Tz0900", "Tz0975", "airMean", "bars_volAverage", "bars_max",
                     "T_walls", "T_roof"):
            value = {"T_walls": 308.186510, "T_roof": 308.20}.get(name, TA + 0.25)
            _dat(pp / f"air/{name}/0/surfaceFieldValue.dat", [f"{t} {value}" for t in times])
        _dat(pp / "bars/q_bars/0/wallHeatFlux.dat", [f"{t} bars_to_air -1 -1 {-power}" for t in times])
        _dat(pp / "air/q_air/0/wallHeatFlux.dat",
             [f"{t} {patch} -1 -1 {-q}" for t in times for patch, q in (("walls", power - roof), ("roof", roof))])
    _cut(runs / "fine")
    proc = subprocess.run([sys.executable, CASE / "reduce.py", runs, dest], capture_output=True, text=True)
    assert proc.returncode == 0, proc.stderr
    out = json.loads((dest / "results.json").read_text(encoding="utf-8"))
    for grid in mc.GRIDS:
        record = out["grids"][grid]
        outside = record["outside"]
        assert outside["h_roof_suggested"] is None
        assert "outside the Lloyd and Moran range 22000" in outside["h_roof_suggested_reason"]
        assert outside["h_roof_used"] == 3.81 and outside["h_wall_used"] == 2.61
        assert outside["roof_rise_K"] == pytest.approx(0.05)
        assert outside["wall_rise_K"] == pytest.approx(0.036510)
        assert outside["loss_roof_W"] == pytest.approx(roof)
        assert record["heat_balance"]["outer_surfaces_W"] == pytest.approx(power, abs=1e-12)
    checks = out["checks_on_fine_grid"]
    assert checks["runs_complete"] is True and checks["heat_balance_within_limit"] is True
    assert checks["mid_height_rise_within_limit"] is True and checks["numerical_uncertainty_within_limit"] is True


# --------------------------------------------------------------------------- round 4, point 1
CELLS = (100776, 211640, 402948)                  # the published lattice totals


def _grid_runs(tmp_path, rises, cells=CELLS, *, radiation=True):
    """Three complete synthetic grids, wall flux = power, roof flux zero (heat balance exactly 0 %)."""
    r = load("reduce")
    runs = tmp_path / "runs"
    runs.mkdir()
    for g, rise, n in zip(r.GRIDS, rises, cells):
        fake_run(tmp_path / f"src_{g}", cells=n, rise_mid=rise, wall_flux_w=POWER).rename(runs / g)
        pp = runs / g / "postProcessing/air"
        if not radiation:
            setup = runs / g / "case_setup.json"
            setup.write_text(json.dumps(dict(json.loads(setup.read_text()), radiation_model="none")))
        else:
            for patch, q in (("walls", 50.0), ("roof", 20.0), ("floor", 0.0), ("air_to_bars", -70.0)):
                _dat(pp / f"qr_{patch}/0/surfaceFieldValue.dat", [f"{t} {q}" for t in range(10, 3001, 10)])
        _dat(pp / "yPlus/0/yPlus.dat", ["3000 air_to_bars 0.1 1.0 0.5"])
    return r, runs


def _reduced(tmp_path, rises, cells=CELLS):
    r, runs = _grid_runs(tmp_path, rises, cells)
    res = {g: r.reduce_case(runs / g, 3000) for g in r.GRIDS}
    out = {"grids": res, "grid_study": r.grid_study(res)}
    return r, out, r.checks(out)


def test_coarse_equals_medium_gives_no_uncertainty_pass(tmp_path):
    """Rises 12, 12, 18 K: the fine change is 100 x 6 / 18 = 33.333 %, R = 6/0; no basis for a 5 % pass."""
    r, out, c = _reduced(tmp_path, (12.0, 12.0, 18.0))
    u = out["grid_study"]["items"]["air rise at 0.5 h (K)"]
    assert u["change_fine_pct"] == pytest.approx(100 * 6 / 18)
    assert u["U_fine_pct"] is None and u["U_numerical_fine_pct"] is None
    assert u["state"] == "undefined"     # study.py's own state; reduce.py no longer overrides it
    assert c["runs_complete"] is True and c["heat_balance_within_limit"] is True
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None


def test_all_three_equal_is_no_change(tmp_path):
    """Rises 12, 12, 12 K and constant histories: no grid change, no iterative range, U = 0 and a pass."""
    r, out, c = _reduced(tmp_path, (12.0, 12.0, 12.0))
    u = out["grid_study"]["items"]["air rise at 0.5 h (K)"]
    assert u["state"] == "no change" and u["U_fine_pct"] == 0.0 and u["U_numerical_fine_pct"] == 0.0
    assert c["numerical_uncertainty_within_limit"] is True


def test_nan_history_and_int32_cells(tmp_path):
    """A NaN mid-height history is not a complete run (round 6: rejected on reduction, not just unknown);
    NumPy int32 cell counts give the same result as int."""
    (tmp_path / "nan").mkdir()
    with pytest.raises(RuntimeError, match="medium/Tz0500: 50 non-finite"):
        _reduced(tmp_path / "nan", (12.0, float("nan"), 12.0))
    r, out, c = _reduced(tmp_path, (12.0, 12.0, 12.0))
    for g, n in zip(r.GRIDS, CELLS):
        out["grids"][g]["manifest"]["cells_total"] = np.int32(n)
        out["grids"][g]["air_rise_K"]["0.5"]["mean"] = 12.0
    c = r.checks(out)
    assert c["numerical_uncertainty_mid_height_pct"] == 0.0 and c["numerical_uncertainty_within_limit"] is True


# --------------------------------------------------------------------------- round 4, point 2
def _windowed():
    stored = _stored()
    for k in ("coarse", "medium", "fine"):
        stored["grids"][k]["window"] = {"first": 2510, "last": 3000, "samples": 50}
    return stored


def test_regate_recomputes_uncertainty_from_summaries(tmp_path):
    """Fine mid-height half-range 1.0 K: iterative 100 x 1 / 10.44386367 = 9.57500 %, with grid 1.68782 %
    the numerical uncertainty is (1.68782^2 + 9.57500^2)^0.5 = 9.72262 %, above 5 %; the cached 1.718 % is stale.
    Grid part: two-ratio order 4.79706, capped at 2, GCI denominator from r21 = 1.239416 (#6169)."""
    stored = _windowed()
    stored["grids"]["fine"]["air_rise_K"]["0.5"]["half_range"] = 1.0
    (tmp_path / "results.json").write_text(json.dumps(stored), encoding="utf-8")
    import subprocess

    p = subprocess.run([sys.executable, str(CASE / "reduce.py"), "--regate", str(tmp_path)], capture_output=True)
    assert p.returncode == 0, p.stderr
    out = json.loads((tmp_path / "results.json").read_text(encoding="utf-8"))
    c = out["checks_on_fine_grid"]
    assert c["numerical_uncertainty_mid_height_pct"] == pytest.approx(9.72262, abs=5e-5)
    assert c["numerical_uncertainty_within_limit"] is False
    u = out["grid_study"]["items"]["air rise at 0.5 h (K)"]
    assert u["U_iterative_fine_pct"] == pytest.approx(9.57500, abs=5e-5)
    assert u["U_fine_pct"] == pytest.approx(1.68782, abs=5e-5)


def test_checks_ignore_stale_cached_percentages():
    """Cached mid-height miss 0 % and cached heat balance 0 % with an integrated loss of 160 W: both recomputed."""
    r = load("reduce")
    stored = _windowed()
    stored["grids"]["fine"]["against_iec_pct"]["dt_0p5_K"] = 0.0
    stored["grid_study"]["items"]["air rise at 0.5 h (K)"]["U_numerical_fine_pct"] = 0.0
    for k in r.GRIDS:
        stored["grids"][k]["heat_balance"].update(basis=r.BASIS_INTEGRATED, outer_surfaces_W=160.0, error_pct=0.0)
    c = r.checks(stored)
    assert c["mid_height_rise_against_iec_pct"] == pytest.approx(-27.5458, abs=5e-5)
    assert c["mid_height_rise_within_limit"] is False
    assert c["heat_balance_pct_all_grids"][2] == pytest.approx(100 * (160.0 / POWER - 1))   # +10.3093 %
    assert c["heat_balance_within_limit"] is False
    assert c["numerical_uncertainty_mid_height_pct"] == pytest.approx(1.71795, abs=5e-5)


def test_regate_of_published_results_is_byte_stable(tmp_path):
    r = load("reduce")
    for n in ("results.json", "results.md"):
        (tmp_path / n).write_bytes((CASE / n).read_bytes())
    r.regate(str(tmp_path))
    for n in ("results.json", "results.md"):
        assert (tmp_path / n).read_bytes() == (CASE / n).read_bytes(), n


# --------------------------------------------------------------------------- round 4, point 3
def _cut(run: Path) -> None:
    x, z = np.meshgrid(np.linspace(0, 0.6, 5), np.linspace(0, 1, 5))
    rows = [f"{a} 0.3 {b} {TA + 10 * b}" for a, b in zip(x.ravel(), z.ravel())]
    _dat(run / "postProcessing/air/cut/3000/T_mid.raw", rows)


def _minimal_out(tmp_path):
    outdir = tmp_path / "out"
    outdir.mkdir()
    (outdir / "results.json").write_text('{"grids": {}, "sensitivity_coarse": {}}', encoding="utf-8")
    return outdir


def test_cleanup_keeps_files_it_did_not_create(tmp_path, monkeypatch):
    """A sentinel at out/.profiles.png.tmp and a figure that fails: the sentinel and the published file survive."""
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    outdir = _minimal_out(tmp_path)
    (outdir / ".profiles.png.tmp").write_text("another reduction", encoding="utf-8")

    def boom(*a, **k):
        raise RuntimeError("figure failed")

    monkeypatch.setattr(r, "figure", boom)
    with pytest.raises(RuntimeError, match="figure failed"):
        r.main(str(runs), str(outdir))
    assert sorted(q.name for q in outdir.iterdir()) == [".profiles.png.tmp", "results.json"]
    assert (outdir / ".profiles.png.tmp").read_text(encoding="utf-8") == "another reduction"


def test_missing_fine_cut_leaves_published_results_intact(tmp_path):
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    outdir = _minimal_out(tmp_path)
    with pytest.raises(r.MissingInput, match="T_mid.raw"):
        r.main(str(runs), str(outdir))
    assert sorted(q.name for q in outdir.iterdir()) == ["results.json"]


def test_complete_reduction_replaces_all_and_leaves_no_staging(tmp_path):
    pytest.importorskip("matplotlib")
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    _cut(runs / "fine")
    outdir = _minimal_out(tmp_path)
    r.main(str(runs), str(outdir))
    assert sorted(q.name for q in outdir.iterdir()) == ["profiles.png", "results.json", "results.md"]
    out = json.loads((outdir / "results.json").read_text(encoding="utf-8"))
    assert out["checks_on_fine_grid"]["runs_complete"] is True


# --------------------------------------------------------------------------- round 5, point 1
@pytest.mark.parametrize("cells", [(100776,) * 3, (402948, 211640, 100776), (100776, 211640, 211640), (0, 211640, 402948)])
def test_one_mesh_or_unrefined_grids_give_no_uncertainty_pass(tmp_path, cells):
    """One mesh in three folders: ratios (100776/100776)^(1/3) = 1, no discretization evidence, so no grid U
    and no uncertainty verdict; the midpoint and heat-balance verdicts are unaffected."""
    r, out, c = _reduced(tmp_path, (12.0, 12.0, 12.0), cells=cells)
    u = out["grid_study"]["items"]["air rise at 0.5 h (K)"]
    assert u["state"].startswith("not established") and u["U_fine_pct"] is None
    assert u["U_numerical_fine_pct"] is None
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None
    assert c["runs_complete"] is True and c["heat_balance_within_limit"] is True
    assert c["mid_height_rise_within_limit"] is True         # 100 x (12 / 14.414434 - 1) = -16.7501 %


def test_int32_equal_cells_give_no_uncertainty_pass(tmp_path):
    r, out, c = _reduced(tmp_path, (12.0, 12.0, 12.0))
    assert c["numerical_uncertainty_within_limit"] is True
    for g in r.GRIDS:
        out["grids"][g]["manifest"]["cells_total"] = np.int32(100776)
    c = r.checks(out)
    assert c["numerical_uncertainty_mid_height_pct"] is None and c["numerical_uncertainty_within_limit"] is None


def test_equal_cells_ratio_is_one():
    r = load("reduce")
    stored = _windowed()
    for g in r.GRIDS:
        stored["grids"][g]["manifest"]["cells_total"] = 100776
    assert r.grid_study(stored["grids"])["refinement_ratios"] == [1.0, 1.0]


@pytest.mark.parametrize("damage", ["coarse_setup_everywhere", "setup_cells_mismatch", "nan_cells", "missing_cells"])
def test_mislabelled_or_undefined_grid_withholds_the_uncertainty_pass(damage):
    r = load("reduce")
    stored = _windowed()
    assert r.checks(stored)["numerical_uncertainty_within_limit"] is True      # the published 1.718 % basis
    g = stored["grids"]
    if damage == "coarse_setup_everywhere":
        for k in ("medium", "fine"):
            g[k]["setup"] = json.loads(json.dumps(g["coarse"]["setup"]))
    elif damage == "setup_cells_mismatch":
        g["fine"]["setup"]["cells"]["air"] = 98400                             # coarse air cells
    elif damage == "nan_cells":
        g["medium"]["manifest"]["cells_total"] = float("nan")
    else:
        del g["fine"]["manifest"]["cells_total"]
    c = r.checks(stored)
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None
    assert c["mid_height_rise_within_limit"] is False                          # -27.5458 % still fails


# --------------------------------------------------------------------------- round 5, point 2
def _displace_last(path: Path, new: str) -> None:
    lines = path.read_text(encoding="utf-8").splitlines()
    lines = [ln.replace("3000 ", f"{new} ", 1) if ln.startswith("3000 ") else ln for ln in lines]
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


@pytest.mark.parametrize("monitor", ["air/Tz0500/0/surfaceFieldValue.dat", "air/q_air/0/wallHeatFlux.dat"])
@pytest.mark.parametrize("new", ["2999.6", "3000.4", "nan"])
def test_displaced_final_sample_is_incomplete(tmp_path, monitor, new):
    """A final row at 2999.6 is not iteration 3000 (unit time step): only 49 of 50 window times exist."""
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    _displace_last(runs / "fine/postProcessing" / monitor, new)
    with pytest.raises(r.IncompleteRun, match="fine"):
        r.reduce_case(runs / "fine", 3000)


def test_whole_times_written_as_decimals_are_accepted(tmp_path):
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    _displace_last(runs / "fine/postProcessing/air/Tz0500/0/surfaceFieldValue.dat", "3000.0")
    assert r.reduce_case(runs / "fine", 3000)["air_rise_K"]["0.5"]["samples"] == 50


# --------------------------------------------------------------------------- round 6, point 1
def _restart(runs: Path, rel: str, rows: list[str]) -> None:
    _dat(runs / "fine/postProcessing" / rel, rows)


def _full_restart(runs: Path) -> None:
    """Round 7: a restart writes every monitor; copy each fine history after 2800 into a 2800 folder."""
    for f in list((runs / "fine/postProcessing").glob("*/*/0/*.dat")):
        _dat(f.parents[1] / "2800" / f.name,
             [s for s in f.read_text().splitlines() if not s.startswith("#") and float(s.split()[0]) > 2800])


def test_restart_drops_superseded_rows_of_the_older_run(tmp_path):
    """A restart from 2800 that ends at 2999.6: the older run's 3000 row is superseded and must not fill the
    window (old valid 2510-2800 = 30 times, new 2810-2990 = 19 times, 49 of 50)."""
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    _full_restart(runs)
    _restart(runs, "air/Tz0500/2800/surfaceFieldValue.dat",
             [f"{t} 320.15" for t in range(2810, 3000, 10)] + ["2999.6 320.15"])
    with pytest.raises(r.IncompleteRun, match="fine"):
        r.reduce_case(runs / "fine", 3000)


def test_complete_restart_uses_only_the_new_rows_after_the_boundary(tmp_path):
    """Restart from 2800 to 3000 at 338.15 K (rise 30 K): window mean (30 x 12 + 20 x 30) / 50 = 19.2 K."""
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    _full_restart(runs)
    _restart(runs, "air/Tz0500/2800/surfaceFieldValue.dat", [f"{t} 338.15" for t in range(2810, 3001, 10)])
    m = r.reduce_case(runs / "fine", 3000)["air_rise_K"]["0.5"]
    assert m["samples"] == 50 and m["mean"] == pytest.approx((30 * 12 + 20 * 30) / 50)


@pytest.mark.parametrize("patches", [("walls",), ("roof",), ()])
def test_restart_flux_needs_both_patches_from_the_active_segment(tmp_path, patches):
    """The restart writes 2810-3000 but lacks a patch: the older run's patch must not be borrowed."""
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    _full_restart(runs)
    rows = []
    for t in range(2810, 3001, 10):
        rows += [f"{t} {p} -1 -1 {-POWER if p == 'walls' else 0.0}" for p in patches]
        rows += [f"{t} floor 0 0 0"]
    _restart(runs, "air/q_air/2800/wallHeatFlux.dat", rows)
    with pytest.raises(r.IncompleteRun, match="fine"):
        r.reduce_case(runs / "fine", 3000)


def test_merge_restarts_keeps_the_restart_time_of_the_older_run():
    mc = load("make_case")
    merged = mc.merge_restarts([(0.0, {2790.0: "a", 2800.0: "a", 2810.0: "a"}), (2800.0, {2810.0: "b"})])
    assert merged == {2790.0: "a", 2800.0: "a", 2810.0: "b"}


# --------------------------------------------------------------------------- round 6, point 2
PHYSICAL = [("emissivity_bars", 0.1), ("emissivity_enclosure", 0.5), ("ambient_k", 300.0),
            ("h_out_wall", 3.0), ("h_out_roof", 4.0), ("power", {"total_w": 100.0})]


@pytest.mark.parametrize("key, coarse", PHYSICAL)
def test_different_physical_inputs_withhold_grid_uncertainty(tmp_path, key, coarse):
    """Rises 13.12, 12.1, 12 K would give U = 1.94286 % (a pass); with one coarse input changed the three
    runs are not one refinement study (ITTC 7.5-03-01-01, 3.3), so no uncertainty verdict is issued."""
    r, runs = _grid_runs(tmp_path, (13.12, 12.1, 12.0))
    for k in r.GRIDS:
        s = _stored()["grids"][k]["setup"]
        s[key] = coarse if k == "coarse" else s[key]
        (runs / k / "case_setup.json").write_text(json.dumps(s))
    res = {k: r.reduce_case(runs / k, 3000) for k in r.GRIDS}
    c = r.checks({"grids": res})
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None
    assert "physical inputs" in r.grid_study(res)["items"]["air rise at 0.5 h (K)"]["state"]


def test_same_physical_inputs_keep_the_uncertainty(tmp_path):
    """Same published setups on all grids: U = 125 x 0.10 / (12 (r21^2 - 1)) with r21 = 1.239416 = 1.94286 % (GCI denominator from r21, #6169)."""
    r, runs = _grid_runs(tmp_path, (13.12, 12.1, 12.0))
    for k in r.GRIDS:
        (runs / k / "case_setup.json").write_text(json.dumps(_stored()["grids"][k]["setup"]))
    res = {k: r.reduce_case(runs / k, 3000) for k in r.GRIDS}
    c = r.checks({"grids": res})
    rr = 1.239416
    assert c["numerical_uncertainty_mid_height_pct"] == pytest.approx(125 * 0.10 / (12 * (rr**2 - 1)), rel=1e-4)
    assert c["numerical_uncertainty_within_limit"] is True


def test_physical_input_recorded_on_one_grid_only_is_a_fault():
    r = load("reduce")
    stored = _stored()
    stored["grids"]["coarse"]["setup"].pop("emissivity_bars")
    assert "physical inputs" in r.grid_fault(stored["grids"])
    stored = _stored()
    stored["grids"]["fine"]["setup"]["ambient_k"] = float("nan")
    assert "physical inputs" in r.grid_fault(stored["grids"])
    stored = _stored()
    stored["grids"]["fine"]["setup"]["ambient_k"] = np.float32(308.15)   # 308.149993896..., not equal
    assert "physical inputs" in r.grid_fault(stored["grids"])
    assert r.grid_fault(_stored()["grids"]) is None


# --------------------------------------------------------------------------- round 6, point 3
@pytest.mark.parametrize("monitor", ["Tz0250", "airMean", "bars_volAverage", "bars_max"])
@pytest.mark.parametrize("bad", ["nan", "inf"])
def test_nonfinite_required_reading_is_incomplete(tmp_path, monitor, bad):
    """3000 nan in a required monitor: 49 finite readings of 50; the run is not complete."""
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    f = runs / f"fine/postProcessing/air/{monitor}/0/surfaceFieldValue.dat"
    lines = f.read_text(encoding="utf-8").splitlines()
    f.write_text("\n".join(ln.split()[0] + f" {bad}" if ln.startswith("3000 ") else ln for ln in lines) + "\n")
    with pytest.raises(r.IncompleteRun, match="fine"):
        r.reduce_case(runs / "fine", 3000)


def test_nonfinite_flux_reading_is_incomplete(tmp_path):
    r, runs = _grid_runs(tmp_path, (12.0, 12.0, 12.0))
    f = runs / "fine/postProcessing/air/q_air/0/wallHeatFlux.dat"
    text = f.read_text()
    assert "3000 roof -1 -1 -0.0" in text
    f.write_text(text.replace("3000 roof -1 -1 -0.0", "3000 roof -1 -1 nan"))
    with pytest.raises(r.IncompleteRun, match="fine"):
        r.reduce_case(runs / "fine", 3000)


@pytest.mark.parametrize("field", ["mean", "half_range", "drift"])
def test_stored_nonfinite_summary_is_not_complete(field):
    """A stored 0.25 h summary with NaN: complete() is False, so no pass stands."""
    r = load("reduce")
    stored = _windowed()
    stored["grids"]["fine"]["air_rise_K"]["0.25"][field] = float("nan")
    assert r.complete(stored["grids"]["fine"], "fine") is False
    stored["grids"]["fine"]["air_rise_K"]["0.25"][field] = np.float32(1.0)
    assert r.complete(stored["grids"]["fine"], "fine") is True


# --------------------------------------------------------------------------- round 7, point 1
def _restart_all_but(tmp_path, skip):
    """Published setups, one restart at 2800 (manifest restarts = 1): every monitor's last 20 rows copied into a
    2800 folder, except the monitors in ``skip`` (and the end-only yPlus)."""
    r, runs = _grid_runs(tmp_path, (13.12, 12.1, 12.0))
    for k in r.GRIDS:
        (runs / k / "case_setup.json").write_text(json.dumps(_stored()["grids"][k]["setup"]))
    fine = runs / "fine"
    path = fine / "manifest.json"
    path.write_text(json.dumps(dict(json.loads(path.read_text()), restarts=1)))
    for f in list((fine / "postProcessing").glob("*/*/0/*.dat")):
        if f.parents[1].name in (*skip, "yPlus"):
            continue
        _dat(f.parents[1] / "2800" / f.name,
             [s for s in f.read_text().splitlines() if not s.startswith("#") and float(s.split()[0]) > 2800])
    return r, runs


@pytest.mark.parametrize("skip", ["q_air", "Tz0500", "bars_max"])
def test_restart_without_a_file_for_one_monitor_is_incomplete(tmp_path, skip):
    """The review's repro: no q_air (or Tz0500) file in the 2800 restart. The case timeline has the 2800 segment,
    so the older rows after 2800 are superseded and only 30 of 50 window times remain: no pass of any kind."""
    r, runs = _restart_all_but(tmp_path, (skip,))
    with pytest.raises(r.IncompleteRun, match="fine"):
        r.reduce_case(runs / "fine", 3000)
    for g in ("coarse", "medium"):                                   # the untouched grids still reduce
        assert r.reduce_case(runs / g, 3000)["window"]["samples"] == 50


def test_restart_with_every_file_still_reduces(tmp_path):
    r, runs = _restart_all_but(tmp_path, ())
    grids = {k: r.reduce_case(runs / k, 3000) for k in r.GRIDS}
    c = r.checks({"grids": grids})
    assert c["runs_complete"] is True and c["heat_balance_within_limit"] is True
    assert c["numerical_uncertainty_within_limit"] is True


def test_restored_restart_flux_gives_the_true_balance(tmp_path):
    """Restart flux at walls -160 W, roof 0: (30 x 145.046647 + 20 x 160) / 50 = 151.027988 W, +4.12374 %."""
    r, runs = _restart_all_but(tmp_path, ("q_air",))
    rows = []
    for t in range(2810, 3001, 10):
        rows += [f"{t} walls -1 -1 -160.0", f"{t} roof -1 -1 0.0", f"{t} floor 0 0 0", f"{t} air_to_bars 1 1 {POWER}"]
    _dat(runs / "fine/postProcessing/air/q_air/2800/wallHeatFlux.dat", rows)
    hb = r.reduce_case(runs / "fine", 3000)["heat_balance"]
    assert hb["outer_surfaces_W"] == pytest.approx((30 * POWER + 20 * 160) / 50)
    assert hb["outer_surfaces_W"] == pytest.approx(151.027988, abs=1e-6)
    assert hb["error_pct"] == pytest.approx(4.12374, abs=1e-5)


@pytest.mark.parametrize("count", [2, np.int32(2)])
def test_manifest_restarts_without_output_folders_is_incomplete(tmp_path, count):
    r, runs = _restart_all_but(tmp_path, ())
    path = runs / "fine/manifest.json"
    path.write_text(json.dumps(dict(json.loads(path.read_text()), restarts=int(count))))
    with pytest.raises(r.IncompleteRun, match="2 restarts"):
        r.reduce_case(runs / "fine", 3000)


# --------------------------------------------------------------------------- round 7, point 2
@pytest.mark.parametrize("key", ["emissivity_bars", "emissivity_enclosure", "ambient_k", "power"])
def test_input_unrecorded_on_every_grid_withholds_the_uncertainty(tmp_path, key):
    """The review's repro: a physical input absent on all three grids gave 1.574046 %, true. ITTC 7.5-03-01-01
    holds the other inputs fixed; without the record that is not shown, so no uncertainty verdict."""
    r = load("reduce")
    out = _windowed()
    assert r.checks(out)["numerical_uncertainty_within_limit"] is True
    for k in r.GRIDS:
        del out["grids"][k]["setup"][key]
    if key == "power":                      # no power, no IEC value to refresh: checks() on the stored summaries
        c = r.checks(out)
        assert c["mid_height_rise_against_iec_pct"] is None and c["mid_height_rise_within_limit"] is None
    else:
        (tmp_path / "results.json").write_text(json.dumps(out))
        r.regate(tmp_path)
        c = json.loads((tmp_path / "results.json").read_text())["checks_on_fine_grid"]
        assert c["mid_height_rise_within_limit"] is False              # -27.5458 % still fails
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None


def test_fresh_reduction_without_emissivities_gives_no_uncertainty(tmp_path):
    """Rises 13.12, 12.1, 12 K with both emissivities unrecorded: was 1.773967 %, true; now not established."""
    r, runs = _grid_runs(tmp_path, (13.12, 12.1, 12.0))
    for k in r.GRIDS:
        s = json.loads((runs / k / "case_setup.json").read_text())
        del s["emissivity_bars"], s["emissivity_enclosure"]
        (runs / k / "case_setup.json").write_text(json.dumps(s))
    c = r.checks({"grids": {k: r.reduce_case(runs / k, 3000) for k in r.GRIDS}})
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None


def test_fake_run_records_all_six_inputs(tmp_path):
    r = load("reduce")
    setup = json.loads((fake_run(tmp_path) / "case_setup.json").read_text())
    assert set(r.PHYSICAL_INPUTS) <= set(setup)


# --------------------------------------------------------------------------- round 7, point 3
@pytest.mark.parametrize("damage", ["copied", "nan", "missing_region", "int32_wrong_sum", "not_a_dict"])
def test_contradictory_measured_region_cells_withhold_the_uncertainty(damage):
    """The review's repro: coarse checkMesh counts (98 400 + 2 376 = 100 776) copied into medium and fine,
    whose totals say 211 640 and 402 948. The records contradict each other, so no grid study."""
    r = load("reduce")
    out = _windowed()
    g = out["grids"]
    if damage == "copied":
        for k in ("medium", "fine"):
            g[k]["manifest"]["cells"] = g["coarse"]["manifest"]["cells"].copy()
    elif damage == "nan":
        g["fine"]["manifest"]["cells"]["air"] = float("nan")
    elif damage == "missing_region":
        del g["fine"]["manifest"]["cells"]["bars"]
    elif damage == "int32_wrong_sum":
        g["fine"]["manifest"]["cells"]["air"] = np.int32(392447)
    else:
        g["fine"]["manifest"]["cells"] = 402948
    assert "region cells" in r.grid_fault(g)
    c = r.checks(out)
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None


def test_region_cells_moved_between_regions_differ_from_the_setup():
    """Same total 402 948 but 392 447 air + 10 501 bars measured against 392 448 + 10 500 in the setup."""
    r = load("reduce")
    g = _windowed()["grids"]
    g["fine"]["manifest"]["cells"] = {"air": 392447, "bars": 10501}
    assert "differ from the setup" in r.grid_fault(g)


def test_consistent_int32_region_cells_keep_the_uncertainty():
    r = load("reduce")
    out = _windowed()
    for k in r.GRIDS:
        m = out["grids"][k]["manifest"]
        m["cells"] = {x: np.int32(v) for x, v in m["cells"].items()}
    assert r.grid_fault(out["grids"]) is None
    assert r.checks(out)["numerical_uncertainty_mid_height_pct"] == pytest.approx(1.71795, abs=5e-5)


# --------------------------------------------------------------------------- round 8, point 1
@pytest.mark.parametrize("damage", ["empty_dict", "dict_value", "list", "string", "bool", "none", "nan", "int32_ok"])
def test_scalar_inputs_must_be_finite_scalars(tmp_path, damage):
    """The review's repro: emissivity_bars = {} on all three grids gave 1.574046 %, true. No emissivity can be read
    from an empty object, so the three grids are not shown to share it; uncertainty withheld. int32 is a scalar."""
    r, out = load("reduce"), _windowed()
    bad = {"empty_dict": {}, "dict_value": {"value": 0.5}, "list": [0.5], "string": "0.5", "bool": True,
           "none": None, "nan": float("nan"), "int32_ok": None}[damage]
    for g in out["grids"].values():
        if damage == "int32_ok":
            g["setup"]["h_out_wall"] = np.int32(3)          # same finite scalar on every grid: no fault
        else:
            g["setup"]["emissivity_bars"] = bad
    if damage == "int32_ok":
        assert r.grid_fault(out["grids"]) is None
        return
    assert "physical inputs" in r.grid_fault(out["grids"])
    (tmp_path / "results.json").write_text(json.dumps(out, default=str))
    r.regate(tmp_path)
    c = json.loads((tmp_path / "results.json").read_text())["checks_on_fine_grid"]
    assert c["mid_height_rise_within_limit"] is False                   # -27.5458 % still fails
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None


@pytest.mark.parametrize("damage", ["no_total", "empty", "nan_total", "scalar", "nan_other_field", "bool_total"])
def test_power_record_needs_a_finite_total(damage):
    """The review's repro: setup.power.total_w deleted on all grids gave 1.574046 %, true from checks()."""
    r, out = load("reduce"), _windowed()
    for g in out["grids"].values():
        p = g["setup"]["power"]
        if damage == "no_total":
            del p["total_w"]
        elif damage == "empty":
            g["setup"]["power"] = {}
        elif damage == "nan_total":
            p["total_w"] = float("nan")
        elif damage == "scalar":
            g["setup"]["power"] = 145.04664726562498
        elif damage == "nan_other_field":
            p["per_bar_w"] = float("nan")
        else:
            p["total_w"] = True
    assert "physical inputs" in r.grid_fault(out["grids"])
    c = r.checks(out)
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None


def test_power_fields_still_compared_across_grids():
    r, out = load("reduce"), _windowed()
    out["grids"]["coarse"]["setup"]["power"]["resistivity_ohm_m"] *= 1.01
    assert "differ between grids" in r.grid_fault(out["grids"])


def test_fresh_reduction_with_empty_emissivity_gives_no_uncertainty(tmp_path):
    """Rises 13.12, 12.1, 12 K, emissivity_bars = {} in every case_setup.json: was all four checks true
    (U = 125 x 0.10 / [12 (1.259839773^2 - 1)] = 1.773967 %); now the uncertainty is not established."""
    r, runs = _grid_runs(tmp_path, (13.12, 12.1, 12.0))
    for k in r.GRIDS:
        s = json.loads((runs / k / "case_setup.json").read_text())
        s["emissivity_bars"] = {}
        (runs / k / "case_setup.json").write_text(json.dumps(s))
    c = r.checks({"grids": {k: r.reduce_case(runs / k, 3000) for k in r.GRIDS}})
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None
    assert c["heat_balance_within_limit"] is True                     # unrelated checks unchanged


# --------------------------------------------------------------------------- round 8, point 2
@pytest.mark.parametrize("cells", [{"air": 402948, "bars": 0}, {"air": 402949, "bars": -1}, {"air": 402948},
                                   {"air": 402948, "bars": 0, "x": 0}, {"air": 392448, "copper": 10500},
                                   {"air": 392448.5, "bars": 10499.5}, {}])
@pytest.mark.parametrize("where", ["both", "setup", "manifest"])
def test_region_breakdown_needs_both_regions_positive(tmp_path, cells, where):
    """The review's repro: fine air 402 948 + bars 0 = 402 948 in setup and manifest gave 1.574046 %, true. The case
    has an air and a copper region (make_case.REGIONS); a mesh without copper cells cannot give the bar temperatures."""
    r, out = load("reduce"), _windowed()
    fine = out["grids"]["fine"]
    for source in (("setup", "manifest") if where == "both" else (where,)):
        fine[source]["cells"] = dict(cells)
    assert "region cells" in r.grid_fault(out["grids"])
    (tmp_path / "results.json").write_text(json.dumps(out))
    r.regate(tmp_path)
    c = json.loads((tmp_path / "results.json").read_text())["checks_on_fine_grid"]
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None


def test_published_region_breakdowns_pass_the_new_gate():
    r, out = load("reduce"), _windowed()
    for g in out["grids"].values():
        assert set(g["setup"]["cells"]) == set(g["manifest"]["cells"]) == {"air", "bars"}
    assert r.grid_fault(out["grids"]) is None


@pytest.mark.parametrize("source", ["setup", "manifest"])
def test_region_breakdown_recorded_as_null_is_a_fault(source):
    r, out = load("reduce"), _windowed()
    out["grids"]["fine"][source]["cells"] = None
    assert "region cells" in r.grid_fault(out["grids"])


def test_zero_fine_value_gives_no_percentage_7225():
    """A fine-grid value of exactly 0 has no percentage: U iteration and U numerical are None, not a
    ZeroDivisionError (#7225), as study.uncertainty already gives U grid None (#6339)."""
    r = load("reduce")
    stored = _windowed()
    stored["grids"]["fine"]["air_rise_K"]["0.5"]["mean"] = 0.0
    u = r.grid_study(stored["grids"])["items"]["air rise at 0.5 h (K)"]
    assert u["U_iterative_fine_pct"] is None
    assert u["U_numerical_fine_pct"] is None
    c = r.checks(stored)
    assert c["numerical_uncertainty_mid_height_pct"] is None
    assert c["numerical_uncertainty_within_limit"] is None
    other = r.grid_study(stored["grids"])["items"]["air rise at 0.975 h (K)"]
    assert other["U_numerical_fine_pct"] == pytest.approx(1.40, abs=0.005)   # the other items are unaffected


def test_regate_zero_fine_value_writes_both_or_neither(tmp_path):
    """Fine 0.5 h mean exactly 0: U iteration has no percentage, so results.md shows "not established"
    instead of a TypeError after results.json was already rewritten (second reader, round 2 note)."""
    stored = _windowed()
    stored["grids"]["fine"]["air_rise_K"]["0.5"]["mean"] = 0.0
    (tmp_path / "results.json").write_text(json.dumps(stored), encoding="utf-8")
    (tmp_path / "results.md").write_text("stale\n", encoding="utf-8")
    load("reduce").regate(str(tmp_path))
    out = json.loads((tmp_path / "results.json").read_text(encoding="utf-8"))
    assert out["grid_study"]["items"]["air rise at 0.5 h (K)"]["U_iterative_fine_pct"] is None
    md = (tmp_path / "results.md").read_text(encoding="utf-8")
    row = next(x for x in md.splitlines() if x.startswith("| air rise at 0.5 h (K) |"))
    assert row.split("|")[4].strip() == "not established"
    assert not list(tmp_path.glob(".regate-*"))      # the staging folder is removed


def test_regate_failure_leaves_published_pair_unchanged(tmp_path, monkeypatch):
    """If results.md cannot be built, neither published file changes."""
    r = load("reduce")
    for n in ("results.json", "results.md"):
        (tmp_path / n).write_bytes((CASE / n).read_bytes())
    before = {n: (tmp_path / n).read_bytes() for n in ("results.json", "results.md")}
    stored = json.loads(before["results.json"])
    stored["grids"]["fine"]["air_rise_K"]["0.5"]["half_range"] = 1.0       # json would change
    (tmp_path / "results.json").write_text(json.dumps(stored), encoding="utf-8")
    before["results.json"] = (tmp_path / "results.json").read_bytes()

    def boom(out, path):
        raise RuntimeError("md failed")
    monkeypatch.setattr(r, "write_md", boom)
    with pytest.raises(RuntimeError, match="md failed"):
        r.regate(str(tmp_path))
    assert {n: (tmp_path / n).read_bytes() for n in before} == before
    assert not list(tmp_path.glob(".regate-*"))


# --------------------------------------------------------------------------- README against the stored runs
def test_readme_stratification_claim_matches_sensitivity_runs():
    """Review of PR 9670 (s1, point 1): more radiated bar heat gives a smaller top-to-mid ratio, so the README
    must not name the radiated share as the cause of the 2.00 ratio, and the ratios it quotes must be the stored ones."""
    stored = json.loads((CASE / "results.json").read_text(encoding="utf-8"))
    sens, coarse = stored["sensitivity_coarse"], stored["grids"]["coarse"]

    def ratio(case):
        rise = case["air_rise_K"]
        return rise["0.975"]["mean"] / rise["0.5"]["mean"]

    r = [ratio(sens["eps_bars_0p1"]), ratio(coarse), ratio(sens["eps_bars_0p9"])]
    assert [round(x, 2) for x in r] == [2.16, 1.95, 1.78]
    assert r[0] > r[1] > r[2]                     # ratio falls as the radiated share rises (17, 48, 61 %)
    readme = (CASE / "README.md").read_text(encoding="utf-8")
    assert "2.16, 1.95, 1.78" in readme
    for wrong in ("and 49 % of the bar heat radiated", "the concentrated bars and the radiated share",
                  "block radiation and plumes"):
        assert wrong not in readme


# PR 9670, third fix round
def test_reference_claims_match_the_reported_measurements():
    text = (CASE / "README.md").read_text(encoding="utf-8")
    assert "measurements took about 2 h" in text
    assert "total effective power loss" in text
    for claim in ("all loss into the air", "whole 145 W into the air", "block both the radiation",
                  "spreads the losses evenly through the air"):
        assert claim not in text


def test_generated_radiation_models_and_int32_counts(tmp_path):
    mc = load("make_case")
    for enabled, model in ((True, "viewFactor"), (False, "none")):
        mc.RADIATION["on"] = enabled
        case = tmp_path / model
        mc.write(case, "coarse", 2.61, 3.81, np.int32(3000), np.int32(4))
        assert json.loads((case / "case_setup.json").read_text())["radiation_model"] == model
        assert ("qr_walls" in (case / "system/controlDict").read_text()) is enabled


@pytest.mark.parametrize("model", ["none", "missing", True, "bogus"])
def test_mixed_or_unknown_radiation_withholds_uncertainty(model):
    r, out = load("reduce"), _windowed()
    for g in out["grids"].values():
        g["setup"]["radiation_model"] = "viewFactor"
    if model == "missing":
        for g in out["grids"].values():
            del g["setup"]["radiation_model"]
    else:
        out["grids"]["coarse"]["setup"]["radiation_model"] = model
    assert r.checks(out)["numerical_uncertainty_within_limit"] is None


def test_no_radiation_reduction_and_regate(tmp_path):
    r, runs = _grid_runs(tmp_path, (12, 12, 12), radiation=False)
    _cut(runs / "fine")
    dest = _minimal_out(tmp_path)
    r.main(runs, dest)
    before = (dest / "results.md").read_text()
    assert "| Bar heat radiated (share) | disabled | disabled | disabled |" in before
    assert "| Radiation closure (W) | disabled | disabled | disabled |" in before
    out = json.loads((dest / "results.json").read_text())
    assert all(g["radiation"] is None for g in out["grids"].values())
    assert out["checks_on_fine_grid"]["numerical_uncertainty_within_limit"] is True
    r.regate(dest)
    assert (dest / "results.md").read_text() == before


def test_grid_caption_uses_generated_power(tmp_path):
    r, out = load("reduce"), _windowed()
    mc = load("make_case")
    mc.CFG["busbars"]["current_a"] = np.int32(1600)
    # Three bars, R = rho_20 * (1 + alpha * 50 K) * L / area, case.yaml.
    watts = 3 * 1600**2 * 1.7241e-8 * (1 + .00393 * 50) * .90 / (.010 * .060)
    for grid, g in out["grids"].items():
        g["setup"] = mc.write(tmp_path / grid, grid, 2.61, 3.81, 3000, 4)
        assert g["setup"]["power"]["total_w"] == pytest.approx(watts)
        r.refresh(g)
    path = tmp_path / "results.md"
    r.write_md(out, path)
    assert f"Table 1. Grid study at {watts:.2f} W." in path.read_text()
    assert f"| base | {watts:.2f} |" in path.read_text()


@pytest.mark.parametrize("blocked", ["regate", "results.md", "profiles.png", "first publication"])
def test_failed_replacement_restores_entire_set(tmp_path, monkeypatch, blocked):
    r, runs = _grid_runs(tmp_path, (12, 12, 12))
    dest = tmp_path / "out"
    dest.mkdir()
    if blocked == "regate":
        out = _windowed()
        for g in out["grids"].values():
            g["air_rise_K"]["0.5"].update(mean=12, half_range=0)
        path = dest / "results.json"
        path.write_text(json.dumps(out))
        r.regate(dest)
        out = json.loads(path.read_text())
        assert out["checks_on_fine_grid"]["numerical_uncertainty_within_limit"] is True
        out["grids"]["fine"]["air_rise_K"]["0.5"]["half_range"] = 1
        path.write_text(json.dumps(out))
        assert r.checks(out)["numerical_uncertainty_mid_height_pct"] == pytest.approx(100 / 12)
    elif blocked != "first publication":
        (dest / "results.json").write_text("{}")
        (dest / "results.md").write_text("previous report")
        (dest / "profiles.png").write_bytes(b"previous figure")
    before = {p.name: p.read_bytes() for p in dest.iterdir()}
    locked = {"regate": "results.md", "first publication": "profiles.png"}.get(blocked, blocked)
    replace = Path.replace

    def fail_if_locked(src, target):
        if target == dest / locked:
            raise PermissionError(locked)
        return replace(src, target)

    monkeypatch.setattr(r, "figure", lambda res, runs, path: path.write_bytes(b"new figure"))
    monkeypatch.setattr(Path, "replace", fail_if_locked)
    with pytest.raises(PermissionError, match=locked):
        if blocked == "regate":
            r.regate(dest)
        else:
            r.main(runs, dest)
    assert {p.name: p.read_bytes() for p in dest.iterdir()} == before


def test_reject_missing_monitor_column(tmp_path):
    r = load("reduce")
    case = fake_run(tmp_path)
    _dat(case / "postProcessing/air/Tz0500/0/surfaceFieldValue.dat", [str(t) for t in r.window_times(3000)])
    with pytest.raises(r.IncompleteRun, match="Tz0500"):
        r.reduce_case(case, 3000)


def test_numeric_domains_reject_nonphysical_types(tmp_path):
    import datetime

    mc, r = load("make_case"), load("reduce")
    bad_values = [True, np.bool_(True), np.ma.masked, np.ma.array(4, mask=True), np.nan, None,
                  np.timedelta64(4, "D"), np.datetime64("2026-01-01"), datetime.timedelta(days=1),
                  datetime.datetime(2026, 1, 1), 1+2j, "invalid"]
    for bad in bad_values:
        for index in range(4):
            args = [2.61, 3.81, 3000, 4]
            args[index] = bad
            with pytest.raises((TypeError, ValueError)):
                mc.write(tmp_path / "invalid", "fine", *args)
            assert not (tmp_path / "invalid").exists()
        with pytest.raises((ValueError, TypeError)):
            r.iec(bad)
        assert r._whole(bad) is None
        assert not r._finite(bad)
        with pytest.raises(r.IncompleteRun):
            r.stats([1, bad])


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(4, "D"),
                                 np.datetime64("2026-01-01"), 1+2j, "invalid"])
def test_report_refuses_invalid_monitor_readings(tmp_path, bad):
    r, out = load("reduce"), _windowed()
    out["grids"]["fine"]["air_rise_K"]["0.5"]["mean"] = bad
    with pytest.raises((TypeError, ValueError), match="mean"):
        r.write_md(out, tmp_path / "results.md")
    assert not (tmp_path / "results.md").exists()


def test_report_distinguishes_missing_flux_and_lists_mixed_power(tmp_path):
    r, out = load("reduce"), _windowed()
    out["grids"]["coarse"]["radiation"] = None
    out["grids"]["fine"]["setup"]["power"]["total_w"] = np.int32(200)
    path = tmp_path / "results.md"
    r.write_md(out, path)
    assert "| Bar heat radiated (share) | not recorded |" in path.read_text()
    assert "Table 1. Grid study at 145.05, 145.05 and 200.00 W (coarse to fine)." in path.read_text()


# --------------------------------------------------------------------------- PR 9670, fourth fix round
def test_sensitivity_label_claims_no_fixed_power_multiplier(tmp_path):
    """Point 3: a 1,000 A base with a 1,600 A run has 237.644427 / 92.829854 = 2.56, not the printed 1.638.
    Table 4 keeps each run's recorded power and no multiplier; a stale stored label is not reprinted."""
    r, out = load("reduce"), _windowed()
    out["sensitivity_coarse"]["i1600"]["label"] = "1600 A (power x 1.638)"
    out["grids"]["coarse"]["setup"]["power"]["total_w"] = 92.82985425
    path = tmp_path / "results.md"
    r.write_md(out, path)
    text = path.read_text()
    assert "power x" not in text and "1.638" not in text
    assert "| 1600 A | 237.64 |" in text and "| base | 92.83 |" in text
    (tmp_path / "results.json").write_text(json.dumps(out), encoding="utf-8")
    r.regate(str(tmp_path))
    assert json.loads((tmp_path / "results.json").read_text())["sensitivity_coarse"]["i1600"]["label"] == "1600 A"


def _yplus(run: Path, rows_by_start: dict) -> None:
    for f in (run / "postProcessing/air/yPlus").glob("*/yPlus.dat"):
        f.unlink()
    for start, rows in rows_by_start.items():
        _dat(run / f"postProcessing/air/yPlus/{start}/yPlus.dat", rows)


@pytest.mark.parametrize("rows", [{"0": ["800 air_to_bars 1 9 8"]},                  # the review's repro
                                  {"0": ["3000 air_to_bars nan 9 8"]},
                                  {"0": ["3000.5 air_to_bars 1 9 8"]},
                                  {"0": []}])
def test_obsolete_or_missing_bar_yplus_is_not_recorded(tmp_path, rows):
    """Point 4: only a finite y+ row at the final iteration 3000 is used; an iteration-800 row (mean 8, max 9) is
    an older flow. The report prints 'not recorded' instead of publishing 8.0 / 9.0 or raising KeyError."""
    r, runs = _grid_runs(tmp_path, (12, 12, 12))
    _yplus(runs / "fine", rows)
    res = {g: r.reduce_case(runs / g, 3000) for g in r.GRIDS}
    assert res["fine"]["y_plus"] == {}
    assert res["coarse"]["y_plus"]["air_to_bars"] == {"min": 0.1, "max": 1.0, "mean": 0.5}
    out = {"grids": res, "grid_study": r.grid_study(res), "sensitivity_coarse": {}, "window_iterations": 500}
    out["checks_on_fine_grid"] = r.checks(out)
    path = tmp_path / "results.md"
    r.write_md(out, path)
    assert "| y+ mean / max, bars | 0.5 / 1.0 | 0.5 / 1.0 | not recorded |" in path.read_text()


@pytest.mark.parametrize("rows, want", [({"0": ["2800 air_to_bars 1 9 8"]}, {}),
                                        ({"0": ["2800 air_to_bars 1 9 8"], "2800": ["3000 air_to_bars 2 5 4"]},
                                         {"air_to_bars": {"min": 2.0, "max": 5.0, "mean": 4.0}})])
def test_restarted_run_uses_only_the_final_yplus(tmp_path, rows, want):
    """A run restarted at 2800 with every history complete: the 2800 y+ row of the older run is not the final one."""
    r, runs = _restart_all_but(tmp_path, ())
    _yplus(runs / "fine", rows)
    fine = r.reduce_case(runs / "fine", 3000)
    assert fine["y_plus"] == want and fine["window"]["samples"] == 50


@pytest.mark.parametrize("bad", [True, np.nan, None, "8", np.timedelta64(4, "D")])
def test_report_refuses_invalid_stored_yplus(tmp_path, bad):
    r, out = load("reduce"), _windowed()
    out["grids"]["fine"]["y_plus"]["air_to_bars"]["mean"] = bad
    with pytest.raises((TypeError, ValueError), match="y"):
        r.write_md(out, tmp_path / "results.md")


@pytest.mark.parametrize("folder", ["800", "2999.5", "nan", "latest"])
def test_figure_needs_the_final_cut(tmp_path, folder):
    """Point 4: a cut from iteration 800 (or any time but 3000) is not the final panel; nothing is published."""
    r, runs = _grid_runs(tmp_path, (12, 12, 12))
    _cut(runs / "fine")
    (runs / "fine/postProcessing/air/cut/3000").rename(runs / f"fine/postProcessing/air/cut/{folder}")
    outdir = _minimal_out(tmp_path)
    with pytest.raises(r.MissingInput, match="cut/3000/T_mid.raw"):
        r.main(str(runs), str(outdir))
    assert sorted(q.name for q in outdir.iterdir()) == ["results.json"]


def test_figure_draws_the_iec_characteristic_only_from_mid_height(tmp_path, monkeypatch):
    """Point 1: IEC TR 60890:2022 5.3.5.2 gives a straight line through dt_0.5 and dt_1.0; below 0.5 h it flattens
    towards zero and gives no value, so no line from the origin (the old 14.414434 / 2 = 7.21 K at 0.25 h) is drawn."""
    pytest.importorskip("matplotlib")
    import matplotlib.pyplot as plt
    r, runs = _grid_runs(tmp_path, (12, 12, 12))
    _cut(runs / "fine")
    res = {g: r.reduce_case(runs / g, 3000) for g in r.GRIDS}
    figs = []
    monkeypatch.setattr(plt, "close", figs.append)
    r.figure(res, runs, tmp_path / "p.png")
    black = [ln for ln in figs[0].axes[0].get_lines() if ln.get_color() in ("k", "black", (0.0, 0.0, 0.0, 1.0))]
    assert [list(ln.get_ydata()) for ln in black] == [[0.5, 1.0]]
    assert min(y for ln in figs[0].axes[0].get_lines() for y in ln.get_ydata()) > 0


# --------------------------------------------------------------------------- PR 9670, fifth fix round
@pytest.mark.parametrize("new_rows", [[], ["3000 air_to_bars 2 5 nan"], ["3000 air_to_bars 2 5 x"]])
def test_restart_never_publishes_the_superseded_yplus(tmp_path, new_rows):
    """Point 1: restart at 2800, the older segment has a 3000 row (mean 8, max 9). The restart's final row is
    missing or invalid, so the superseded 8.0 / 9.0 is not published: the patch is not recorded."""
    r, runs = _restart_all_but(tmp_path, ())
    _yplus(runs / "fine", {"0": ["3000 air_to_bars 1 9 8"], **({"2800": new_rows} if new_rows else {})})
    fine = r.reduce_case(runs / "fine", 3000)
    assert fine["y_plus"] == {} and fine["window"]["samples"] == 50


def test_restart_yplus_uses_the_active_final_row(tmp_path):
    r, runs = _restart_all_but(tmp_path, ())
    _yplus(runs / "fine", {"0": ["3000 air_to_bars 1 9 8"], "2800": ["3000 air_to_bars 2 5 4"]})
    assert r.reduce_case(runs / "fine", 3000)["y_plus"] == {"air_to_bars": {"min": 2.0, "max": 5.0, "mean": 4.0}}


def _sensitivity_setup(tmp_path, **override):
    """A setup as make_case.write records it, with case.yaml's current and emissivity unless overridden."""
    mc = load("make_case")
    for k, v in override.items():
        (mc.CFG["busbars"] if k == "current_a" else mc.CFG["radiation"])[k] = v
    return mc.write(tmp_path / "case", "coarse", 2.61, 3.81, 1500, 4)


def test_sensitivity_setup_at_the_default_inputs_is_refused(tmp_path):
    """Point 2: folders i1600 and eps_bars_0p1 generated at the defaults (1250 A, emissivity 0.5, 145.046647 W)
    must not be published as '1600 A' and 'bar emissivity 0.1'. At 1600 A the recorded resistance needs
    3 x 1600^2 x 3.094328475e-05 = 237.644427 W."""
    r, out = load("reduce"), _windowed()
    default = _sensitivity_setup(tmp_path / "d")
    assert default["power"]["total_w"] == pytest.approx(145.046647, abs=1e-6)
    assert r.recorded_current(default) == pytest.approx(1250.0, rel=1e-12)
    for key in ("i1600", "eps_bars_0p1"):
        bad = json.loads(json.dumps(out))
        bad["sensitivity_coarse"][key]["setup"] = default
        with pytest.raises(r.SetupMismatch, match=key):
            r.write_md(bad, tmp_path / "results.md")
        (tmp_path / "results.json").write_text(json.dumps(bad), encoding="utf-8")
        with pytest.raises(r.SetupMismatch):
            r.regate(str(tmp_path))
        assert json.loads((tmp_path / "results.json").read_text()) == bad      # nothing published
    right = _generated(tmp_path / "i", h=(2.96, 4.20), current_a=1600)
    assert right["power"]["total_w"] == pytest.approx(237.644427, abs=1e-6)
    out["sensitivity_coarse"]["i1600"]["setup"] = right
    r.write_md(out, tmp_path / "results.md")
    assert "| 1600 A | 237.64 |" in (tmp_path / "results.md").read_text()


@pytest.mark.parametrize("bad", [True, np.nan, None, "0.1", np.timedelta64(1, "D"), 1 + 0j, np.int32(2)])
def test_sensitivity_check_refuses_invalid_recorded_inputs(bad):
    r, out = load("reduce"), _windowed()
    out["sensitivity_coarse"]["eps_bars_0p1"]["setup"]["emissivity_bars"] = bad
    with pytest.raises(r.SetupMismatch):
        r.check_sensitivity("eps_bars_0p1", out["sensitivity_coarse"]["eps_bars_0p1"])
    out["sensitivity_coarse"]["i1600"]["setup"]["power"]["per_bar_w"] = bad
    with pytest.raises(r.SetupMismatch):
        r.check_sensitivity("i1600", out["sensitivity_coarse"]["i1600"])
    del out["sensitivity_coarse"]["i1600"]["setup"]["power"]
    with pytest.raises(r.SetupMismatch):
        r.check_sensitivity("i1600", out["sensitivity_coarse"]["i1600"])
    with pytest.raises(r.SetupMismatch, match="names no inputs"):
        r.check_sensitivity("other", out["sensitivity_coarse"]["eps_bars_0p9"])


def test_published_sensitivity_setups_match_their_labels():
    r, out = load("reduce"), _stored()
    for key, rec in out["sensitivity_coarse"].items():
        r.check_sensitivity(key, rec)
    assert r.recorded_current(out["sensitivity_coarse"]["i1600"]["setup"]) == pytest.approx(1600.0, rel=1e-12)


def _generated(tmp_path, grid="coarse", radiation=True, h=(2.61, 3.81), **override):
    """A setup as the generator records it for the given grid and radiation switch."""
    mc = load("make_case")
    mc.RADIATION["on"] = radiation
    for k, v in override.items():
        (mc.CFG["busbars"] if k == "current_a" else mc.CFG["radiation"])[k] = v
    return mc.write(tmp_path / "case", grid, h[0], h[1], 1500, 4)


def test_sensitivity_on_another_grid_or_without_radiation_is_refused(tmp_path):
    """r5 point 1, the review's repros: eps_bars_0p1 generated with --grid fine (402 948 cells) and eps_bars_0p9
    with --no-radiation passed the check and were published as coarse-grid emissivity sensitivities."""
    r, out = load("reduce"), _windowed()
    fine = _generated(tmp_path / "f", grid="fine", emissivity_bars=0.1)
    assert sum(fine["cells"].values()) == 402948
    off = _generated(tmp_path / "n", radiation=False, emissivity_bars=0.9)
    assert off["radiation_model"] == "none"
    for key, setup, named in (("eps_bars_0p1", fine, "grid 'fine'"), ("eps_bars_0p9", off, "radiation_model 'none'")):
        bad = json.loads(json.dumps(out))
        bad["sensitivity_coarse"][key]["setup"] = setup
        with pytest.raises(r.SetupMismatch, match=named):
            r.check_sensitivity(key, bad["sensitivity_coarse"][key])
        (tmp_path / "results.json").write_text(json.dumps(bad), encoding="utf-8")
        with pytest.raises(r.SetupMismatch):
            r.regate(str(tmp_path))
        assert json.loads((tmp_path / "results.json").read_text()) == bad      # nothing published
    with pytest.raises(r.SetupMismatch, match="cells"):
        r.check_sensitivity("eps_bars_0p1", {"setup": fine})


@pytest.mark.parametrize("field, value", [("emissivity_enclosure", 0.5), ("ambient_k", 300.0), ("h_out_wall", 3.0),
                                          ("h_out_roof", 4.0), ("iterations", 3000), ("grid", "medium"),
                                          ("grid", None), ("radiation_model", True), ("cells", {"air": 98400}),
                                          ("cells", {"air": True, "bars": 2376}), ("cells", [98400, 2376]),
                                          ("emissivity_enclosure", 0.0), ("emissivity_bars", 0.0)])
def test_sensitivity_fixed_inputs_must_be_case_yaml(tmp_path, field, value):
    r = load("reduce")
    setup = _generated(tmp_path, emissivity_bars=0.9)
    r.check_sensitivity("eps_bars_0p9", {"setup": setup})
    setup[field] = value
    with pytest.raises(r.SetupMismatch):
        r.check_sensitivity("eps_bars_0p9", {"setup": setup})


def test_sensitivity_i1600_keeps_its_documented_exterior_coefficients(tmp_path):
    """The 1 600 A run uses 2.96 and 4.20 W/m2/K (README command); at 2.61 / 3.81 it is not that run."""
    r = load("reduce")
    right = _generated(tmp_path / "a", h=(2.96, 4.20), current_a=1600)
    r.check_sensitivity("i1600", {"setup": right})
    wrong = _generated(tmp_path / "b", current_a=1600)
    with pytest.raises(r.SetupMismatch, match="h_out_wall 2.61, label needs 2.96"):
        r.check_sensitivity("i1600", {"setup": wrong})
    with pytest.raises(r.SetupMismatch, match="h_out_wall 2.96, label needs 2.61"):
        r.check_sensitivity("eps_bars_0p9", {"setup": _generated(tmp_path / "c", h=(2.96, 4.20), emissivity_bars=0.9)})


def test_sensitivity_accepts_numpy_integer_counts(tmp_path):
    r = load("reduce")
    setup = _generated(tmp_path, emissivity_bars=0.1)
    setup["cells"] = {k: np.int32(v) for k, v in setup["cells"].items()}
    setup["iterations"] = np.int64(1500)
    r.check_sensitivity("eps_bars_0p1", {"setup": setup})


@pytest.mark.parametrize("key", ["emissivity_bars", "emissivity_enclosure"])
def test_zero_emissivity_needs_radiation_off(tmp_path, key):
    """r5 point 2: --eps-bars 0 wrote viewFactor with emissivity 0.0, which the v2606 solver divides by."""
    mc = load("make_case")
    mc.CFG["radiation"][key] = 0
    with pytest.raises(ValueError, match=key):
        mc.write(tmp_path / "on", "coarse", 2.61, 3.81, 1500, 4)
    assert not (tmp_path / "on" / "case_setup.json").exists()
    mc.RADIATION["on"] = False
    assert mc.write(tmp_path / "off", "coarse", 2.61, 3.81, 1500, 4)[key] == 0.0
    mc.RADIATION["on"] = True
    mc.CFG["radiation"][key] = np.int32(1)
    assert mc.write(tmp_path / "one", "coarse", 2.61, 3.81, 1500, 4)[key] == 1.0


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.nan, None, "0.5", np.timedelta64(1, "D"), 0.5 + 0j,
                                 np.datetime64("2026-01-01"), -0.1, 1.1, np.ma.masked])
def test_generator_refuses_invalid_emissivity(tmp_path, bad):
    mc = load("make_case")
    mc.CFG["radiation"]["emissivity_bars"] = bad
    with pytest.raises((TypeError, ValueError)):
        mc.write(tmp_path / "case", "coarse", 2.61, 3.81, 1500, 4)


def _suggest_case(tmp_path, wall_final):
    """Finished 3000-step fine run restarted at 2800; the older wall reads 313.685091 K at 2800, the restarted roof
    320.15 K at 3000, and the restarted wall reads ``wall_final`` at 3000 (None: no row)."""
    r, runs = _restart_all_but(tmp_path, ())
    pp = runs / "fine/postProcessing/air"
    _dat(pp / "T_walls/0/surfaceFieldValue.dat", [f"{t} {T_WALL_MEAN}" for t in range(10, 3001, 10)])
    _dat(pp / "T_roof/2800/surfaceFieldValue.dat", [f"{t} 320.15" for t in range(2810, 3001, 10)])
    rows = [f"{t} 317.15" for t in range(2810, 3000, 10)] + ([] if wall_final is None else [f"3000 {wall_final}"])
    _dat(pp / "T_walls/2800/surfaceFieldValue.dat", rows)
    return load("make_case"), runs / "fine"


@pytest.mark.parametrize("wall_final", [None, "nan", "-1", "inf"])
def test_suggest_h_refuses_readings_of_different_or_invalid_iterations(tmp_path, wall_final):
    """Point 3: the wall's last valid row is 2990 while the roof's is 3000 (or the final wall reading is NaN): the
    stale h_wall = 2.606027 (13.4 % below 3.008637) and NaN coefficients are not recommended."""
    mc, fine = _suggest_case(tmp_path, wall_final)
    with pytest.raises(ValueError):
        mc.suggest_h(fine)


def test_suggest_h_at_the_final_iteration(tmp_path):
    mc, fine = _suggest_case(tmp_path, "317.15")
    got = mc.suggest_h(fine)
    assert got["h_wall"] == pytest.approx(3.008637, abs=1e-6) and got["h_roof"] == pytest.approx(4.141903, abs=1e-6)
    assert mc.h_vertical(T_WALL_MEAN) == pytest.approx(2.606027, abs=1e-6)          # the stale value refused above
    m = json.loads((fine / "manifest.json").read_text())
    for bad in ({"finished": False}, {"steps": 2990}, {"steps": True}):
        (fine / "manifest.json").write_text(json.dumps({**m, **bad}))
        with pytest.raises(ValueError):
            mc.suggest_h(fine)


# --------------------------------------------------------------------------- PR 9670, final round
@pytest.mark.parametrize("source", ["reduce", "suggest"])
def test_cooling_uses_the_recorded_ambient(tmp_path, source):
    """At 40 °C, case.yaml air properties give wall and roof Ra of 405408470 and 2022086.

    With Nu = 93.030781 and 20.363089 (README ref. 10), h = Nu k/L for L = 1 and 0.15 m.
    """
    r, case = load("reduce"), fake_run(tmp_path)
    setup = case / "case_setup.json"
    setup.write_text(json.dumps({**json.loads(setup.read_text()), "ambient_k": 313.15}))
    for name, temp in (("T_walls", 318.685091), ("T_roof", 321.437451)):
        _dat(case / f"postProcessing/air/{name}/0/surfaceFieldValue.dat",
             [f"{t} {temp}" for t in r.window_times(3000)])
    if source == "reduce":
        outside = r.reduce_case(case, np.int32(3000))["outside"]
        assert outside["wall_rise_K"] == pytest.approx(5.535091)
        assert outside["roof_rise_K"] == pytest.approx(8.287451)
        coefficients = outside["h_wall_suggested"], outside["h_roof_suggested"]
    else:
        got = r.mc.suggest_h(case)
        coefficients = got["h_wall"], got["h_roof"]
    assert coefficients == pytest.approx((2.568271, 3.747715), abs=1e-6)


def test_cooling_scalar_domains():
    import datetime

    mc = load("make_case")
    for bad in (True, np.bool_(True), np.ma.masked, np.ma.array(313, mask=True), None, np.nan, np.inf,
                np.timedelta64(313, "D"), np.datetime64("2026-01-01"), datetime.timedelta(days=1),
                datetime.datetime(2026, 1, 1), 313 + 0j, "invalid", "313", np.array([313]), 0, -1):
        with pytest.raises((TypeError, ValueError)):
            mc.h_vertical(bad)
        with pytest.raises((TypeError, ValueError)):
            mc.h_vertical(318, height=bad)
        for correlation in (mc.h_vertical, mc.h_roof):
            with pytest.raises((TypeError, ValueError), match="ambient_k"):
                correlation(318, ambient_k=bad)
    assert mc.h_vertical(np.int32(318), np.int32(1), ambient_k=np.int32(313)) == pytest.approx(2.49296254)
    assert mc.h_roof(np.int32(321), ambient_k=np.int32(313)) == pytest.approx(3.71736699)


def test_suggest_h_requires_recorded_ambient_and_surface_columns(tmp_path):
    mc, case = load("make_case"), fake_run(tmp_path)
    setup = case / "case_setup.json"
    for record in [{}, *({"ambient_k": v} for v in (None, True, "invalid", np.nan, 0, -1))]:
        setup.write_text(json.dumps(record))
        with pytest.raises((ValueError, TypeError), match="ambient_k"):
            mc.suggest_h(case)
    setup.write_text(json.dumps({"ambient_k": TA}))
    for rows in ([], [str(t) for t in range(10, 3001, 10)]):
        _dat(case / "postProcessing/air/T_roof/0/surfaceFieldValue.dat", rows)
        with pytest.raises(ValueError, match="T_roof"):
            mc.suggest_h(case)


def test_figure_subtracts_the_fine_run_ambient(tmp_path, monkeypatch):
    pytest.importorskip("matplotlib")
    from matplotlib.axes import Axes

    r, res = load("reduce"), _stored()["grids"]
    res["fine"]["setup"]["ambient_k"] = 313.15
    _dat(tmp_path / "fine/postProcessing/air/cut/3000/T_mid.raw",
         ["0 0.3 0 313.15", "0.6 0.3 0 318.15", "0 0.3 1 323.15"])
    plot = Axes.tricontourf
    rises = []

    def capture(ax, x, z, rise, **kwargs):
        rises.extend(rise)
        return plot(ax, x, z, rise, **kwargs)

    monkeypatch.setattr(Axes, "tricontourf", capture)
    r.figure(res, tmp_path, tmp_path / "profiles.png")
    assert rises == pytest.approx([0, 5, 10])


def test_figure_rejects_invalid_inputs_before_plotting(tmp_path):
    r, res = load("reduce"), _stored()["grids"]
    _cut(tmp_path / "fine")
    path = tmp_path / "profiles.png"
    for bad in (True, np.bool_(True), np.ma.masked, None, np.nan, np.timedelta64(1, "D"),
                np.datetime64("2026-01-01"), 1j, "invalid"):
        res["fine"]["setup"]["ambient_k"] = bad
        with pytest.raises((ValueError, TypeError), match="ambient_k"):
            r.figure(res, tmp_path, path)
        res["fine"]["setup"]["ambient_k"] = TA
        res["fine"]["air_rise_K"]["0.5"]["mean"] = bad
        with pytest.raises(ValueError, match="air rise"):
            r.figure(res, tmp_path, path)
        res["fine"]["air_rise_K"]["0.5"]["mean"] = np.int32(10)
    for temp in ("", "nan", "0", "-1", "invalid"):
        _dat(tmp_path / "fine/postProcessing/air/cut/3000/T_mid.raw",
             [f"{x} 0.3 {z} {temp}" for x, z in ((0, 0), (0, 1), (0.6, 0))])
        with pytest.raises(ValueError):
            r.figure(res, tmp_path, path)
    assert not path.exists()


@pytest.mark.parametrize("sw01", [False, True], ids=["unrelated", "finished-two-rank"])
def test_more_is_refused_without_changing_the_case(tmp_path, monkeypatch, sw01):
    mc = load("make_case")
    case = tmp_path / "case"
    if sw01:
        setup = mc.write(case, "fine", 2.61, 3.81, 800, 2)
        (case / "processor1/800").mkdir(parents=True)
        manifest = dict(steps=800, finished=True, ranks=2, cells_total=sum(setup["cells"].values()),
                        wall_s={"solver": 1.0})
        (case / "manifest.json").write_text(json.dumps(manifest))
    else:
        (case / "system").mkdir(parents=True)
        (case / "system/controlDict").write_text("application simpleFoam;\nendTime 2400;\nwriteInterval 100;\n")
    (case / "processor0/800").mkdir(parents=True)
    for name in ("log.solver", "log.solver.2"):
        (case / name).write_text(f"keep {name}\n")
    before = {p: p.read_bytes() for p in case.rglob("*") if p.is_file()}
    calls = []

    def failed_launch(cmd, directory, log, check=True):
        calls.append(cmd)
        (directory / log).write_text("FOAM FATAL\n")

    monkeypatch.setattr(mc.of, "foam", failed_launch)
    monkeypatch.setattr(sys, "argv", ["make_case.py", str(case), "--more", "900"])
    with pytest.raises(SystemExit) as error:
        mc.main()
    assert error.value.code == 2
    assert not calls
    assert {p: p.read_bytes() for p in case.rglob("*") if p.is_file()} == before


def test_fresh_run_refuses_invalid_counts_before_launch(tmp_path, monkeypatch):
    mc = load("make_case")
    monkeypatch.setattr(mc.of, "foam", lambda *args, **kwargs: pytest.fail("unexpected launch"))
    for ranks in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(2, "D"),
                  np.datetime64("2026-01-01"), 2j, "invalid", 0, 1, 2.5):
        with pytest.raises((TypeError, ValueError), match="ranks"):
            mc.execute(tmp_path, ranks, None)
    monkeypatch.setattr(sys, "argv", ["make_case.py", str(tmp_path), "--grid", "fine", "--end", "0"])
    with pytest.raises(ValueError, match="end"):
        mc.main()
    assert not list(tmp_path.iterdir())


def test_configured_ambient_is_validated_before_conversion(monkeypatch):
    mc = load("make_case")
    for value in (True, None, "invalid", np.nan, -273.15):
        monkeypatch.setattr(mc.yaml, "safe_load", lambda text: dict(mc.CFG, ambient_c=value))
        with pytest.raises((TypeError, ValueError), match="ambient"):
            load("make_case")
