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
             wall_flux_w: float = 146.754034, roof_flux_w: float = 0.0) -> Path:
    """A run folder with constant monitor histories every 10 iterations up to ``last_time``."""
    mc = load("make_case")
    case = tmp / "fine"
    last = end if last_time is None else last_time
    times = range(10, last + 1, 10)
    setup = {"ambient_k": TA, "power": {"total_w": POWER}, "h_out_wall": 2.61, "h_out_roof": 3.81, "iterations": 800}
    case.mkdir(parents=True)
    (case / "case_setup.json").write_text(json.dumps(setup), encoding="utf-8")
    (case / "manifest.json").write_text(json.dumps({"steps": steps, "finished": finished, "cells_total": 1000}),
                                        encoding="utf-8")
    pp = case / "postProcessing"
    const = {**{n: TA + 10.0 for n in ("Tz0250", "Tz0500", "Tz0750", "Tz0900", "Tz0975", "airMean")},
             "bars_volAverage": TA + 50.0, "bars_max": TA + 52.0, "T_walls": T_WALL_MEAN, "T_roof": T_ROOF_MEAN}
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
    assert checks["numerical_uncertainty_mid_height_pct"] == pytest.approx(1.574, abs=0.001)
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
    r = load("reduce")
    stored = _stored()
    for k in r.GRIDS:
        stored["grids"][k]["window"] = {"first": 2510, "last": 3000, "samples": 50}
    stored["grid_study"]["items"]["air rise at 0.5 h (K)"]["U_numerical_fine_pct"] = float("nan")
    stored["grids"]["fine"]["against_iec_pct"]["dt_0p5_K"] = float("nan")
    c = r.checks(stored)
    assert c["numerical_uncertainty_within_limit"] is None
    assert c["mid_height_rise_within_limit"] is None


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
