"""HT-05 cold plate: the case is written from its YAML; the stored four-grid record agrees with it.

No solver runs here.
"""
from __future__ import annotations

import importlib
import json
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
ht05 = importlib.import_module("ht05_cold_plate")
CFG = ht05.load()
MESHED = {"coarse": 240180, "medium": 809490, "fine": 2644065,  # cells counted by checkMesh, all regions
          "extra_fine": 8053500}


@pytest.mark.parametrize("grid", list(CFG["grids"]))
def test_cell_count_matches_checkmesh(grid):
    assert ht05.expected_cells(CFG, grid) == MESHED[grid]


def test_half_plate_geometry():
    strips = ht05.strips(CFG, CFG["grids"]["coarse"])
    assert strips[0][0] == 0 and strips[-1][1] == pytest.approx(20.0)
    # a channel cut by the die edge is two strips; count channels, not strips
    assert sum(s[2] == "channel" and p[2] != "channel" for p, s in zip(strips, strips[1:])) == 20
    assert all(a[1] == pytest.approx(b[0]) for a, b in zip(strips, strips[1:]))


@pytest.mark.parametrize("grid", list(CFG["grids"]))
def test_die_edge_lies_on_a_grid_line(grid):
    """The half die is 15.500 mm wide on every grid (the fine grid once cut a cell in half: 15.533 mm)."""
    edge = CFG["geometry_mm"]["die"][1] / 2
    lines = {round(y, 9) for s in ht05.strips(CFG, CFG["grids"][grid]) for y in s[:2]}
    assert round(edge, 9) in lines


def test_friction_against_textbook_values():
    out = ht05.friction(CFG)
    assert out["f_re"] == pytest.approx(19.07, abs=0.01)  # Shah and London, aspect ratio 0.2
    assert out["reynolds"] == pytest.approx(460.6, abs=0.5)
    assert out["dp_with_entrance_pa"] == pytest.approx(556.2, abs=0.5)


def test_heat_enters_the_die_only(tmp_path):
    ht05.build(tmp_path, CFG, "coarse")
    assert "Q constant 350.0;" in (tmp_path / "0.orig/die/T").read_text()
    for region in ("tim", "copper", "water"):
        assert "Q constant" not in (tmp_path / "0.orig" / region / "T").read_text()


cf = importlib.import_module("ht05_closed_form")


def test_closed_form_matches_shah_and_london():
    """The series and the converged FV stencil reproduce the textbook duct values (aspect ratio 0.2)."""
    assert cf.series_f_re(0.2) == pytest.approx(19.07, abs=0.01)
    assert cf.fv_nu_h1(0.6, 3.0, 20, 100) == pytest.approx(cf.nu_h1_polynomial(0.2), rel=4e-3)
    assert cf.fv_ratio(0.6, 3.0, 20, 100) == pytest.approx(1.0, abs=6e-3)


def test_coarse_grid_deficit_is_the_stencil():
    """Four cells across the channel: friction 12.9 % low and Nusselt number 6.5 % high, developed flow."""
    n = CFG["grids"]["coarse"]
    assert 100 * (1 / cf.fv_ratio(0.6, 3.0, n["channel"], n["height"]) - 1) == pytest.approx(-12.92, abs=0.01)
    nu = cf.fv_nu_h1(0.6, 3.0, n["channel"], n["height"])
    assert 100 * (nu / cf.nu_h1_polynomial(0.2) - 1) == pytest.approx(6.48, abs=0.01)


def test_stored_record_matches_meshes_and_verdict():
    """results.json holds the four grids meshed here, and its verdict follows its own numbers."""
    rec = json.loads((ht05.DOC / "results.json").read_text(encoding="utf-8"))
    assert {g: r["manifest"]["cells"] for g, r in rec["grids"].items()} == {g: MESHED[g] for g in rec["grids"]}
    unc = rec["grid_study"]["r_junction_to_inlet"]["uncertainty_pct"]
    fine = rec["grids"][ht05.study_grids(rec["grids"])[-1]]
    assert rec["checks_on_fine_grid"] == {
        "grid_uncertainty_resistance": unc <= CFG["pass"]["grid_uncertainty_resistance_pct"],
        "pressure_drop": abs(fine["pressure_drop_error_pct"]) <= CFG["pass"]["pressure_drop_pct"],
        "heat_balance": fine["heat_balance_pct"] <= CFG["pass"]["heat_balance_pct"]}


def test_extra_fine_refines_fine_by_one_ratio():
    """Every count of the fourth grid is the fine count times 13/9, to the nearest whole cell."""
    fine, extra = CFG["grids"]["fine"], CFG["grids"]["extra_fine"]
    assert all(extra[k] == round(fine[k] * 13 / 9) for k in fine)


def test_extra_fine_closed_form():
    """13 x 39 cells: developed friction 1.44 % low and Nusselt number 0.90 % high, half the fine-grid errors."""
    n = CFG["grids"]["extra_fine"]
    assert 100 * (1 / cf.fv_ratio(0.6, 3.0, n["channel"], n["height"]) - 1) == pytest.approx(-1.444, abs=0.01)
    nu = cf.fv_nu_h1(0.6, 3.0, n["channel"], n["height"])
    assert 100 * (nu / cf.nu_h1_polynomial(0.2) - 1) == pytest.approx(0.900, abs=0.01)


def test_study_uses_the_three_finest_grids():
    runs = {g: {"manifest": {"cells": c}} for g, c in MESHED.items()}
    assert ht05.study_grids(runs) == ["medium", "fine", "extra_fine"]
    del runs["extra_fine"]
    assert ht05.study_grids(runs) == ["coarse", "medium", "fine"]


def test_write_interval_from_yaml(tmp_path):
    ht05.build(tmp_path, CFG, "extra_fine")
    text = (tmp_path / "system/controlDict").read_text()
    assert f"writeInterval {CFG['write_interval']};" in text and "purgeWrite 1;" in text


def test_stored_study_reproduces_from_the_grids():
    """The three finest grids reproduce the numerical resistance check."""
    rec = json.loads((ht05.DOC / "results.json").read_text(encoding="utf-8"))
    names = ht05.study_grids(rec["grids"])
    assert rec["study_grids"] == names == ["medium", "fine", "extra_fine"]
    cells = [rec["grids"][g]["manifest"]["cells"] for g in names]
    again = ht05.ht.gci(cells, [rec["grids"][g]["r_junction_to_inlet_k_w"] for g in names])
    stored = rec["grid_study"]["r_junction_to_inlet"]
    assert stored["status"] == again["status"] == "monotone"
    assert stored["observed_order"] == pytest.approx(again["observed_order"], rel=1e-3)  # stored to six digits
    assert stored["uncertainty_pct"] == pytest.approx(again["uncertainty_pct"], rel=1e-3)
    assert stored["uncertainty_pct"] == pytest.approx(0.502, abs=0.001)  # limit 2 %
    assert all(rec["checks_on_fine_grid"].values())


def test_original_study_has_no_registry_pass():
    """The original numerical checks cannot establish setup identity or wall settling."""
    from digitalmodel.solvers.openfoam import benchmark_registry as registry

    entry = next(e for e in registry.load_registry()["entries"] if e["id"] == "HT-05")
    rec = json.loads((ht05.DOC / "results.json").read_text())
    assert "study_status" not in rec
    assert entry["status"] == "not run"
    assert entry["last_run"] is None
    assert not entry.get("evidence")


def test_duct_numeric_domains():
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "invalid", 0, -1):
        for fn, args in ((cf.series_f_re, [0.2, 5]), (cf.nu_h1_polynomial, [0.2]),
                         (cf.exact_mean, [1, 2, 5]), (cf.fv_matrix, [1, 2, 2, 3]),
                         (cf.fv_ratio, [1, 2, 2, 3]), (cf.fv_nu_h1, [1, 2, 2, 3])):
            for i in range(len(args)):
                with pytest.raises((TypeError, ValueError)):
                    fn(*args[:i], bad, *args[i + 1:])
        with pytest.raises((TypeError, ValueError)):
            ht05.study_grids({"fine": {"manifest": {"cells": bad}}})
        for group, key in (("geometry_mm", "channel_width"), ("geometry_mm", "fin_height"),
                           ("geometry_mm", "length"), ("geometry_mm", "channels"),
                           ("water", "rho"), ("water", "mu")):
            with pytest.raises((TypeError, ValueError)):
                ht05.friction({**CFG, group: {**CFG[group], key: bad}})
        with pytest.raises((TypeError, ValueError)):
            ht05.friction({**CFG, "flow_l_min": bad})
    for fn in (cf.series_f_re, cf.nu_h1_polynomial):
        with pytest.raises(ValueError):
            fn(1.1)
    assert cf.series_f_re(1, np.int32(200)) == pytest.approx(14.22708, abs=1e-5)
    assert cf.fv_ratio(1, 1, np.int32(1), np.int32(1)) == pytest.approx(0.125 / cf.exact_mean(1, 1))


def test_split_at_validates_numeric_fields():
    part = (0, 1, "channel", np.int32(9))
    for bad in (np.nan, np.inf, True, np.bool_(False), np.ma.masked, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "bad"):
        with pytest.raises((TypeError, ValueError)):
            ht05.split_at([part], bad)
        for i in (0, 1, 3):
            with pytest.raises((TypeError, ValueError)):
                ht05.split_at([(*part[:i], bad, *part[i + 1:])], 0.5)
    assert ht05.split_at([part], 0.5) == [(0, 0.5, "channel", 5), (0.5, 1, "channel", 5)]
    assert ht05.split_at([part], 1) == [part]
    assert ht05.split_at([], 0) == []


def test_combined_pressure_reference(capsys):
    cf.main()
    computed = json.loads(capsys.readouterr().out)
    stored = json.loads((ht05.DOC / "closed_form.json").read_text())
    for name, grid in computed["grids"].items():
        expected = 100 * (grid["expected_dp_pa"] / computed["dp_with_entrance_pa"] - 1)
        assert grid["expected_error_with_entrance_pct"] == pytest.approx(expected)
        assert stored["grids"][name]["expected_error_with_entrance_pct"] == pytest.approx(expected)


def test_plot_rejects_incomplete_record(tmp_path):
    rec = json.loads((ht05.DOC / "results.json").read_text())
    for run in rec["grids"].values():
        run["resistance_parts_k_w"]["copper_base_and_fins"] = np.nan
    with pytest.raises(ValueError, match="copper_base_and_fins"):
        ht05.plot(CFG, rec, tmp_path)
    assert not (tmp_path / "grid_study.png").exists()


@pytest.fixture
def study(tmp_path, monkeypatch):
    """Exercise the reducer verdict with synthetic changes to the four summaries."""
    runs = json.loads((ht05.DOC / "results.json").read_text())["grids"]
    dest = tmp_path / "out"

    def replay():
        for name in runs:
            case = tmp_path / "ht-05" / name
            marker = case / "manifest.json"
            if not marker.exists():  # Replays reuse the same marker. reduce_case supplies the record.
                case.mkdir(parents=True, exist_ok=True)
                marker.write_text("{}")
        ht05.reduce(tmp_path, dest)
        return json.loads((dest / "results.json").read_text())

    monkeypatch.setattr(ht05, "reduce_case", lambda case, cfg: runs[case.name])
    return runs, dest, replay


@pytest.mark.parametrize("problem", ["drift", "at limit", "iterations", *ht05.REGIONS])
def test_unsettled_study_cannot_pass(study, problem):
    runs, _, replay = study
    if problem in ht05.REGIONS:
        runs["fine"]["mesh"][problem]["mesh_ok"] = False
    elif problem == "iterations":
        runs["medium"]["manifest"]["iterations"] = 3000
    else:
        runs["extra_fine"]["largest_drift_pct"] = 0.1 if problem == "at limit" else 0.2
    out = replay()
    assert not any(out["checks_on_fine_grid"].values())
    assert out["study_status"] == "not settled"


@pytest.mark.parametrize("missing", ["medium", "fine", "extra_fine", "coarse"])
def test_only_declared_triplet_can_pass(study, missing):
    runs, _, replay = study
    runs["extra_fine"]["manifest"]["iterations"] = np.int32(4000)
    runs["extra_fine"]["largest_drift_pct"] = 0.099
    runs.pop(missing)
    out = replay()
    valid = missing == "coarse"
    assert out["study_status"] == ("valid" if valid else "diagnostic")
    assert all(flag is valid for flag in out["checks_on_fine_grid"].values())


@pytest.mark.parametrize("grid", ["medium/", "absolute", "../ht-05/medium"])
def test_invalid_mesh_grid_never_refreshes_case(tmp_path, monkeypatch, grid):
    case = tmp_path / "ht-05/medium"
    case.mkdir(parents=True)
    sentinel = case / "case_setup.json"
    sentinel.write_text("completed")
    monkeypatch.setattr(ht05.ht, "foam_env", lambda: {})
    monkeypatch.setattr(ht05.ht, "fresh", lambda path: pytest.fail(f"tried to erase {path}"))
    with pytest.raises(ValueError, match="grid"):
        ht05.mesh(tmp_path, str(case) if grid == "absolute" else grid)
    assert sentinel.read_text() == "completed"


def test_cli_checks_every_grid_before_starting(tmp_path, monkeypatch):
    monkeypatch.setattr(sys, "argv", ["ht05", "mesh", "--grid", "medium", "fine/", "--root", str(tmp_path)])
    monkeypatch.setattr(ht05, "mesh", lambda *args: pytest.fail("started a partially invalid request"))
    with pytest.raises(SystemExit) as error:
        ht05.main()
    assert error.value.code == 2


def test_no_standalone_python_solve():
    """A direct Python call must not bypass the fresh mesh required by run()."""
    assert not hasattr(ht05, "solve")


@pytest.mark.parametrize("completed", [False, True], ids=["interrupted", "completed"])
def test_cli_rejects_standalone_solve_before_touching_run(tmp_path, monkeypatch, completed):
    case = tmp_path / "ht-05/extra_fine"
    iteration = CFG["iterations"] if completed else CFG["write_interval"]
    (case / str(iteration)).mkdir(parents=True)
    (case / "log.decomposePar").touch()
    log = case / f"log.{CFG['solver']}"
    log.write_text(f"Time = {iteration}\n")
    if completed:
        record = json.loads((ht05.DOC / "results.json").read_text())
        (case / "manifest.json").write_text(json.dumps(record["grids"]["extra_fine"]["manifest"]))
    before = {p.name: p.read_bytes() for p in case.iterdir() if p.is_file()}
    monkeypatch.setattr(sys, "argv", ["ht05", "solve", "--grid", "extra_fine", "--root", str(tmp_path)])
    monkeypatch.setattr(ht05.ht, "foam_env", lambda: pytest.fail("started an existing case"))
    with pytest.raises(SystemExit) as error:
        ht05.main()
    assert error.value.code == 2
    assert {p.name: p.read_bytes() for p in case.iterdir() if p.is_file()} == before


@pytest.mark.parametrize("problem", ["missing", "empty", "bad column", "negative", "NaN drift", "bad count"])
def test_invalid_reduction_preserves_reports(study, tmp_path, problem):
    runs, dest, replay = study
    dest.mkdir(parents=True)
    reports = {dest / name: (ht05.DOC / name).read_bytes() for name in ("results.json", "summary.csv", "grid_study.png")}
    for path, contents in reports.items():
        path.write_bytes(contents)
    if problem in ("missing", "empty"):
        runs.clear()
        if problem == "empty":
            (tmp_path / "ht-05").mkdir()
    elif problem == "bad column":
        for run in runs.values():
            run["resistance_parts_k_w"]["die"] = np.nan
    elif problem == "negative":
        runs["coarse"]["pressure_drop_pa"] = -1.0
    elif problem == "NaN drift":
        runs["fine"]["largest_drift_pct"] = np.nan
    else:
        runs["fine"]["manifest"]["iterations"] = True
    with pytest.raises((TypeError, ValueError)):
        replay()
    assert all(path.read_bytes() == contents for path, contents in reports.items())


def test_monitor_history_requires_complete_numeric_windows(tmp_path):
    path = tmp_path / "postProcessing/water/drag_lid/0/force.dat"
    path.parent.mkdir(parents=True)
    for value in ("NaN", "bad", ""):
        path.write_text("".join(f"{t} ({value} 1 2)\n" for t in range(3010, 4001, 10)))
        with pytest.raises(ValueError):
            ht05.monitor(tmp_path, "water", "drag_lid", 500, "force.dat")
    path.write_text("3010 (3 1 2)\n4000 (3 1 2)\n")
    with pytest.raises(ValueError, match="incomplete"):
        ht05.monitor(tmp_path, "water", "drag_lid", 500, "force.dat")
    path.write_text("".join(f"{t} (3 1 2)\n" for t in range(3010, 4001, 10)))
    result = ht05.monitor(tmp_path, "water", "drag_lid", np.int32(500), "force.dat")
    assert result["mean"] == 3 and result["last_iteration"] == 4000
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(500, "s"),
                np.datetime64("2026-01-01"), 1j, "500"):
        with pytest.raises((TypeError, ValueError)):
            ht05.monitor(tmp_path, "water", "drag_lid", bad, "force.dat")


def write_cases(root, signal=lambda name, field, t, value: value, last=lambda name, field: 4000,
                setup=lambda name: name):
    """Cases for medium, fine and extra_fine from synthetic monitors with the stored pressure and resistance values.

    ``signal`` may change a sample, ``last`` end a monitor early and ``setup`` name the grid the case records.
    """
    recorded = json.loads((ht05.DOC / "results.json").read_text())["grids"]
    for name in ("medium", "fine", "extra_fine"):
        run = recorded[name]
        case = root / "ht-05" / name
        case.mkdir(parents=True)
        (case / "manifest.json").write_text(json.dumps(run["manifest"]))
        (case / "case_setup.json").write_text(json.dumps({"grid": setup(name), "config": CFG}))
        for region in ht05.REGIONS:
            (case / f"log.checkMesh.{region}").write_text("Mesh OK.\n")
            path = case / "postProcessing" / region / f"heat_{region}/0/wallHeatFlux.dat"
            path.parent.mkdir(parents=True)
            walls = run["heat_flow_w_half"][region]
            path.write_text("# Time patch min max integral\n" + "".join(
                f"{t} {patch} 0 0 {signal(name, patch, t, watts)}\n"
                for t in range(3010, 4001, 10) for patch, watts in walls.items()))
        power = CFG["power_w"]
        water = {"pIn": 1e5 + run["pressure_drop_pa"], "pOut": 1e5, "massOut": 0.01,
                 "tOut": 303.15 + 350 / (0.01 * 4178), "drag_lid": "(1 0 0)", "drag_water_to_copper": "(1 0 0)"}
        die = {"dieBottom": 303.15 + power * run["r_junction_to_inlet_k_w"],
               "dieTop": 273.15 + run["case_mean_c"], "dieMax": 273.15 + run["junction_max_c"]}
        parts = run["resistance_parts_k_w"]
        wetted = 303.15 + power * parts["wetted_wall_to_inlet"]
        copper = {"wetted": wetted, "timTop": wetted + power * parts["copper_base_and_fins"]}
        for region, fields in (("water", water), ("die", die), ("copper", copper)):
            for field, value in fields.items():
                end = last(name, field)
                file = "force.dat" if field.startswith("drag") else "surfaceFieldValue.dat"
                path = case / "postProcessing" / region / field / "0" / file
                path.parent.mkdir(parents=True)
                path.write_text("".join(f"{t} {signal(name, field, t, value)}\n" for t in range(end - 990, end + 1, 10)))


def test_synthetic_cases_pass(tmp_path):
    """The stored values, settled and on the configured grids, pass; the tests below change one thing each."""
    write_cases(tmp_path)
    ht05.reduce(tmp_path, tmp_path / "out")
    out = json.loads((tmp_path / "out/results.json").read_text())
    assert out["study_status"] == "valid" and all(out["checks_on_fine_grid"].values())


def test_short_monitor_overrides_configured_manifest(tmp_path):
    """A nominal 4000-step manifest cannot certify a monitor ending at step 3000."""
    write_cases(tmp_path, last=lambda name, field: 3000 if name == "extra_fine" and field == "pIn" else 4000)
    ht05.reduce(tmp_path, tmp_path / "out")
    out = json.loads((tmp_path / "out/results.json").read_text())
    assert not any(out["checks_on_fine_grid"].values())
    assert out["grids"]["extra_fine"]["incomplete_monitors"] == {"pIn": 3000}


def test_pressure_drop_must_settle(tmp_path):
    """Inlet 100,594.631 Pa then 100,544.631 Pa over the two windows, outlet 100,000 Pa.

    Each pressure drifts 50 / 100,544.631 = 0.0497 %, the drop 50 / 544.631 = 9.18 %.
    """
    def step(name, field, t, value):
        return (100594.631 if t <= 3500 else 100544.631) if name == "extra_fine" and field == "pIn" else value

    write_cases(tmp_path, signal=step)
    ht05.reduce(tmp_path, tmp_path / "out")
    out = json.loads((tmp_path / "out/results.json").read_text())
    assert out["grids"]["extra_fine"]["largest_drift_pct"] == pytest.approx(100 * 50 / 544.631)
    assert out["study_status"] == "not settled"
    assert not any(out["checks_on_fine_grid"].values())


def test_mixed_heater_powers_cannot_pass(tmp_path):
    """At 650 W the same medium resistance gives a rise of 46.64101 K."""
    def scale(name, field, t, value):
        if name != "medium":
            return value
        if field in ("dieBottom", "dieTop", "dieMax", "timTop", "wetted", "tOut"):
            return 303.15 + (value - 303.15) * 650 / 700
        if field == "bottom" or (not field.startswith("drag") and "_to_" in field):
            return value * 650 / 700
        return value

    write_cases(tmp_path, signal=scale)
    setup = tmp_path / "ht-05/medium/case_setup.json"
    data = json.loads(setup.read_text())
    data["config"]["power_w"] = 650
    setup.write_text(json.dumps(data))
    with pytest.raises(ValueError, match="case_setup"):
        ht05.reduce(tmp_path, tmp_path / "out")
    assert not (tmp_path / "out").exists()


def test_recorded_physics_must_match(tmp_path):
    write_cases(tmp_path)
    case = tmp_path / "ht-05/fine"
    setup = case / "case_setup.json"
    for group, field, value in (
        (None, "flow_l_min", 2), (None, "inlet_c", 25), (None, "solver", "other"),
        ("water", "k", 1), ("geometry_mm", "die", [26, 31, 1]),
        ("solids", "tim", [4, 2500, 1000]), (None, "power_w", None),
    ):
        recorded = ht05.load()
        target = recorded[group] if group else recorded
        if value is None:
            del target[field]
        else:
            target[field] = value
        setup.write_text(json.dumps({"grid": "fine", "config": recorded}))
        with pytest.raises(ValueError, match="case_setup"):
            ht05.reduce_case(case, CFG)


def test_physical_input_domain(tmp_path):
    write_cases(tmp_path)
    case = tmp_path / "ht-05/medium"
    cfg = ht05.load()
    cfg["monitor_window"] = np.int32(500)
    cfg["power_w"] = np.int32(700)
    cfg["grids"]["medium"]["fin"] = np.int32(3)
    assert ht05.reduce_case(case, cfg)["heat_flow_w_half"]["water"] == {"water_to_copper": 350}
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(5, "s"),
                np.datetime64("2026-01-01"), 5+0j, "5"):
        cfg["solids"]["tim"][0] = bad
        with pytest.raises((ValueError, TypeError)):
            ht05.reduce_case(case, cfg)


def test_wall_heat_and_drag_are_independent(tmp_path):
    def step(name, field, t, value):
        return "(2 0 0)" if field == "drag_water_to_copper" and t <= 3500 else value

    write_cases(tmp_path, signal=step)
    run = ht05.reduce_case(tmp_path / "ht-05/medium", CFG)
    assert run["largest_drift_pct"] == pytest.approx(100)
    # Two 1 N forces over 20 channels of 0.6 by 3 mm.
    assert run["wall_friction_pa"] == pytest.approx(2 / (20 * 0.6e-3 * 3e-3))
    assert run["heat_flow_w_half"]["water"]["water_to_copper"] == 350


def test_wall_heat_must_settle(tmp_path):
    def step(name, field, t, value):
        return 340 if name == "extra_fine" and field == "water_to_copper" and t <= 3500 else value

    write_cases(tmp_path, signal=step)
    ht05.reduce(tmp_path, tmp_path / "out")
    out = json.loads((tmp_path / "out/results.json").read_text())
    assert out["grids"]["extra_fine"]["largest_drift_pct"] == pytest.approx(100 * 10 / 350, abs=5e-6)  # six significant figures
    assert out["study_status"] == "not settled"
    assert not any(out["checks_on_fine_grid"].values())


@pytest.mark.parametrize("problem", ["missing patch", "missing column", "gap", "short", "NaN", "text", "zero"])
def test_bad_wall_history_preserves_reports(tmp_path, problem):
    write_cases(tmp_path)
    path = tmp_path / "ht-05/extra_fine/postProcessing/water/heat_water/0/wallHeatFlux.dat"
    rows = []
    for t in range(3010, 4001, 10):
        rows.append(f"{t} lid 0 0 0")
        if problem == "missing patch" or (problem == "gap" and t == 3500) or (problem == "short" and t > 3800):
            continue
        total = "0" if problem == "zero" else "350"
        if t == 4000 and problem in ("NaN", "text"):
            total = problem
        rows.append(f"{t} water_to_copper 0 0 " + ("" if problem == "missing column" else total))
    path.write_text("\n".join(rows))
    report = tmp_path / "results.json"
    report.write_text("previous")
    with pytest.raises(ValueError, match="wallHeatFlux|drift_pct"):
        ht05.reduce(tmp_path, tmp_path)
    assert report.read_text() == "previous"


def test_short_complete_wall_windows_cannot_pass(tmp_path):
    write_cases(tmp_path)
    path = tmp_path / "ht-05/medium/postProcessing/die/heat_die/0/wallHeatFlux.dat"
    path.write_text("".join(f"{t} bottom 0 0 350\n{t} die_to_tim 0 0 -350\n" for t in range(2810, 3801, 10)))
    ht05.reduce(tmp_path, tmp_path / "out")
    out = json.loads((tmp_path / "out/results.json").read_text())
    assert out["grids"]["medium"]["incomplete_monitors"] == {"bottom": 3800, "die_to_tim": 3800}
    assert out["study_status"] == "not settled"
    assert not any(out["checks_on_fine_grid"].values())


def test_case_must_record_its_grid(tmp_path):
    """A case whose setup records another grid cannot stand in for the directory's grid."""
    write_cases(tmp_path, setup=lambda name: "coarse" if name == "medium" else name)
    with pytest.raises(ValueError, match="case_setup"):
        ht05.reduce(tmp_path, tmp_path / "out")
    assert not (tmp_path / "out").exists()


def test_renamed_record_is_refused(study):
    """The coarse record renamed medium has 240,180 cells, not the medium grid's 809,490."""
    runs, dest, replay = study
    runs["medium"] = runs.pop("coarse")
    with pytest.raises(ValueError, match="809490"):
        replay()
    assert not dest.exists()


def test_expected_cells_domain():
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(3, "s"),
                np.datetime64("2026-01-01"), 1j, "3", 0, -1, 2.5):
        cfg = json.loads(json.dumps(CFG))
        cfg["grids"]["medium"]["die"] = bad
        with pytest.raises((TypeError, ValueError)):
            ht05.expected_cells(cfg, "medium")
    cfg = json.loads(json.dumps(CFG))
    cfg["grids"]["medium"]["die"] = np.int32(4)
    assert ht05.expected_cells(cfg, "medium") == MESHED["medium"]
    for grid in ("missing", "medium/", None, 1):
        with pytest.raises(ValueError):
            ht05.expected_cells(CFG, grid)


def test_verdict_rejects_invalid_numeric_inputs(study, monkeypatch):
    runs, _, replay = study
    cfg = ht05.load()
    monkeypatch.setattr(ht05, "load", lambda: cfg)
    monkeypatch.setattr(ht05, "plot", lambda *args: None)
    fine = runs["extra_fine"]
    for source, fields in ((cfg["pass"], cfg["pass"].keys()), (fine["manifest"], ["iterations", "cells"]),
                           (fine, ["largest_drift_pct", "pressure_drop_error_pct", "heat_balance_pct"])):
        for key in fields:
            original = source[key]
            for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                        np.datetime64("2026-01-01"), 1j, "bad"):
                source[key] = bad
                with pytest.raises((TypeError, ValueError), match=key):
                    replay()
            source[key] = original
