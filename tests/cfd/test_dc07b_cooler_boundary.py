"""DC-07b: cooler terms from the log, the two variants and the stored record.

No solver runs here and the Zenodo data is not needed.
"""
from __future__ import annotations

import copy
import importlib
import json
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
b = importlib.import_module("dc07b_cooler_boundary")
BASE, OWN = b.load()
# 2-hour means of the door-closed cooler log (inrow_cooler_sensor_door_closed.txt), as reduced in DC-07
LOG = {"supply_c": 20.970013947001394, "return_c": 25.588842398884236, "cool_output": 4.04, "flow_metric": 8.07}
TERMS = b.cooler_terms(BASE, LOG)


def test_band_is_the_rung_7_band():
    assert OWN["band"] == BASE["band"]


def test_energy_balance_terms():
    rho = 1e5 * 28.9 / (8314.47 * (20.970013947 + 273.15))
    assert TERMS["rho_supply_kg_m3"] == pytest.approx(rho)
    assert TERMS["rise_k"] == pytest.approx(4.6188, abs=1e-4)
    # DC-07 removes 1 999 W with about 2.1 K of rise: the discrepancy the study tests
    assert TERMS["dc07_rise_k"] == pytest.approx(2.083, abs=1e-3)
    assert TERMS["balance_flow_m3_s"] * rho * 1000 * TERMS["rise_k"] == pytest.approx(1999.0)
    assert TERMS["log_load_w"] == pytest.approx(BASE["cooler"]["flow_m3_s"] * rho * 1000 * TERMS["rise_k"])


def test_cooler_balance_changes_only_the_cooler():
    cfg = b.variant_cfg(BASE, "cooler_balance", TERMS)
    assert cfg["cooler"]["flow_m3_s"] == pytest.approx(0.3662, abs=1e-4)
    assert cfg["cooler"]["supply_k"] == pytest.approx(294.12, abs=1e-3)
    assert cfg["table1"] == BASE["table1"]
    assert {k: v for k, v in cfg.items() if k != "cooler"} == {k: v for k, v in BASE.items() if k != "cooler"}


def test_log_load_scales_heat_and_keeps_flows():
    cfg = b.variant_cfg(BASE, "log_load", TERMS)
    assert cfg["cooler"] == BASE["cooler"]
    assert sum(r[3] for r in cfg["table1"]) == pytest.approx(TERMS["log_load_w"])
    assert [r[4] for r in cfg["table1"]] == [r[4] for r in BASE["table1"]]
    assert BASE["table1"][0][3] == 84          # the base config is not modified


def test_unknown_variant_rejected():
    with pytest.raises(ValueError):
        b.variant_cfg(BASE, "nonsense", TERMS)


def test_variant_root_links_shared_inputs(tmp_path):
    (tmp_path / "ref").mkdir()
    (tmp_path / "mesh-fine").mkdir()
    v = b.variant_root(tmp_path, "log_load")
    assert (v / "ref").is_symlink() and (v / "mesh-fine").is_symlink()
    assert not (v / "mesh-coarse").exists()
    b.variant_root(tmp_path, "log_load")       # idempotent


RESULTS = b.DOC / "results.json"


def _stored_runs(out: dict):
    for v, entry in out["variants"].items():
        for runs in [entry["runs"], *entry["other_runs"].values()]:
            for g, r in runs.items():
                yield v, g, r


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_stored_record_is_consistent():
    out = json.loads(RESULTS.read_text())
    dc07 = json.loads((b.dc07.DOC / "results.json").read_text())
    logged_return = out["cooler_terms"]["supply_k"] - 273.15 + out["cooler_terms"]["rise_k"]
    for v, g, r in _stored_runs(out):
        base = dc07["runs"][f"table1-{g}"]["sensor_c"]
        # results.json keeps 6 significant figures
        assert r["sensitivity_k"] == pytest.approx([x - y for x, y in zip(r["sensor_c"], base)], abs=1e-4)
        fresh = b.run_checks(r, out["cooler_terms"], OWN["run_acceptance"], 12)
        assert (r["checks"]["failed"], r["checks"]["status"]) == (fresh["failed"], fresh["status"])
        for key in ("heat_balance_pct", "return_minus_log_k", "max_drift_k"):
            assert r["checks"][key] == pytest.approx(fresh[key], rel=1e-5, abs=1e-6)
        if b.accepted(r):
            # adiabatic walls: the cooler removes the heat put in (within 1 %)
            assert abs(r["cooler_heat_w"] - r["power_w"]) / r["power_w"] < 0.01
            # the energy balance puts the return air at the logged value
            assert r["return_c"] == pytest.approx(logged_return, abs=0.1)
            assert max(map(abs, r["sensor_drift_k"])) <= 1.5
    for entry in out["variants"].values():
        if "comparison" in entry:
            c = entry["comparison"]
            assert all(b.accepted(r) for r in entry["runs"].values())
            assert c["max_abs_error_k"] == pytest.approx(max(abs(row["E_k"]) for row in c["rows"]))
            assert c["rung"] in ("pass", "fail", "unresolved")


# Review of PR 5882, point 1: (cooler heat, return) of the stored runs, coarse to fine, as reviewed
REVIEWED = {("cooler_balance", 4000): [(1945.58, 25.4661), (1841.4, 25.2255), (1406.49, 24.2204)],
            ("log_load", 4000): [(4378.04, 25.5326), (4383.32, 25.5382), (4211.44, 25.359)],
            ("cooler_balance", 8000): [(1946.15, 25.4675), (1921.86, 25.4113)]}


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_failed_runs_are_kept_and_every_comparison_that_needs_them_is_withheld():
    out = json.loads(RESULTS.read_text())
    runs = list(_stored_runs(out))
    assert len(runs) == 8 and all(not b.accepted(r) for _, _, r in runs)
    fine = out["variants"]["cooler_balance"]["runs"]["fine"]["checks"]
    assert fine["heat_balance_pct"] == pytest.approx(-29.64, abs=0.01)        # 1406.49 W of 1999 W
    assert fine["return_minus_log_k"] == pytest.approx(-1.368, abs=0.001)
    assert fine["max_drift_k"] == pytest.approx(1.637, abs=0.001)
    assert fine["failed"] == ["heat balance", "return", "drift"]
    for v, entry in out["variants"].items():
        assert "comparison" not in entry and "comparison_first_runs" not in entry
        assert set(entry["comparison_withheld"]["failed_runs"]) == {
            f"{v}-{g}, {r['iterations']} it" for g, r in entry["runs"].items()}
    assert out["status"] == {"runs": 8, "failed_runs": 8, "comparisons": [],
                             "comparisons_withheld": ["cooler_balance", "log_load"]}
    md = (b.DOC / "results.md").read_text()
    assert "Comparison withheld for cooler_balance" in md and "Comparison withheld for log_load" in md
    assert "Verdict (1 K sensor)" not in md                         # no interval-rule table
    error_table = next(t for t in _table_rows(md) if t[0].startswith("| Temperature set"))
    assert len(error_table) == 3 and error_table[2].startswith("| DC-07 fine")   # the error summary keeps DC-07 only
    assert "neither confirms nor rules out" in md


SENSORS = {"sensor_c": [25.0] * 12, "sensor_half_range_k": [0.01] * 12, "sensor_drift_k": [0.0] * 12}


def test_run_checks_reproduce_the_review_figures():
    acc = OWN["run_acceptance"]
    assert acc == {"heat_balance_pct": 1.0, "return_k": 0.1, "max_drift_k": 1.5}
    power = {"cooler_balance": 1999.0, "log_load": TERMS["log_load_w"]}
    for (variant, _), rows in REVIEWED.items():
        for heat, ret in rows:
            ch = b.run_checks({"cooler_heat_w": heat, "power_w": power[variant], "return_c": ret} | SENSORS,
                              TERMS, acc, 12)
            assert "heat balance" in ch["failed"] and ch["status"] == "failed diagnostic"
    # (1945.58 - 1999) / 1999 = -2.672 %; 25.4661 - 25.58884 = -0.1227 K
    ch = b.run_checks({"cooler_heat_w": 1945.58, "power_w": 1999.0, "return_c": 25.4661} | SENSORS
                      | {"sensor_drift_k": [0.123] * 12}, TERMS, acc, 12)
    assert ch["heat_balance_pct"] == pytest.approx(-2.672, abs=1e-3)
    assert ch["return_minus_log_k"] == pytest.approx(-0.1227, abs=1e-4)
    ok = b.run_checks({"cooler_heat_w": 1990.0, "power_w": 1999.0, "return_c": 25.55} | SENSORS
                      | {"sensor_drift_k": [-1.5] * 12}, TERMS, acc, 12)
    assert ok["failed"] == [] and b.accepted({"checks": ok})


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_one_failed_grid_withholds_the_comparison_and_balanced_runs_restore_it():
    out = json.loads(RESULTS.read_text())
    out = {k: out[k] for k in ("cooler_terms", "measured", "dc07_fine")} | {
        "variants": {"log_load": copy.deepcopy(out["variants"]["log_load"])}}
    entry = out["variants"]["log_load"]
    logged = out["cooler_terms"]["supply_k"] - 273.15 + out["cooler_terms"]["rise_k"]
    for r in entry["runs"].values():           # make every run balanced and settled
        r |= {"cooler_heat_w": r["power_w"], "return_c": logged, "sensor_drift_k": [0.01] * 12}
    b.evaluate(BASE, OWN, out)
    assert "comparison" in entry and "comparison_withheld" not in entry
    entry["runs"]["medium"]["cooler_heat_w"] *= 0.98      # one grid 2 % short of the load
    b.evaluate(BASE, OWN, out)
    assert "comparison" not in entry
    assert list(entry["comparison_withheld"]["failed_runs"]) == ["log_load-medium, 4000 it"]
    assert out["status"]["comparisons_withheld"] == ["log_load"]


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
@pytest.mark.parametrize("key, value", [("cooler_heat_w", float("nan")), ("cooler_heat_w", None),
                                        ("return_c", float("nan")), ("sensor_drift_k", [0.01] * 11 + [float("nan")]),
                                        ("sensor_drift_k", []), ("sensor_c", [float("nan")] * 12),
                                        # review round 4, point 2: a dropped probe or the probes' unset marker
                                        ("sensor_drift_k", [0.01] * 11), ("sensor_c", None),
                                        ("sensor_half_range_k", [0.0] * 11), ("sensor_c", "unset slot 0")])
def test_missing_data_withholds_the_comparison(key, value):
    # review round 3, point 1: NaN compares false with every limit, so it must not pass the checks
    out = json.loads(RESULTS.read_text())
    out = {k: out[k] for k in ("cooler_terms", "measured", "dc07_fine")} | {
        "variants": {"log_load": copy.deepcopy(out["variants"]["log_load"])}}
    entry = out["variants"]["log_load"]
    logged = out["cooler_terms"]["supply_k"] - 273.15 + out["cooler_terms"]["rise_k"]
    for r in entry["runs"].values():
        r |= {"cooler_heat_w": r["power_w"], "return_c": logged, "sensor_drift_k": [0.01] * 12}
    if value == "unset slot 0":            # what window_stats gave for a probe reporting -1e300
        value = [-1e300] + entry["runs"]["medium"]["sensor_c"][1:]
        entry["runs"]["medium"]["sensor_half_range_k"][0] = entry["runs"]["medium"]["sensor_drift_k"][0] = 0.0
    entry["runs"]["medium"][key] = value
    b.evaluate(BASE, OWN, out)
    assert "comparison" not in entry
    failed = entry["comparison_withheld"]["failed_runs"]["log_load-medium, 4000 it"]
    assert "missing data" in failed["failed"] and key in failed["missing"]


def test_run_checks_never_pass_a_non_finite_value():
    acc = OWN["run_acceptance"]
    good = {"cooler_heat_w": 1990.0, "power_w": 1999.0, "return_c": 25.55} | SENSORS | {
        "sensor_drift_k": [0.1, -0.2] * 6}
    assert b.run_checks(good, TERMS, acc, 12)["failed"] == []
    nan = float("nan")
    for bad in ({"cooler_heat_w": nan}, {"power_w": 0.0}, {"return_c": float("inf")},
                {"sensor_drift_k": [nan] + [0.1] * 11}, {"sensor_drift_k": [0.1] * 11 + [nan]}):
        ch = b.run_checks(good | bad, TERMS, acc, 12)
        assert ch["failed"][0] == "missing data" and ch["status"] == "failed diagnostic"
    ch = b.run_checks(good | {"cooler_heat_w": nan}, TERMS, acc, 12)
    assert ch["heat_balance_pct"] is None and ch["max_drift_k"] == pytest.approx(0.2)


def _table_rows(md: str):
    block = []
    for ln in md.splitlines() + [""]:
        if ln.startswith("|"):
            block.append(ln)
        elif block:
            yield block
            block = []


@pytest.mark.parametrize("doc", [b.DOC / "results.md", b.dc07.DOC / "results.md"])
def test_generated_tables_have_equal_cell_counts(doc):
    # GFM tables: header, delimiter and rows need the same cell count; a bare |E| splits a cell
    for block in _table_rows(doc.read_text()):
        counts = {ln.replace("\\|", "").count("|") for ln in block}
        assert len(counts) == 1, block[0]


def test_periodic_writes_edit_only_the_case_write_controls(tmp_path):
    ctrl = tmp_path / "controlDict"
    ctrl.write_text("endTime 4000;\nwriteInterval 4000;\npurgeWrite 0;\nfunctions\n{\n    p { writeInterval 10; }\n}\n")
    b._periodic_writes(ctrl, 4000)
    text = ctrl.read_text()
    assert "writeInterval 1000;" in text and "purgeWrite 2;" in text
    assert "writeInterval 10;" in text          # function objects keep their own interval


def test_an_extension_in_progress_is_not_finished(tmp_path):
    (tmp_path / "case_setup.json").write_text('{"iterations": 8000}')
    assert not b.finished(tmp_path)
    (tmp_path / "manifest.json").write_text('{"iterations": 4000}')     # copied from the first run
    assert not b.finished(tmp_path)
    (tmp_path / "manifest.json").write_text('{"iterations": 8000}')
    assert b.finished(tmp_path)


# ------------------------------------------------------- extend (no solver) ---
CTRL = "startFrom startTime;\nstartTime 0;\nendTime {end};\nwriteInterval 4000;\npurgeWrite 0;\n"
FIELDS = ("T", "U", "p_rgh")


class _Removed(Exception):
    pass


def _record_rmtree(path, *a, **k):
    raise _Removed(path)


def _no_rmtree(*_a, **_k):
    raise AssertionError("rmtree called")


def _first_run(tmp_path, variant="log_load") -> Path:
    """A finished 4000-iteration first run: manifest, restart fields at 4000, controlDict and logs."""
    src = tmp_path / variant / "table1-coarse"
    for t in ("0", "4000"):
        (src / t).mkdir(parents=True)
        for f in FIELDS:
            (src / t / f).write_text(f"field {f} at {t}")
    (src / "system").mkdir()
    (src / "system/controlDict").write_text(CTRL.format(end=4000))
    (src / "case_setup.json").write_text(json.dumps(
        {"iterations": 4000, "mesh": {"cells": 10}, "writer": b.dc07.SETUP_WRITER, "grid": "coarse"}
        | b.identity(variant)))
    (src / "manifest.json").write_text(json.dumps({"iterations": 4000, "solver_wall_s": 100.0}))
    (src / "log.buoyantSimpleFoam").write_text("ClockTime = 100 s\n")
    return src


def _ext_root(tmp_path, dst_setup: dict) -> Path:
    """A finished first run and a folder at the extension's destination."""
    _first_run(tmp_path)
    dst = tmp_path / "log_load-ext" / "table1-coarse"
    dst.mkdir(parents=True)
    (dst / "keep").write_text("unrelated")
    (dst / "case_setup.json").write_text(json.dumps(dst_setup))
    return dst


OWN_EXT = {"writer": b.dc07.SETUP_WRITER, "grid": "coarse", "extended_from": 4000, "iterations": 8000} \
    | b.identity("log_load")


def _fake_foam(monkeypatch, seconds, captured):
    monkeypatch.setattr(b.ht, "foam_env", lambda: {"WM_PROJECT_VERSION": "test"})
    monkeypatch.setattr(b.ht, "sh", lambda case, env, name, cmd: (case / f"log.{name}").write_text("ran\n") or 0.0)

    def solve(case, *_):
        step = seconds.pop(0)
        if isinstance(step, Exception):
            raise step
        (case / "log.buoyantSimpleFoam").write_text(f"ClockTime = {step} s\n")
        return float(step)

    monkeypatch.setattr(b.ht, "solve", solve)
    monkeypatch.setattr(b.ht, "manifest", lambda case, env, solver, ranks, split, secs, iters, cells:
                        captured.append(secs) or {"solver_wall_s": secs, "iterations": iters})


def test_extension_time_adds_the_first_run_once(tmp_path, monkeypatch):
    src = _first_run(tmp_path)
    captured: list[float] = []
    _fake_foam(monkeypatch, [50], captured)
    b.extend(tmp_path, "log_load", "coarse", 8000)
    dst = tmp_path / "log_load-ext" / "table1-coarse"
    assert captured == [pytest.approx(100.0 + 50.0)]
    assert (dst / "log.buoyantSimpleFoam.first").read_text() == "ClockTime = 100 s\n"
    rec = json.loads((dst / "case_setup.json").read_text())
    assert rec["iterations"] == 8000 and rec["extended_from"] == 4000
    text = (dst / "system/controlDict").read_text()
    assert "startFrom latestTime;" in text and "endTime 8000;" in text
    assert (src / "system/controlDict").read_text() == CTRL.format(end=4000)    # the first run is not touched


@pytest.mark.parametrize("dst_setup", [{}, {"writer": "dc07_data_centre.py setup", "grid": "coarse"},
                                       {"writer": "dc07_data_centre.py setup", "grid": "coarse", "variant": "table1",
                                        "dc07b_variant": "cooler_balance", "extended_from": 4000}])
def test_extend_refuses_a_destination_that_is_not_its_own_extension(tmp_path, monkeypatch, dst_setup):
    dst = _ext_root(tmp_path, dst_setup)
    monkeypatch.setattr(b.shutil, "rmtree", _record_rmtree)
    with pytest.raises(RuntimeError, match="remove it by hand"):
        b.extend(tmp_path, "log_load", "coarse", 8000)
    assert (dst / "keep").read_text() == "unrelated"


def test_extend_replaces_its_own_extension_only_after_the_new_copy_is_ready(tmp_path, monkeypatch):
    dst = _ext_root(tmp_path, OWN_EXT)
    removed = []
    real_rmtree = b.shutil.rmtree

    def rmtree(path, *a, **k):
        assert (dst / "system/controlDict").is_file(), "old extension removed before the new copy was in place"
        removed.append(Path(path).name)
        real_rmtree(path, *a, **k)

    monkeypatch.setattr(b.shutil, "rmtree", rmtree)
    _fake_foam(monkeypatch, [50], [])
    b.extend(tmp_path, "log_load", "coarse", 8000)
    assert not (dst / "keep").exists() and removed == [f".{dst.name}.old"]
    assert sorted(p.name for p in dst.parent.iterdir()) == [dst.name]          # no staging folder left


def test_extend_refuses_a_first_run_it_did_not_write(tmp_path, monkeypatch):
    dst = _ext_root(tmp_path, {})
    (tmp_path / "log_load/table1-coarse/case_setup.json").write_text("{}")
    monkeypatch.setattr(b.shutil, "rmtree", _record_rmtree)
    with pytest.raises(RuntimeError, match="not this script's log_load coarse run"):
        b.extend(tmp_path, "log_load", "coarse", 8000)
    assert (dst / "keep").is_file()


def _no_manifest(src):                    # review round 5, point 5: the first run is being rerun
    (src / "manifest.json").unlink()


def _unfinished(src):
    (src / "manifest.json").write_text(json.dumps({"iterations": 3000, "solver_wall_s": 80.0}))


def _no_restart_time(src):
    for f in FIELDS:
        (src / "4000" / f).unlink()
    (src / "4000").rmdir()


def _restart_field_missing(src):
    (src / "4000/U").unlink()


@pytest.mark.parametrize("damage, end, match", [
    (_no_manifest, 8000, "not finished"), (_unfinished, 8000, "not finished"),
    (_no_restart_time, 8000, "restart"), (_restart_field_missing, 8000, "restart"),
    (lambda src: None, 4000, "later than"),
])
def test_extend_checks_the_first_run_before_removing_the_old_extension(tmp_path, monkeypatch, damage, end, match):
    dst = _ext_root(tmp_path, OWN_EXT)
    (dst / "manifest.json").write_text(json.dumps({"iterations": 8000, "solver_wall_s": 300.0}))
    damage(tmp_path / "log_load/table1-coarse")
    monkeypatch.setattr(b.shutil, "rmtree", _no_rmtree)
    _fake_foam(monkeypatch, [], [])
    monkeypatch.setattr(b.ht, "sh", lambda *a, **k: pytest.fail("OpenFOAM launched"))
    with pytest.raises(RuntimeError, match=match):
        b.extend(tmp_path, "log_load", "coarse", end)
    assert (dst / "keep").read_text() == "unrelated"
    assert json.loads((dst / "manifest.json").read_text())["iterations"] == 8000


def test_a_failed_copy_keeps_the_old_extension(tmp_path, monkeypatch):
    dst = _ext_root(tmp_path, OWN_EXT)

    def copytree(*_a, **_k):
        raise OSError("disk full")

    monkeypatch.setattr(b.shutil, "copytree", copytree)
    _fake_foam(monkeypatch, [], [])
    with pytest.raises(OSError, match="disk full"):
        b.extend(tmp_path, "log_load", "coarse", 8000)
    assert (dst / "keep").read_text() == "unrelated"


def test_extend_writes_no_log_through_a_link_in_the_first_run(tmp_path, monkeypatch):
    # review round 5, point 4: a log linked to a file outside the case is copied as a file, never written through
    src = _first_run(tmp_path)
    sibling = tmp_path / "sibling.txt"
    sibling.write_text("keep")
    (src / "log.reconstructPar").symlink_to(sibling)
    _fake_foam(monkeypatch, [50], [])
    b.extend(tmp_path, "log_load", "coarse", 8000)
    assert sibling.read_text() == "keep"
    assert (tmp_path / "log_load-ext/table1-coarse/log.reconstructPar").read_text() == "ran\n"


def test_extend_refuses_a_linked_variant_folder(tmp_path, monkeypatch):
    _first_run(tmp_path, "elsewhere")
    (tmp_path / "elsewhere/table1-coarse/case_setup.json").write_text(json.dumps(
        {"iterations": 4000, "mesh": {"cells": 10}, "writer": b.dc07.SETUP_WRITER, "grid": "coarse"}
        | b.identity("log_load")))
    (tmp_path / "log_load").symlink_to(tmp_path / "elsewhere")
    _fake_foam(monkeypatch, [50], [])
    monkeypatch.setattr(b.ht, "sh", lambda *a, **k: pytest.fail("OpenFOAM launched"))
    with pytest.raises(RuntimeError, match="is a link"):
        b.extend(tmp_path, "log_load", "coarse", 8000)


def test_resume_is_cut():
    # review round 5, points 3 and 4: in-place restart is removed; a stopped run is run again from the start
    assert not hasattr(b, "resume") and not hasattr(b, "resume_plan")


def test_window_stats_never_average_the_unset_marker():
    # point 2: a probe reporting -1e300 (OpenFOAM's -VGREAT) every ten iterations through 4000
    it = np.arange(10, 4010, 10, dtype=float)
    temps = np.column_stack([np.full(it.size, -1e300), np.full(it.size, 25.0)])
    st = b.dc07.window_stats(it, temps, 1000)
    assert all(np.isnan(st[k][0]) for k in ("mean", "half_range", "drift"))
    assert st["mean"][1] == 25.0 and st["drift"][1] == 0.0
    temps[::7, 1] = -1e300                     # an unset sample now and then in a real probe
    assert np.isnan(b.dc07.window_stats(it, temps, 1000)["mean"][1])
