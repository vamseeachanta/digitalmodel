"""DC-07b: cooler terms from the log, the two variants and the stored record.

No solver runs here and the Zenodo data is not needed.
"""
from __future__ import annotations

import copy
import importlib
import json
import shutil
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
            (src / t / f).write_text(f"FoamFile\n{{\n    object {f};\n}}\n// field {f} at {t}\n")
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


def _no_wall_time(src):                  # review round 6, point 1: the KeyError after the old result was gone
    (src / "manifest.json").write_text(json.dumps({"iterations": 4000}))


def _one_byte_field(src):                 # review round 6, point 1: no OpenFOAM header
    (src / "4000/U").write_text("x")


@pytest.mark.parametrize("damage, end, match", [
    (_no_manifest, 8000, "not finished"), (_unfinished, 8000, "not finished"),
    (_no_restart_time, 8000, "restart"), (_restart_field_missing, 8000, "restart"),
    (lambda src: None, 4000, "later than"),
    (_no_wall_time, 8000, "solver_wall_s"), (_one_byte_field, 8000, "lacks fields \\['U'\\]"),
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


@pytest.mark.parametrize("step", ["decomposePar", "solve", "reconstructPar", "manifest"])
def test_a_failed_solve_keeps_the_previous_extension(tmp_path, monkeypatch, step):
    # review round 6, point 1: the previous extension stays in place until the new one has its manifest
    dst = _ext_root(tmp_path, OWN_EXT)
    (dst / "manifest.json").write_text(json.dumps({"iterations": 8000, "solver_wall_s": 300.0}))
    _fake_foam(monkeypatch, [RuntimeError("stopped")] if step == "solve" else [50], [])
    real_sh = b.ht.sh

    def sh(case, env, name, cmd):
        if name == step:
            raise RuntimeError(f"{name} stopped")
        return real_sh(case, env, name, cmd)

    monkeypatch.setattr(b.ht, "sh", sh)
    if step == "manifest":
        monkeypatch.setattr(b.ht, "manifest", lambda *a, **k: (_ for _ in ()).throw(OSError("disk full")))
    monkeypatch.setattr(b.shutil, "rmtree", _no_rmtree)
    with pytest.raises((RuntimeError, OSError), match="stopped|disk full"):
        b.extend(tmp_path, "log_load", "coarse", 8000)
    assert (dst / "keep").read_text() == "unrelated"
    assert json.loads((dst / "manifest.json").read_text()) == {"iterations": 8000, "solver_wall_s": 300.0}
    assert b.finished(dst)
    stage = dst.with_name(f".{dst.name}.staging")
    assert stage.is_dir() and not b.finished(stage)              # the failed run, kept as a diagnostic
    with pytest.raises(RuntimeError, match="remove it by hand"):  # and never overwritten by the next attempt
        b.extend(tmp_path, "log_load", "coarse", 8000)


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


# ------------------------------------------------------------- review round 6 ---
def _variant_root(tmp_path, monkeypatch):
    (tmp_path / "ref").mkdir()
    (tmp_path / "mesh-coarse").mkdir()
    (tmp_path / "mesh-coarse/mesh.json").write_text("{}")
    monkeypatch.setattr(b.dc07, "fv_options", lambda path: {})
    monkeypatch.setattr(b.dc07.shutil, "rmtree", _record_rmtree)
    return b.variant_root(tmp_path, "log_load")


@pytest.mark.parametrize("extra", [{}, {"extended_from": 4000}])
def test_the_base_driver_refuses_a_dc07b_run_or_extension(tmp_path, monkeypatch, extra):
    # point 2: dc07_data_centre.py run --root DIR/log_load --grid coarse reached the DC-07b run's folder
    vroot = _variant_root(tmp_path, monkeypatch)
    src = _first_run(tmp_path)
    rec = json.loads((src / "case_setup.json").read_text()) | extra
    (src / "case_setup.json").write_text(json.dumps(rec))
    with pytest.raises(RuntimeError, match="remove it by hand"):
        b.dc07.setup(vroot, b.dc07.load(), "coarse", "table1")
    assert b.finished(src) and (src / "4000/U").is_file()


def test_a_first_run_refuses_an_extension_and_a_base_run(tmp_path, monkeypatch):
    vroot = _variant_root(tmp_path, monkeypatch)
    src = _first_run(tmp_path)
    rec = json.loads((src / "case_setup.json").read_text())
    own = b.identity("log_load") | {"grid": "coarse", "variant": "table1"}
    assert b.dc07.owned_case(src, own) and not b.dc07.owned_case(src, own, extension=True)
    (src / "case_setup.json").write_text(json.dumps(rec | {"extended_from": 4000}))
    assert not b.dc07.owned_case(src, own) and b.dc07.owned_case(src, own, extension=True)
    with pytest.raises(RuntimeError, match="remove it by hand"):     # a DC-07b run over an extension record
        b.dc07.setup(vroot, b.dc07.load(), "coarse", "table1", b.identity("log_load"))
    with pytest.raises(RuntimeError, match="not this script's log_load coarse run"):
        b.extend(tmp_path, "log_load", "coarse", 12000)
    base = {k: v for k, v in rec.items() if k != "dc07b_variant"}     # a DC-07 base record at the variant path
    (src / "case_setup.json").write_text(json.dumps(base))
    with pytest.raises(RuntimeError, match="remove it by hand"):
        b.dc07.setup(vroot, b.dc07.load(), "coarse", "table1", b.identity("log_load"))
    assert (src / "4000/U").is_file()


N_PROBES = len(BASE["sensors"]["Z_m"]) + b.dc07.LINE_N        # 12 + 198 = 210
EVERY_10 = list(range(10, 4010, 10))


def _balanced_medium(tmp_path, probe_iters=EVERY_10, cooler_iters=EVERY_10):
    """The reviewer's round-6 case: a log_load medium run whose cooler heat equals its power at the logged return.

    Return 298.73884 K; mass flow = power / (cp x (return - 294.11985 K supply)) = 0.9596 kg/s at 4432.47 W.
    """
    power = TERMS["log_load_w"]
    case = tmp_path / "table1-medium"
    (case / "postProcessing/sensors/0").mkdir(parents=True)
    (case / "postProcessing/sensors/0/T").write_text("# Time\n" + "".join(
        " ".join(map(str, [i] + [298.15] * N_PROBES)) + "\n" for i in probe_iters))
    t_ret = TERMS["supply_k"] + TERMS["rise_k"]
    m = power / (BASE["air"]["cp"] * (t_ret - BASE["cooler"]["supply_k"]))
    for func, val in (("inrowInletFlow", m), ("inrowInletT", t_ret)):
        (case / "postProcessing" / func / "0").mkdir(parents=True)
        (case / "postProcessing" / func / "0/surfaceFieldValue.dat").write_text(
            "# Time v\n" + "".join(f"{i} {val}\n" for i in cooler_iters))
    (case / "case_setup.json").write_text(json.dumps({"variant": "table1", "grid": "medium", "iterations": 4000,
                                                      "total_power_w": power, "servers": [],
                                                      "mesh": {"cells": 551449}}))
    (case / "manifest.json").write_text('{"iterations": 4000}')
    (case / "log.buoyantSimpleFoam").write_text("")
    return case, m


def _evaluate_with_medium(rec):
    out = json.loads(RESULTS.read_text())
    out = {k: out[k] for k in ("cooler_terms", "measured", "dc07_fine")} | {
        "variants": {"log_load": copy.deepcopy(out["variants"]["log_load"])}}
    entry = out["variants"]["log_load"]
    logged = out["cooler_terms"]["supply_k"] - 273.15 + out["cooler_terms"]["rise_k"]
    for r in entry["runs"].values():
        r |= {"cooler_heat_w": r["power_w"], "return_c": logged, "sensor_drift_k": [0.01] * 12}
    entry["runs"]["medium"] = rec | {"iterations": 4000}
    return b.evaluate(BASE, OWN, out), entry


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_a_complete_balanced_run_forms_the_comparison(tmp_path):
    case, m = _balanced_medium(tmp_path)
    assert m == pytest.approx(0.9596, abs=1e-4)
    out, _ = _evaluate_with_medium(b.dc07.run_record(case, BASE))
    assert out["status"]["comparisons"] == ["log_load"] and out["status"]["failed_runs"] == 0


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
@pytest.mark.parametrize("cooler_iters", [[10], EVERY_10[:-1], EVERY_10[:300] + list(range(3901, 4001))])
def test_a_stale_or_gapped_cooler_history_withholds_the_comparison(tmp_path, cooler_iters):
    # point 3: one cooler sample at iteration 10 (3 990 iterations before the end), one short, a 900-iteration gap
    case, _ = _balanced_medium(tmp_path, cooler_iters=cooler_iters)
    with pytest.raises(ValueError, match="cooler return history"):     # DC-07 (round 7, point 6) refuses it
        b.dc07.run_record(case, BASE)
    rec = b.dc07.run_record(case, BASE, refuse_unset=False)             # DC-07b, as reduce reads it
    out, entry = _evaluate_with_medium(rec)
    assert out["status"]["comparisons"] == [] and "comparison" not in entry
    failed = entry["comparison_withheld"]["failed_runs"]["log_load-medium, 4000 it"]
    assert "cooler_heat_w" in failed["missing"] and "return_c" in failed["missing"]


def test_a_probe_gap_in_the_final_window_is_refused(tmp_path):
    # point 4: 10..3000 by tens, then 3901..4000 by ones: 100 rows in each window, but 10 of the last 100
    # scheduled samples
    iters = EVERY_10[:300] + list(range(3901, 4001))
    assert len([i for i in iters if i > 3000]) == len([i for i in iters if 2000 < i <= 3000]) == 100
    assert len(set(iters[300:]) & set(range(3010, 4001, 10))) == 10
    case, _ = _balanced_medium(tmp_path, probe_iters=iters)
    with pytest.raises(ValueError, match="do not hold the samples every 10 iterations"):
        b.dc07.run_record(case, BASE)


# ------------------------------------------------------------- review round 7 ---
DOC_FILES = ("case.yaml", "results.json", "results.md", "profiles.png")
GRID_T = {"coarse": 298.15, "medium": 298.35, "fine": 298.40}     # the reviewer's constant probe temperatures


def _scratch_doc(tmp_path, monkeypatch):
    """A copy of DOC (case.yaml and the stored results) with the solver-free inputs stubbed."""
    doc = tmp_path / "doc"
    doc.mkdir()
    saved = {}
    for name in DOC_FILES:
        saved[name] = (b.DOC / name).read_bytes()
        (doc / name).write_bytes(saved[name])
    stored = json.loads(RESULTS.read_text())
    monkeypatch.setattr(b, "DOC", doc)
    monkeypatch.setattr(b.dc07, "sensor_log", lambda _p: stored["measured"])
    monkeypatch.setattr(b, "terms_for", lambda _root, _base: TERMS)
    monkeypatch.setattr(b, "plot", lambda *_a: None)
    monkeypatch.setattr(b.ht, "final_residuals", lambda _p: {})
    return doc, saved


def _bench_case(root, variant, grid, end=4000, folder=None, setup_variant=None, power=None, flow=None,
                cells=None, extended_from=None, m_scale=None, t_shift=None):
    """A finished DC-07b case with complete histories every 10 iterations, its cooler heat equal to its load."""
    cfg = b.variant_cfg(BASE, setup_variant or variant, TERMS)
    load_w = sum(r[3] for r in cfg["table1"])
    cells = cells or json.loads((b.dc07.DOC / "results.json").read_text())["runs"][f"table1-{grid}"]["cells"]
    case = root / (folder or variant) / f"table1-{grid}"
    (case / "postProcessing/sensors/0").mkdir(parents=True)
    (case / "0").mkdir()
    (case / "0/U").write_text("inrowOutlet\n{\n    type flowRateInletVelocity;\n    volumetricFlowRate "
                              f"{flow if flow is not None else cfg['cooler']['flow_m3_s']};\n}}\n")
    iters = list(range(10, end + 1, 10))
    (case / "postProcessing/sensors/0/T").write_text("# Time\n" + "".join(
        " ".join(map(str, [i] + [GRID_T[grid]] * N_PROBES)) + "\n" for i in iters))
    t_ret = TERMS["supply_k"] + TERMS["rise_k"]
    m = load_w / (BASE["air"]["cp"] * (t_ret - cfg["cooler"]["supply_k"]))
    for func, val in (("inrowInletFlow", m), ("inrowInletT", t_ret)):
        (case / "postProcessing" / func / "0").mkdir(parents=True)
        (case / "postProcessing" / func / "0/surfaceFieldValue.dat").write_text(
            "# Time v\n" + "".join(f"{i} {val}\n" for i in iters))
    rec = {"tool": b.dc07.TOOL_ID, "writer": b.dc07.SETUP_WRITER, "grid": grid, "iterations": end,
           "servers": [], "total_power_w": load_w if power is None else power, "mesh": {"cells": cells}} \
        | b.identity(setup_variant or variant)
    if extended_from is not None:
        rec[b.dc07.EXTENSION_KEY] = extended_from
    (case / "case_setup.json").write_text(json.dumps(rec))
    (case / "manifest.json").write_text(json.dumps({"iterations": end, "cells": cells, "solver_wall_s": 1.0}))
    (case / "log.buoyantSimpleFoam").write_text("")
    return case


def _bench_root(tmp_path, end=4000):
    root = tmp_path / "run"
    for variant in b.VARIANTS:
        for g in b.GRIDS:
            _bench_case(root, variant, g, end)
    return root


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_reduce_without_runs_never_replaces_the_eight_run_report(tmp_path, monkeypatch):
    # point 2: a root with only the downloads wrote "All 0 runs pass" over the stored eight
    doc, saved = _scratch_doc(tmp_path, monkeypatch)
    (tmp_path / "run").mkdir()
    with pytest.raises(RuntimeError, match="cooler_balance/table1-coarse: missing"):
        b.reduce(tmp_path / "run")
    assert {n: (doc / n).read_bytes() for n in DOC_FILES} == saved
    assert (tmp_path / "run/results.partial.json").is_file()


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_reduce_refuses_smoke_runs_and_keeps_them_apart(tmp_path, monkeypatch):
    # point 2: 30-iteration grids gave accepted runs and a comparison over one-sample windows
    doc, saved = _scratch_doc(tmp_path, monkeypatch)
    root = _bench_root(tmp_path, end=30)
    with pytest.raises(RuntimeError, match="30 iterations, benchmark 4000"):
        b.reduce(root)
    assert {n: (doc / n).read_bytes() for n in DOC_FILES} == saved
    partial = json.loads((root / "results.partial.json").read_text(), parse_constant=pytest.fail)
    assert len(partial["problems"]) == 6 and partial["variants"]["log_load"]["runs"] == {}


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_reduce_accepts_the_benchmark_and_keeps_partial_extensions_as_diagnostics(tmp_path, monkeypatch):
    doc, _ = _scratch_doc(tmp_path, monkeypatch)
    root = _bench_root(tmp_path)
    for g in ("coarse", "medium"):              # as stored: two of three cooler_balance grids extended to 8000
        _bench_case(root, "cooler_balance", g, 8000, folder="cooler_balance-ext", extended_from=4000)
    out = b.reduce(root)
    assert out["status"]["runs"] == 8 and out["status"]["failed_runs"] == 0
    assert out["status"]["comparisons"] == ["cooler_balance", "log_load"]
    entry = out["variants"]["cooler_balance"]
    assert entry["iterations"] == "as DC-07" and sorted(entry["other_runs"]["cooler_balance-ext"]) == ["coarse", "medium"]
    assert entry["runs"]["fine"]["cooler_heat_w"] == pytest.approx(1999.0, rel=1e-9)
    stored = json.loads((doc / "results.json").read_text(), parse_constant=pytest.fail)
    assert stored["cooler_heat_basis"] == b.dc07.HEAT_PAIRED
    assert "mean over the final window of the paired per-iteration products" in (doc / "results.md").read_text()


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
@pytest.mark.parametrize("change, match", [
    # point 3: a cooler_balance set-up (1999 W, 0.3662 m3/s) in the log_load medium slot
    ({"setup_variant": "cooler_balance"}, "not this driver's log_load medium first run"),
    ({"power": 1999.0}, "set-up power 1999.0 W, log_load load 4432.4665 W"),
    ({"flow": 0.36622}, "cooler flow 0.36622 m3/s in 0/U"),
    ({"cells": 551450}, "cells set-up 551450"),
    ({"extended_from": 4000}, "not this driver's log_load medium first run"),
    ({"end": 3000}, "3000 iterations, benchmark 4000"),
])
def test_reduce_refuses_a_run_that_is_not_its_slot(tmp_path, monkeypatch, change, match):
    doc, saved = _scratch_doc(tmp_path, monkeypatch)
    root = _bench_root(tmp_path)
    shutil.rmtree(root / "log_load/table1-medium")
    _bench_case(root, "log_load", "medium", **change)
    with pytest.raises(RuntimeError, match=match):
        b.reduce(root)
    assert {n: (doc / n).read_bytes() for n in DOC_FILES} == saved


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
@pytest.mark.parametrize("ext", [{"extended_from": 30, "end": 8000}, {"extended_from": 4000, "end": 4000},
                                 {"end": 8000}])
def test_reduce_refuses_an_extension_that_does_not_continue_the_benchmark(tmp_path, monkeypatch, ext):
    doc, saved = _scratch_doc(tmp_path, monkeypatch)
    root = _bench_root(tmp_path)
    _bench_case(root, "log_load", "fine", folder="log_load-ext", **ext)
    with pytest.raises(RuntimeError, match="log_load-ext/table1-fine"):
        b.reduce(root)
    assert {n: (doc / n).read_bytes() for n in DOC_FILES} == saved


def _alternate(case, m, t_ret):
    """Point 4: 1.1 m with T + 1 K and 0.9 m with T - 1 K at alternate samples (every 10 iterations)."""
    for func, vals in (("inrowInletFlow", (1.1 * m, 0.9 * m)), ("inrowInletT", (t_ret + 1, t_ret - 1))):
        (case / "postProcessing" / func / "0/surfaceFieldValue.dat").write_text(
            "# Time v\n" + "".join(f"{i} {vals[k % 2]}\n" for k, i in enumerate(EVERY_10)))


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_the_heat_is_the_mean_of_the_paired_products(tmp_path):
    # point 4: the product of the two means gave 4432.4665 W and a comparison; the heat leaving is 2.165 % more
    case, m = _balanced_medium(tmp_path)
    t_ret = TERMS["supply_k"] + TERMS["rise_k"]
    assert (m, t_ret) == (pytest.approx(0.9596174934, rel=1e-9), pytest.approx(298.7388424, abs=1e-7))
    _alternate(case, m, t_ret)
    rec = b.dc07.run_record(case, BASE)
    # mean of 1.1 m (dT + 1) and 0.9 m (dT - 1) = m dT + 0.1 m: 4432.4665 + 95.9617 = 4528.4282 W
    assert rec["cooler_heat_w"] == pytest.approx(TERMS["log_load_w"] + 100 * m, rel=1e-9)
    assert rec["cooler_heat_w"] == pytest.approx(4528.4282, abs=1e-4)
    assert rec["return_mass_flow_kg_s"] == pytest.approx(m) and rec["return_c"] == pytest.approx(t_ret - 273.15)
    out, entry = _evaluate_with_medium(rec)
    failed = entry["comparison_withheld"]["failed_runs"]["log_load-medium, 4000 it"]
    assert failed["failed"] == ["heat balance"] and failed["heat_balance_pct"] == pytest.approx(2.16499, abs=1e-4)
    assert out["status"]["comparisons"] == []


def _restart_split(case, extra_val=None):
    """Point 5: a 4010-iteration case whose 4010 row of every output is in a restart folder 4000."""
    rec = json.loads((case / "case_setup.json").read_text()) | {"iterations": 4010}
    (case / "case_setup.json").write_text(json.dumps(rec))
    (case / "manifest.json").write_text('{"iterations": 4010}')
    sensors = case / "postProcessing/sensors"
    last = (sensors / "0/T").read_text().splitlines()[-1].split()
    (sensors / "4000").mkdir()
    (sensors / "4000/T").write_text("# Time\n" + " ".join(["4010"] + last[1:]) + "\n")
    for func in ("inrowInletFlow", "inrowInletT"):
        rows = (case / "postProcessing" / func / "0/surfaceFieldValue.dat").read_text().splitlines()
        (case / "postProcessing" / func / "4000").mkdir()
        (case / "postProcessing" / func / "4000/surfaceFieldValue.dat").write_text(
            "# Time v\n" + (extra_val or "4010") + " " + rows[-1].split()[1] + "\n")


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_cooler_rows_in_a_restart_folder_are_joined(tmp_path):
    # point 5: only the latest folder was read, so the complete 3020-4010 window read as missing
    case, _ = _balanced_medium(tmp_path)
    _restart_split(case)
    rec = b.dc07.run_record(case, BASE)
    assert rec["cooler_heat_w"] == pytest.approx(4432.4665, abs=1e-4)
    assert rec["return_c"] == pytest.approx(25.5888424, abs=1e-7)
    assert rec["sensor_c"] == pytest.approx([25.0] * 12)
    out, _ = _evaluate_with_medium(rec | {"iterations": 4000})
    assert out["status"]["comparisons"] == ["log_load"]


@pytest.mark.parametrize("restart_rows", [["4000 1.0"], ["3990 1.0", "4010 1.0"]])
def test_restart_folders_that_overlap_are_missing(tmp_path, restart_rows):
    d = tmp_path / "postProcessing/inrowInletFlow"
    (d / "0").mkdir(parents=True)
    (d / "0/surfaceFieldValue.dat").write_text("".join(f"{i} 1.0\n" for i in range(10, 4001, 10)))
    (d / "4000").mkdir()
    (d / "4000/surfaceFieldValue.dat").write_text("\n".join(restart_rows) + "\n")
    assert b.dc07.patch_series(tmp_path, "inrowInletFlow", 4010, 1000) is None
    (d / "4000/surfaceFieldValue.dat").write_text("4010 1.0\n")
    assert b.dc07.patch_value(tmp_path, "inrowInletFlow", 4010, 1000) == 1.0


def test_run_checks_take_numpy_scalars_and_refuse_a_missing_column():
    # unusual inputs: NumPy int32 / float32 are numbers; a key absent altogether is missing data
    acc = OWN["run_acceptance"]
    good = {"cooler_heat_w": np.float32(1990.0), "power_w": np.int32(1999), "return_c": np.float64(25.55)} | {
        "sensor_c": list(np.full(12, 25.0, dtype=np.float32)), "sensor_half_range_k": [np.int32(0)] * 12,
        "sensor_drift_k": [np.float32(0.1)] * 12}
    assert b.run_checks(good, TERMS, acc, 12)["failed"] == []
    for key in ("cooler_heat_w", "power_w", "return_c", "sensor_c"):
        ch = b.run_checks({k: v for k, v in good.items() if k != key}, TERMS, acc, 12)
        assert ch["failed"][0] == "missing data" and key in ch["missing"]
    assert b.run_checks(good | {"power_w": np.bool_(True)}, TERMS, acc, 12)["missing"] == ["power_w"]


def test_json_safe_writes_null_for_nan_and_plain_numbers_for_numpy():
    raw = {"a": float("nan"), "b": [np.float32("inf"), np.int32(4000)], "c": np.array([1.5, np.nan]),
           "d": np.bool_(True), "e": None}
    safe = b.dc07.json_safe(raw)
    assert safe == {"a": None, "b": [None, 4000], "c": [1.5, None], "d": True, "e": None}
    assert type(safe["b"][1]) is int
    json.loads(json.dumps(safe, allow_nan=False))


# ------------------------------------------------------------- review round 8 ---
def _set_cooler(case, m, t_ret):
    for func, val in (("inrowInletFlow", m), ("inrowInletT", t_ret)):
        (case / "postProcessing" / func / "0/surfaceFieldValue.dat").write_text(
            "# Time v\n" + "".join(f"{i} {val}\n" for i in EVERY_10))


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
@pytest.mark.parametrize("units", [list(range(22, 45, 2)), list(range(20, 42, 2)), [str(u) for u in range(20, 43, 2)]])
def test_reduce_and_retable_need_the_configured_units(tmp_path, monkeypatch, units):
    """Point 2: a log with Cabin 22U-44U gave 22U the 20U probe: 37 - 25.057 = 11.943 K, not 0.193 K."""
    doc, saved = _scratch_doc(tmp_path, monkeypatch)
    stored = json.loads(RESULTS.read_text())
    meas = copy.deepcopy(stored["measured"]) | {"unit": units}
    if len(units) != 12:
        meas |= {"mean_c": meas["mean_c"][:len(units)], "std_c": meas["std_c"][:len(units)]}
    monkeypatch.setattr(b.dc07, "sensor_log", lambda _p: meas)
    root = _bench_root(tmp_path)
    with pytest.raises(RuntimeError, match="measured"):
        b.reduce(root)
    assert {n: (doc / n).read_bytes() for n in DOC_FILES} == saved
    (doc / "results.json").write_text(json.dumps(stored | {"measured": meas}))
    with pytest.raises(RuntimeError, match="measured"):
        b.retable()
    assert (doc / "results.md").read_bytes() == saved["results.md"]


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_numpy_integer_units_are_the_configured_units(tmp_path, monkeypatch):
    doc, _ = _scratch_doc(tmp_path, monkeypatch)
    stored = json.loads(RESULTS.read_text())
    meas = copy.deepcopy(stored["measured"])
    meas["unit"] = [np.int32(u) for u in meas["unit"]]
    monkeypatch.setattr(b.dc07, "sensor_log", lambda _p: meas)
    out = b.reduce(_bench_root(tmp_path))
    assert out["measured"]["unit"] == BASE["sensors"]["rack_unit"]
    json.loads((doc / "results.json").read_text(), parse_constant=pytest.fail)


# the reviewer's point-3 run: return 298.83884739888424 K, flow 0.939281280570951 kg/s in log_load medium
T_EDGE, M_EDGE = 298.83884739888424, 0.939281280570951


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_retable_keeps_a_failed_run_failed(tmp_path, monkeypatch):
    """Point 3: 25.688847399 - 25.588842399 = 0.100005 K > 0.1 K, but from 6 figures 0.09997 K passed."""
    doc, _ = _scratch_doc(tmp_path, monkeypatch)
    root = _bench_root(tmp_path)
    _set_cooler(root / "log_load/table1-medium", M_EDGE, T_EDGE)
    heat = BASE["air"]["cp"] * M_EDGE * (T_EDGE - BASE["cooler"]["supply_k"])
    assert heat == pytest.approx(4432.46647, abs=1e-5) and heat == pytest.approx(TERMS["log_load_w"], rel=1e-9)
    out = b.reduce(root)
    ch = out["variants"]["log_load"]["runs"]["medium"]["checks"]
    assert ch["failed"] == ["return"] and ch["return_minus_log_k"] == pytest.approx(0.100005, abs=1e-9)
    assert out["status"]["comparisons"] == ["cooler_balance"] and out["status"]["comparisons_withheld"] == ["log_load"]
    after = {n: (doc / n).read_bytes() for n in ("results.json", "results.md")}
    stored = json.loads(after["results.json"])
    rounded = stored["variants"]["log_load"]["runs"]["medium"]["return_c"]
    assert rounded - (TERMS["supply_k"] - 273.15 + TERMS["rise_k"]) < 0.1   # why recomputing from 6 figures passed it
    again = b.retable()
    assert again["status"] == stored["status"] and "comparison" not in again["variants"]["log_load"]
    assert {n: (doc / n).read_bytes() for n in ("results.json", "results.md")} == after   # the round trip


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_retable_reproduces_the_stored_report(tmp_path, monkeypatch):
    doc, saved = _scratch_doc(tmp_path, monkeypatch)
    b.retable()
    for name in ("results.json", "results.md"):                       # text: Windows writes CRLF
        assert (doc / name).read_text(encoding="utf-8") == saved[name].decode("utf-8")
    assert {n: (doc / n).read_bytes() for n in ("case.yaml", "profiles.png")} == {
        n: saved[n] for n in ("case.yaml", "profiles.png")}


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
@pytest.mark.parametrize("wall", ["drop", float("nan"), -1.0, "1.0", True, None])
def test_reduce_refuses_a_manifest_without_a_wall_time(tmp_path, monkeypatch, wall):
    """Point 4: log_load medium without solver_wall_s raised KeyError after results.json was replaced."""
    doc, saved = _scratch_doc(tmp_path, monkeypatch)
    root = _bench_root(tmp_path)
    path = root / "log_load/table1-medium/manifest.json"
    man = json.loads(path.read_text())
    if wall == "drop":
        man.pop("solver_wall_s")
    else:
        man["solver_wall_s"] = wall
    path.write_text(json.dumps(man))
    with pytest.raises(RuntimeError, match="log_load/table1-medium: manifest has no finite solver_wall_s"):
        b.reduce(root)
    assert {n: (doc / n).read_bytes() for n in DOC_FILES} == saved


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_a_failed_plot_leaves_the_stored_report_alone(tmp_path, monkeypatch):
    doc, saved = _scratch_doc(tmp_path, monkeypatch)
    monkeypatch.setattr(b, "plot", lambda *_a: (_ for _ in ()).throw(OSError("plot failed")))
    with pytest.raises(OSError, match="plot failed"):
        b.reduce(_bench_root(tmp_path))
    assert {n: (doc / n).read_bytes() for n in DOC_FILES} == saved