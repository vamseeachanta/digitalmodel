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


# ------------------------------------------------- resume and extend (no solver) ---
CTRL = "startFrom startTime;\nstartTime 0;\nendTime {end};\nwriteInterval 1000;\npurgeWrite 2;\n"
RANKS = BASE["decomposition"][0] * BASE["decomposition"][1] * BASE["decomposition"][2]
FIELDS = ("T", "U", "p_rgh")
# a field file as OpenFOAM writes it: header, data, end divider
FIELD = "FoamFile\n{\n    version 2.0;\n    class volScalarField;\n}\ninternalField uniform 300;\n\n// " + "*" * 73 + " //\n"


def _checkpoint(case: Path, time: str, ranks=range(RANKS), fields=FIELDS) -> None:
    for i in ranks:
        (case / f"processor{i}" / time).mkdir(parents=True, exist_ok=True)
        for f in fields:
            (case / f"processor{i}" / time / f).write_text(FIELD)


def _stopped_case(case: Path, end: int = 4000, setup: bool = True) -> Path:
    """A stopped DC-07b run: checkpoint at 1000 on every rank, driver probes and other post-processing."""
    (case / "0").mkdir(parents=True)
    for f in FIELDS:
        (case / "0" / f).write_text("initial")
    _checkpoint(case, "1000")
    (case / "system").mkdir(parents=True)
    (case / "system/controlDict").write_text(CTRL.format(end=end))
    rows = "# Time T\n" + "".join(f"{i} 300\n" for i in range(10, 1210, 10))
    for func in ("sensors", "custom"):
        (case / "postProcessing" / func / "0").mkdir(parents=True)
        (case / "postProcessing" / func / "0" / "T").write_text(rows)
        (case / "postProcessing" / func / "1000").mkdir(parents=True)
        (case / "postProcessing" / func / "1000" / "keep").write_text("1010 301\n")
    (case / "postProcessing/sensors/0/backup").write_text("1010 301\n")       # review round 3, point 3
    (case / "postProcessing/sensors/1000/T").write_text("# Time T\n1010 301\n")   # a stopped resume's output
    flow = case / "postProcessing/inrowInletFlow/0"
    flow.mkdir(parents=True)
    (flow / "surfaceFieldValue.dat").write_text("# Time sum(phi)\n" + "".join(f"{i} 0.4\n" for i in range(10, 1210, 10)))
    (flow / "notes.txt").write_text("1010 keep\n")
    (case / "log.buoyantSimpleFoam").write_text("ClockTime = 40 s\n")
    if setup:
        (case / "case_setup.json").write_text(json.dumps({"iterations": end, "mesh": {"cells": 10}}))
    return case


def _snapshot(case: Path) -> dict:
    return {p: p.read_text() for p in case.rglob("*") if p.is_file()} | {"names": sorted(map(str, case.rglob("*")))}


def _no_rmtree(*_a, **_k):
    raise AssertionError("rmtree called")


def test_resume_refuses_a_case_it_did_not_write_and_changes_nothing(tmp_path, monkeypatch):
    case = _stopped_case(tmp_path / "table1-coarse", setup=False)
    before = _snapshot(case)
    monkeypatch.setattr(b.shutil, "rmtree", _no_rmtree)
    with pytest.raises(RuntimeError, match="case_setup.json"):
        b.resume(case)
    assert _snapshot(case) == before


def test_resume_refuses_a_case_whose_end_time_is_not_its_setup(tmp_path, monkeypatch):
    case = _stopped_case(tmp_path / "table1-coarse")
    (case / "case_setup.json").write_text(json.dumps({"iterations": 8000, "mesh": {"cells": 10}}))
    monkeypatch.setattr(b.shutil, "rmtree", _no_rmtree)
    with pytest.raises(RuntimeError, match="endTime"):
        b.resume(case)
    assert "startFrom startTime;" in (case / "system/controlDict").read_text()


def _drop_processor1(case):
    for f in (case / "processor1/1000").iterdir():
        f.unlink()
    (case / "processor1/1000").rmdir()
    (case / "processor1").rmdir()


@pytest.mark.parametrize("damage, match", [
    (_drop_processor1, "processor set"),                                                  # review point 4
    (lambda case: _checkpoint(case, "2000", ranks=[0], fields=("T",)), "different times"),  # partial write
    (lambda case: (case / "processor3/1000/U").unlink(), "lacks fields"),
    (lambda case: _checkpoint(case, "1000", ranks=[RANKS]), "processor set"),               # an extra rank
])
def test_resume_refuses_an_incomplete_checkpoint_and_changes_nothing(tmp_path, monkeypatch, damage, match):
    case = _stopped_case(tmp_path / "table1-coarse")
    damage(case)
    before = _snapshot(case)
    monkeypatch.setattr(b.shutil, "rmtree", _no_rmtree)
    monkeypatch.setattr(b.ht, "solve", lambda *a, **k: pytest.fail("solver launched"))
    with pytest.raises(RuntimeError, match=match):
        b.resume(case)
    assert _snapshot(case) == before


def test_resume_refuses_a_history_that_is_a_link(tmp_path, monkeypatch):
    outside = tmp_path / "outside.dat"
    outside.write_text("# Time T\n1010 301\n")
    case = _stopped_case(tmp_path / "table1-coarse")
    (case / "postProcessing/sensors/0/T").unlink()
    (case / "postProcessing/sensors/0/T").symlink_to(outside)
    monkeypatch.setattr(b.ht, "solve", lambda *a, **k: pytest.fail("solver launched"))
    with pytest.raises(RuntimeError, match="link"):
        b.resume(case)
    assert outside.read_text() == "# Time T\n1010 301\n"
    assert "startFrom startTime;\nstartTime 0;" in (case / "system/controlDict").read_text()


def _fake_foam(monkeypatch, seconds, captured):
    monkeypatch.setattr(b.ht, "foam_env", lambda: {"WM_PROJECT_VERSION": "test"})
    monkeypatch.setattr(b.ht, "sh", lambda *a, **k: 0.0)

    def solve(case, *_):
        step = seconds.pop(0)
        if isinstance(step, Exception):
            (case / "log.buoyantSimpleFoam").write_text("ClockTime = 20 s\n")      # stopped by the job limit
            raise step
        (case / "log.buoyantSimpleFoam").write_text(f"ClockTime = {step} s\n")
        return float(step)

    monkeypatch.setattr(b.ht, "solve", solve)
    monkeypatch.setattr(b.ht, "manifest", lambda case, env, solver, ranks, split, secs, iters, cells:
                        captured.append(secs) or {"solver_wall_s": secs, "iterations": iters})


def test_resume_edits_only_the_driver_histories(tmp_path, monkeypatch):
    case = _stopped_case(tmp_path / "table1-coarse")
    driver = {case / "postProcessing/sensors/0/T", case / "postProcessing/sensors/1000/T",
              case / "postProcessing/inrowInletFlow/0/surfaceFieldValue.dat"}
    others = {p: t for p, t in _snapshot(case).items() if p != "names" and p not in driver
              and "postProcessing" in str(p)}
    captured: list[float] = []
    _fake_foam(monkeypatch, [50], captured)
    b.resume(case)
    # every other file under postProcessing is kept byte for byte (sensors/1000/keep, sensors/0/backup, ...)
    assert {p: p.read_text() for p in others} == others
    assert (case / "postProcessing/sensors/0/backup").read_text() == "1010 301\n"
    assert (case / "postProcessing/sensors/1000/keep").read_text() == "1010 301\n"
    assert not (case / "postProcessing/sensors/1000/T").exists()     # the stopped resume's own output
    kept = (case / "postProcessing/sensors/0/T").read_text().splitlines()
    assert kept[-1] == "1000 300" and len(kept) == 1 + 100           # 20 rows after the checkpoint dropped
    flow = (case / "postProcessing/inrowInletFlow/0/surfaceFieldValue.dat").read_text().splitlines()
    assert flow[-1] == "1000 0.4"
    text = (case / "system/controlDict").read_text()
    assert "startFrom startTime;" in text and "startTime 1000;" in text and "latestTime" not in text
    assert captured == [pytest.approx(40 + 50)]


def test_extension_time_counts_the_first_run_once(tmp_path, monkeypatch):
    # first run: 100 s in its manifest, including a 30 s part stopped and resumed;
    # extension: stopped after 20 s, then resumed for a 50 s final solve: 100 + 20 + 50 = 170 s
    src = tmp_path / "log_load" / "table1-coarse"
    (src / "0").mkdir(parents=True)
    for f in FIELDS:
        (src / "0" / f).write_text("initial")
    (src / "system").mkdir(parents=True)
    (src / "system/controlDict").write_text(CTRL.format(end=4000))
    (src / "case_setup.json").write_text(json.dumps(
        {"iterations": 4000, "mesh": {"cells": 10}, "writer": b.dc07.SETUP_WRITER, "grid": "coarse"}
        | b.identity("log_load")))
    (src / "manifest.json").write_text(json.dumps({"iterations": 4000, "solver_wall_s": 100.0}))
    (src / "log.buoyantSimpleFoam").write_text("ClockTime = 70 s\n")
    (src / "log.buoyantSimpleFoam.part1").write_text("ClockTime = 30 s\n")
    captured: list[float] = []
    _fake_foam(monkeypatch, [RuntimeError("time limit"), 50], captured)
    with pytest.raises(RuntimeError, match="time limit"):
        b.extend(tmp_path, "log_load", "coarse", 8000)
    dst = tmp_path / "log_load-ext" / "table1-coarse"
    _checkpoint(dst, "5000")
    b.resume(dst)
    assert captured == [pytest.approx(170.0)]                        # not 100 + 30 + 20 + 50 = 200
    assert (dst / "log.buoyantSimpleFoam.first.part1").is_file()     # inherited, not one of its own parts
    assert (src / "log.buoyantSimpleFoam.part1").is_file()           # the first run is not touched


# ------------------------------------------------------------- review round 4 ---
def _cut_u(case):                       # point 4: one byte, then a field cut short before its end divider
    (case / "processor3/1000/U").write_text("x")


def _truncated_u(case):
    (case / "processor3/1000/U").write_text(FIELD[: len(FIELD) // 2])


@pytest.mark.parametrize("damage", [_cut_u, _truncated_u])
def test_resume_refuses_a_cut_checkpoint_field_before_editing_any_history(tmp_path, monkeypatch, damage):
    case = _stopped_case(tmp_path / "table1-coarse")
    damage(case)
    before = _snapshot(case)
    monkeypatch.setattr(b.ht, "foam_env", lambda: {})
    monkeypatch.setattr(b.ht, "solve", lambda *a, **k: pytest.fail("solver launched"))
    with pytest.raises(RuntimeError, match="end divider"):
        b.resume(case)
    assert _snapshot(case) == before           # sensors/0/T keeps 120 rows, sensors/1000/T and the log stay


def test_a_failed_restart_puts_the_histories_and_control_dict_back(tmp_path, monkeypatch):
    case = _stopped_case(tmp_path / "table1-coarse")
    before = _snapshot(case)
    monkeypatch.setattr(b.ht, "foam_env", lambda: {})

    def solve(*_a, **_k):
        raise RuntimeError("solver refused the checkpoint")

    monkeypatch.setattr(b.ht, "solve", solve)
    with pytest.raises(RuntimeError, match="refused"):
        b.resume(case)
    assert _snapshot(case) == before


def test_resume_refuses_a_control_dict_that_links_outside_the_case(tmp_path, monkeypatch):
    # point 5: system/controlDict linked to a file outside the case is never written
    case = _stopped_case(tmp_path / "table1-coarse")
    outside = tmp_path / "outside_controlDict"
    (case / "system/controlDict").rename(outside)
    (case / "system/controlDict").symlink_to(outside)
    text = outside.read_text()
    monkeypatch.setattr(b.ht, "foam_env", lambda: {})
    monkeypatch.setattr(b.ht, "solve", lambda *a, **k: pytest.fail("solver launched"))
    with pytest.raises(RuntimeError, match="controlDict"):
        b.resume(case)
    assert outside.read_text() == text and "startTime 0;" in text


def test_resume_refuses_a_system_folder_that_is_a_link(tmp_path, monkeypatch):
    case = _stopped_case(tmp_path / "table1-coarse")
    outside = tmp_path / "outside_system"
    (case / "system").rename(outside)
    (case / "system").symlink_to(outside)
    monkeypatch.setattr(b.ht, "solve", lambda *a, **k: pytest.fail("solver launched"))
    with pytest.raises(RuntimeError, match="controlDict"):
        b.resume(case)
    assert "startTime 0;" in (outside / "controlDict").read_text()


class _Removed(Exception):
    pass


def _record_rmtree(path, *a, **k):
    raise _Removed(path)


def _ext_root(tmp_path, dst_setup: dict) -> Path:
    """Point 3: a finished first run and a folder at the extension's destination."""
    src = tmp_path / "log_load" / "table1-coarse"
    src.mkdir(parents=True)
    (src / "manifest.json").write_text("{}")
    own = {"iterations": 4000, "mesh": {"cells": 10}, "writer": b.dc07.SETUP_WRITER, "grid": "coarse"}
    (src / "case_setup.json").write_text(json.dumps(own | b.identity("log_load")))
    dst = tmp_path / "log_load-ext" / "table1-coarse"
    dst.mkdir(parents=True)
    (dst / "keep").write_text("unrelated")
    (dst / "case_setup.json").write_text(json.dumps(dst_setup))
    return dst


@pytest.mark.parametrize("dst_setup", [{}, {"writer": "dc07_data_centre.py setup", "grid": "coarse"},
                                       {"writer": "dc07_data_centre.py setup", "grid": "coarse", "variant": "table1",
                                        "dc07b_variant": "cooler_balance", "extended_from": 4000}])
def test_extend_refuses_a_destination_that_is_not_its_own_extension(tmp_path, monkeypatch, dst_setup):
    dst = _ext_root(tmp_path, dst_setup)
    monkeypatch.setattr(b.shutil, "rmtree", _record_rmtree)
    with pytest.raises(RuntimeError, match="remove it by hand"):
        b.extend(tmp_path, "log_load", "coarse", 8000)
    assert (dst / "keep").read_text() == "unrelated"


def test_extend_replaces_its_own_extension(tmp_path, monkeypatch):
    dst = _ext_root(tmp_path, {"writer": b.dc07.SETUP_WRITER, "grid": "coarse", "extended_from": 4000}
                    | b.identity("log_load"))
    monkeypatch.setattr(b.shutil, "rmtree", _record_rmtree)
    with pytest.raises(_Removed) as hit:
        b.extend(tmp_path, "log_load", "coarse", 8000)
    assert hit.value.args[0] == dst


def test_extend_refuses_a_first_run_it_did_not_write(tmp_path, monkeypatch):
    dst = _ext_root(tmp_path, {})
    (tmp_path / "log_load/table1-coarse/case_setup.json").write_text("{}")
    monkeypatch.setattr(b.shutil, "rmtree", _record_rmtree)
    with pytest.raises(RuntimeError, match="not this script's log_load coarse run"):
        b.extend(tmp_path, "log_load", "coarse", 8000)
    assert (dst / "keep").is_file()


def test_window_stats_never_average_the_unset_marker():
    # point 2: a probe reporting -1e300 (OpenFOAM's -VGREAT) every ten iterations through 4000
    it = np.arange(10, 4010, 10, dtype=float)
    temps = np.column_stack([np.full(it.size, -1e300), np.full(it.size, 25.0)])
    st = b.dc07.window_stats(it, temps, 1000)
    assert all(np.isnan(st[k][0]) for k in ("mean", "half_range", "drift"))
    assert st["mean"][1] == 25.0 and st["drift"][1] == 0.0
    temps[::7, 1] = -1e300                     # an unset sample now and then in a real probe
    assert np.isnan(b.dc07.window_stats(it, temps, 1000)["mean"][1])
