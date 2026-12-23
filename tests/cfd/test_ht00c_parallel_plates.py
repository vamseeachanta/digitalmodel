"""HT-00c parallel plates and plate-fin heat sink: correlations, post-processing, stored record.

No solver runs here. The fixtures are the final output of two real OpenFOAM v2606 runs:
the coarse plate channel at Ra* = 50 (fields C, V, T and the outlet function objects) and
the coarse heat-sink unit cell at s = 7.5 mm (function-object histories, last 500 iterations).
"""
from __future__ import annotations

import copy
import importlib
import json
import math
import shutil
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
m = importlib.import_module("ht00c_parallel_plates")
FIX = Path(__file__).parent / "fixtures"


def test_correlation_limits():
    # fully developed limit Ra*/24, isolated plate limit 0.59 Ra*^(1/4) (BCR: 1/sqrt(2.873))
    assert m.elenbaas(0.01) == pytest.approx(0.01 / 24, rel=1e-6)
    assert m.bar_cohen_rohsenow(1e-3) == pytest.approx(1e-3 / 24, rel=1e-3)
    assert m.bar_cohen_rohsenow(1e8) == pytest.approx(1e2 / math.sqrt(2.873), rel=1e-3)
    assert m.elenbaas(1e8) == pytest.approx(1e8**0.25 / 24 * 35**0.75, rel=1e-3)


def test_bar_cohen_rohsenow_optimum_is_2_714():
    opt = m.optimum(m.bar_cohen_rohsenow)
    assert opt["b_p14"] == pytest.approx(2.714, abs=0.003)
    assert opt["nu"] == pytest.approx(1.31, abs=0.005)
    # thick fins push the optimum to wider gaps
    assert m.optimum(m.bar_cohen_rohsenow, 0.5)["b_p14"] > opt["b_p14"]


def test_wall_gradient_is_exact_for_a_parabola():
    t = lambda d: 2.0 - 3.0 * d + 5.0 * d**2  # noqa: E731
    d1, d2 = np.array([0.01, 0.2]), np.array([0.035, 0.5])
    assert np.allclose(m.wall_gradient(t(0.0), d1, t(d1), d2, t(d2)), -3.0)


def test_entry_block_matches_first_plate_cell():
    ratio = m.entry_grading(0.1, 60, 4.0, 0.03, 15)
    last = m.geometric_first(0.03, 15, ratio) * ratio
    assert last == pytest.approx(m.geometric_first(0.1, 60, 4.0), rel=1e-9)


def test_parabola_peak():
    x = [0.0, 1.0, 2.0, 3.0]
    assert m.parabola_peak(x, [-(v - 1.3) ** 2 for v in x])[0] == pytest.approx(1.3)
    assert m.parabola_peak(x, [0.0, 1.0, 2.0, 3.0]) is None


def test_plate_reduction_on_the_stored_run():
    out = m.reduce_plate_case(FIX / "ht00c_plates_ra50_coarse")
    assert out["cells"] == 900 and out["ra_star"] == 50
    assert out["Nu_b"] == pytest.approx(1.1842, abs=2e-4)             # results.md, coarse
    assert abs(out["heat_balance_pct"]) < 1.0                         # plate heat = heat carried out
    assert out["Nu_b"] == pytest.approx(m.elenbaas(50), rel=0.1)


def test_sink_reduction_on_the_stored_run():
    out = m.reduce_sink_case(FIX / "ht00c_sink_s7.5_coarse")
    assert out["fin_area_m2"] == pytest.approx(0.05 * 0.02 + 0.0005 * 0.05 + 0.0005 * 0.02, rel=1e-6)
    assert out["Nu_b_fin"] == pytest.approx(1.1784, abs=2e-4)          # results.md, coarse
    assert 0.99 < out["fin_efficiency"] < 1.0
    assert abs(out["heat_balance_pct"]) < 1.0 and out["drift_pct"] < 0.01
    assert out["Ra_star_fin"] == pytest.approx(54.7, abs=0.1)


def test_stored_record_matches_its_claims():
    res = json.loads((ROOT / "docs/domains/cfd/runs/ht-00c-parallel-plates/results.json").read_text())
    rows = res["plates"]["comparison"]["rows"]
    assert len(rows) == 14
    assert all(abs(r["diff_elenbaas_pct"]) < 13 and abs(r["diff_bcr_pct"]) < 10 for r in rows.values())
    assert all(r["u_num_pct"] < 1 for r in rows.values())
    opt = res["plates"]["comparison"]["optimum"]["cfd"]
    assert opt["b_p14"] == pytest.approx(2.93, abs=0.01)
    sink = res["sink"]["comparison"]
    assert sink["optimum"]["cfd_fins"]["spacing_mm"] == pytest.approx(7.62, abs=0.02)
    assert sink["grid_study"]["gci"]["Nu_b_fin"]["uncertainty_pct"] < 1
    assert all(r["manifest"]["solver_wall_s"] < 900 for g in res["plates"]["runs"].values() for r in g.values())
    assert all(r["manifest"]["solver_wall_s"] < 900 for g in res["sink"]["runs"].values() for r in g.values())


# ------------------------------------------------------- review round 1 (22 Dec) ---
RESULTS = ROOT / "docs/domains/cfd/runs/ht-00c-parallel-plates"


def _stored():
    return json.loads((RESULTS / "results.json").read_text())


def _sink_main(monkeypatch, tmp_path, *argv):
    jobs = []
    monkeypatch.setattr(m.ht, "foam_env", lambda: {})
    monkeypatch.setattr(m, "run_pool", lambda js, workers: jobs.extend(tuple(j[-2:]) for j in js))
    monkeypatch.setattr(sys, "argv", ["ht00c", "sink", "--root", str(tmp_path), *argv])
    m.main()
    return jobs


def test_filtered_sink_run_builds_only_the_named_pair(monkeypatch, tmp_path):
    # review point 1: --spacing 5 --grid fine used to rebuild (and erase) s7.5mm_fine instead
    assert _sink_main(monkeypatch, tmp_path, "--spacing", "5", "--grid", "fine") == [(5.0, "fine")]
    assert _sink_main(monkeypatch, tmp_path, "--spacing", "5") == [(5.0, "medium")]


def test_default_sink_sweep_keeps_the_grid_study(monkeypatch, tmp_path):
    jobs = _sink_main(monkeypatch, tmp_path)
    assert (7.5, "coarse") in jobs and (7.5, "fine") in jobs and len(jobs) == 7
    assert m.sink_jobs(m.load()["sink"], None, ["fine"]) == [(7.5, "fine")]


def test_project_screen_uses_the_correlation_as_common_denominator():
    # review point 2: GCI (relative to the simulation) is rescaled to the correlation before combining
    cfg, res = m.load(), _stored()
    row = m.compare_plates(cfg, res["plates"]["runs"])["rows"]["20"]
    u_num, fine, el = row["u_num_pct"], row["Nu_fine"], row["elenbaas"]
    assert row["screen_band_elenbaas_pct"] == pytest.approx(math.hypot(u_num * fine / el, 10.0), rel=1e-12)
    assert row["diff_elenbaas_pct"] == pytest.approx(-12.306, abs=1e-3)
    assert row["screen_band_elenbaas_pct"] == pytest.approx(10.003, abs=1e-3)
    assert row["inside_screen_elenbaas"] is False and row["inside_screen_bcr"] is True
    assert "u_val_pct" not in row and "within_u_val_elenbaas" not in row
    readme = (RESULTS / "README.md").read_text()
    assert "within their spread" not in readme and "V&V 20 band" not in readme


def test_incomplete_runs_get_no_verdict_grid_study_or_peak():
    # review point 3: a non-converged plate run and a 500-step sink run must not earn a "yes"
    cfg, res = m.load(), _stored()
    plates, sink = copy.deepcopy(res["plates"]["runs"]), copy.deepcopy(res["sink"]["runs"])
    plates["20"]["fine"]["manifest"] |= {"converged": False, "stopped_at_time_limit": True}
    sink["7.5"]["fine"]["manifest"] |= {"iterations": 500, "stopped_at_time_limit": True}
    cp, cs = m.compare_plates(cfg, plates), m.compare_sink(cfg, sink)
    row = cp["rows"]["20"]
    assert row["complete"] is False and "inside_screen_elenbaas" not in row and "gci" not in row
    assert "cfd" not in cp["optimum"] and "suppressed" in cp["optimum"]
    assert "suppressed" in cs["grid_study"] and "inside_screen_elenbaas" not in cs["grid_study"]
    md = m.markdown(cfg, plates, sink, cp, cs)
    assert "**incomplete**: 500 of 4000 iterations (12.5 % of target), stopped at time limit" in md
    assert "**incomplete**: stopped at time limit" in md and "fixed count" not in md
    assert "Table E. Heat-sink grid study at s = 7.5 mm: not evaluated" in md
    # an incomplete sweep run suppresses the fitted heat-sink optimum
    sink["10"]["medium"]["manifest"]["iterations"] = 500
    o = m.compare_sink(cfg, sink)["optimum"]
    assert "cfd_fins" not in o and "suppressed" in o


def test_stored_runs_are_complete_and_keep_their_verdicts():
    cfg, res = m.load(), _stored()
    assert all(m.plate_complete(r) for g in res["plates"]["runs"].values() for r in g.values())
    assert all(m.sink_complete(r, cfg["sink"]) for g in res["sink"]["runs"].values() for r in g.values())
    rows = res["plates"]["comparison"]["rows"]
    assert sum(r["inside_screen_elenbaas"] for r in rows.values()) == 12
    assert sum(r["inside_screen_bcr"] for r in rows.values()) == 14


def _sink_fixture(tmp_path, **setup):
    case = tmp_path / "s7.5mm_coarse"
    shutil.copytree(FIX / "ht00c_sink_s7.5_coarse", case)
    s = json.loads((case / "case_setup.json").read_text())
    for key, value in setup.items():
        if value is None:
            s.pop(key)
        else:
            s[key] = value
    (case / "case_setup.json").write_text(json.dumps(s))
    return case


def test_sink_reduction_uses_the_run_gravity(tmp_path):
    # review point 4: the reduction hardcoded 9.81; at half gravity Ra* must halve
    full = m.reduce_sink_case(FIX / "ht00c_sink_s7.5_coarse")
    half = m.reduce_sink_case(_sink_fixture(tmp_path, gravity=4.905))
    assert full["Ra_star_fin"] == pytest.approx(54.68351, rel=1e-6)
    assert half["Ra_star_fin"] == pytest.approx(27.34175, rel=1e-6)
    assert half["Ra_star_base"] == pytest.approx(full["Ra_star_base"] / 2, rel=1e-12)
    assert half["gravity"] == 4.905


def test_sink_runs_without_or_with_other_gravity_are_rejected(tmp_path):
    with pytest.raises(ValueError, match="gravity"):
        m.reduce_sink_case(_sink_fixture(tmp_path, gravity=None))
    cfg, res = m.load(), _stored()
    sink = copy.deepcopy(res["sink"]["runs"])
    sink["7.5"]["coarse"]["gravity"] = 4.905
    with pytest.raises(ValueError, match="differs from case.yaml"):
        m.compare_sink(cfg, sink)
    assert m.sink_reference(cfg, 7.5, 4.905)["Ra_star_base_reference"] == pytest.approx(
        m.sink_reference(cfg, 7.5)["Ra_star_base_reference"] / 2, rel=1e-12)


def test_sink_reduction_reports_the_inflow_split():
    # review point 5: 3.4094761376e-6 / (3.4094761376e-6 + 1.8909727593e-6) = 64.32429 %
    out = m.reduce_sink_case(FIX / "ht00c_sink_s7.5_coarse")
    assert out["front_inflow_pct"] == pytest.approx(64.32429, abs=1e-5)
    assert out["net_flow_kg_s"]["front"] == pytest.approx(-3.4094761376e-6, rel=1e-10)
    readme = (RESULTS / "README.md").read_text()
    assert "62 %" not in readme and "64.3 %" in readme


# ------------------------------------------------------- review round 3 (22 Dec) ---
def test_empty_or_colliding_filters_are_refused(monkeypatch, tmp_path):
    # point 1: an empty --spacing (an empty shell list) used to expand to the default, [(7.5, "fine")]
    for argv in (("--spacing", "--grid", "fine"), ("--spacing", "5", "--grid"),
                 ("--spacing", "7.500001", "--grid", "fine"),     # :g gives s7.5mm_fine, the 7.5 mm case
                 ("--spacing", "5", "5")):
        with pytest.raises(SystemExit):
            _sink_main(monkeypatch, tmp_path, *argv)
    p = m.load()["plates"]
    for ras, grids in (([], None), ([50], []), ([50.0000001], None), ([50, 50], ["fine"]), ([50], ["huge"])):
        with pytest.raises(SystemExit):
            m.plate_jobs(p, ras, grids)
    assert m.plate_jobs(p, [50], ["fine"]) == [(50, "fine")]
    assert len(m.plate_jobs(p, None, None)) == 42


@pytest.mark.parametrize("part", ["sink", "plates"])
def test_rebuild_never_deletes_a_folder_holding_another_case(tmp_path, part):
    # point 1: the shared ht.fresh deletes any folder with a case_setup.json; the job checks it first
    cfg = m.load()
    if part == "sink":
        case = m.sink_case(tmp_path, 7.5, "fine")
        saved = {"part": "sink", "spacing_mm": 7.5, "grid": "fine"}
        run = lambda: m.run_sink(tmp_path, cfg["sink"], {}, 7.500001, "fine")  # noqa: E731
    else:
        case = m.plate_case(tmp_path, 50, "fine")
        saved = {"part": "plates", "ra_star": 50, "grid": "fine"}
        run = lambda: m.run_plate(tmp_path, cfg["plates"], {}, 50.0000001, "fine")  # noqa: E731
    case.mkdir(parents=True)
    (case / "case_setup.json").write_text(json.dumps(saved))
    (case / "result").write_text("kept")
    with pytest.raises(RuntimeError, match="holds another case"):
        run()
    assert (case / "result").read_text() == "kept"


def _doc_copy(monkeypatch, tmp_path):
    doc = tmp_path / "doc"
    shutil.copytree(RESULTS, doc)
    monkeypatch.setattr(m, "DOC", doc)
    return doc, {f: (doc / f).read_bytes() for f in ("results.json", "results.md")}


def test_empty_or_partial_reduction_leaves_the_record(monkeypatch, tmp_path):
    # point 2: reduce() on an empty raw root replaced the 49-run results.json with 193 bytes
    doc, before = _doc_copy(monkeypatch, tmp_path)
    cfg = m.load()
    empty = tmp_path / "raw_empty"
    empty.mkdir()
    with pytest.raises(SystemExit, match="nothing reduced"):
        m.reduce(empty, cfg)
    # a root with one of the 49 runs: the reduction goes beside the raw runs, not over the record
    raw = tmp_path / "raw_one"
    case = raw / "sink" / "s7.5mm_coarse"
    shutil.copytree(FIX / "ht00c_sink_s7.5_coarse", case)
    (case / "manifest.json").write_text(json.dumps(_stored()["sink"]["runs"]["7.5"]["coarse"]["manifest"]))
    m.reduce(raw, cfg)
    assert {f: (doc / f).read_bytes() for f in before} == before
    part = json.loads((raw / "results.partial.json").read_text())
    assert list(part["sink"]["runs"]) == ["7.5"] and part["plates"]["runs"] == {}
    assert (raw / "results.partial.md").is_file()


def test_recorded_iteration_target_is_enforced():
    # point 3: a run recorded with a 4000 target that stopped at 500 passed once case.yaml said 500
    cfg, res = m.load(), _stored()
    cfg["sink"]["iterations"] = 500
    sink = copy.deepcopy(res["sink"]["runs"])
    sink["7.5"]["fine"]["manifest"] |= {"iterations": 500, "iterations_required": 4000,
                                       "stopped_at_time_limit": False}
    cs = m.compare_sink(cfg, sink)
    assert "suppressed" in cs["grid_study"] and "inside_screen_elenbaas" not in cs["grid_study"]
    md = m.markdown(cfg, res["plates"]["runs"], sink, m.compare_plates(cfg, res["plates"]["runs"]), cs)
    assert "**incomplete**: 500 of 4000 iterations (12.5 % of target)" in md   # 500 / 4000 = 12.5 %
    assert "500 of 500 iterations" not in md
    # the seven stored runs predate iterations_required; case.yaml's 4000 applies to them
    assert all("iterations_required" not in r["manifest"] for g in res["sink"]["runs"].values() for r in g.values())
    assert m.sink_target(res["sink"]["runs"]["7.5"]["fine"], m.load()["sink"]) == 4000


def test_runs_of_another_physical_case_are_rejected():
    # point 4: t_base 310 -> 320 K turned -8.3 % into -65.19 % without a new solve
    cfg, res = m.load(), _stored()
    m.compare_sink(cfg, res["sink"]["runs"])                     # the stored runs are the case of case.yaml
    for key, value in (("t_base_k", 320.0), ("fin_length_m", 0.03), ("fin_thickness_m", 0.002),
                       ("t_ambient_k", 295.0)):
        other = copy.deepcopy(cfg)
        other["sink"][key] = value
        with pytest.raises(ValueError, match="differ"):
            m.compare_sink(other, res["sink"]["runs"])


def test_new_reductions_carry_their_reference_inputs():
    cfg = m.load()
    out = m.reduce_sink_case(FIX / "ht00c_sink_s7.5_coarse")
    assert out["reference_inputs"]["t_base_k"] == 310.0 and out["reference_inputs"]["air"] == cfg["sink"]["air"]
    runs = {"7.5": {"coarse": out}}
    m.compare_sink(cfg, runs)
    other = copy.deepcopy(cfg)
    other["sink"]["air"] = {**cfg["sink"]["air"], "k": 0.03}
    with pytest.raises(ValueError, match="differ"):
        m.compare_sink(other, runs)


def test_readme_states_differences_and_hypotheses_only():
    # point 5: fins-only optimum 7.618282531 / 7.431174099 - 1 = +2.518 %, not "within 2.5 %"
    readme = (RESULTS / "README.md").read_text()
    assert "within 2.5 %" not in readme and "about 2.5 %" in readme
    assert "lies between" not in readme and "at a time" not in readme
    assert "side-inflow effect seen" not in readme


# ------------------------------------------------------- review round 4 (22 Dec) ---
@pytest.mark.parametrize("argv", [("sink", "--ra", "5", "--grid", "fine"), ("plates", "--spacing", "5", "--grid", "fine"),
                                  ("reduce", "--grid", "fine"), ("report", "--ra", "5")])
def test_a_filter_for_the_other_part_is_refused(monkeypatch, tmp_path, argv):
    # point 1: "sink --ra 5 --grid fine" queued [(7.5, "fine")], "plates --spacing 5 --grid fine" all 14
    jobs = []
    monkeypatch.setattr(m.ht, "foam_env", lambda: {})
    monkeypatch.setattr(m, "run_pool", lambda js, workers: jobs.extend(js))
    monkeypatch.setattr(sys, "argv", ["ht00c", *argv, "--root", str(tmp_path / "root")])
    with pytest.raises(SystemExit) as e:
        m.main()
    assert e.value.code == 2 and jobs == [] and not (tmp_path / "root").exists()


def test_all_keeps_both_filters_and_unknown_grids_are_refused(monkeypatch, tmp_path):
    jobs = []
    monkeypatch.setattr(m.ht, "foam_env", lambda: {})
    monkeypatch.setattr(m, "run_pool", lambda js, workers: jobs.extend(tuple(j[-2:]) for j in js))
    monkeypatch.setattr(m, "reduce", lambda root, cfg: ({"rows": {}}, {}))
    monkeypatch.setattr(sys, "argv", ["ht00c", "all", "--ra", "5", "--spacing", "5", "--grid", "fine",
                                      "--root", str(tmp_path)])
    m.main()
    assert jobs == [(5.0, "fine"), (5.0, "fine")]          # one plate case, one sink case
    k = m.load()["sink"]
    for grids in (["unknown"], ["fine", "unknown"]):        # sink_jobs(k, None, ["unknown"]) returned []
        with pytest.raises(SystemExit, match="unknown sink grid"):
            m.sink_jobs(k, None, grids)
    k["spacings_mm"] = [3.5, 5.0000001]                     # a case.yaml value is checked too
    with pytest.raises(SystemExit, match="more digits"):
        m.sink_jobs(k, None, None)


def _reversed_grids(cfg):
    for part in ("plates", "sink"):
        cfg[part]["grids"] = dict(reversed(list(cfg[part]["grids"].items())))
    return cfg


def test_yaml_grid_order_does_not_change_the_fine_result():
    # point 2: reversed keys made coarse Nu 1.17836 the "fine" one (-10.17074 % instead of -10.59481 %)
    res = _stored()
    plates, sink = res["plates"]["runs"], res["sink"]["runs"]
    cfg, rev = m.load(), _reversed_grids(m.load())
    for c in (cfg, rev):
        c["correlations"]["assumed_correlation_uncertainty_pct"] = 10.3
    gs, gr = m.compare_sink(cfg, sink)["grid_study"], m.compare_sink(rev, sink)["grid_study"]
    assert gr["Nu_fine"] == gs["Nu_fine"] == sink["7.5"]["fine"]["Nu_b_fin"]
    assert gr["diff_bcr_pct"] == pytest.approx(-10.59481, abs=1e-5)
    assert gr["inside_screen_bcr"] is gs["inside_screen_bcr"] is False    # 10.59481 > band 10.30093
    rows, rows_rev = m.compare_plates(cfg, plates)["rows"], m.compare_plates(rev, plates)["rows"]
    assert rows_rev["2"]["Nu_fine"] == rows["2"]["Nu_fine"] == plates["2"]["fine"]["Nu_b"]
    assert m.markdown(rev, plates, sink, m.compare_plates(rev, plates), m.compare_sink(rev, sink)) == \
        m.markdown(cfg, plates, sink, m.compare_plates(cfg, plates), m.compare_sink(cfg, sink))


def test_grid_names_and_refinement_are_checked():
    cfg, res = m.load(), _stored()
    cfg["sink"]["grids"] = {"coarse": 1.0, "medium": 1.4, "finest": 1.96}
    with pytest.raises(ValueError, match="grids must be exactly"):
        m.compare_sink(cfg, res["sink"]["runs"])
    sink = copy.deepcopy(res["sink"]["runs"])
    sink["7.5"]["fine"]["cells"], sink["7.5"]["coarse"]["cells"] = sink["7.5"]["coarse"]["cells"], sink["7.5"]["fine"]["cells"]
    with pytest.raises(ValueError, match="do not increase"):
        m.compare_sink(m.load(), sink)


def test_legacy_sink_runs_are_bound_to_their_original_inputs():
    # point 3: k and cp both doubled keep k/cp, so Ra*, area and pitch pass, but the BCR heat doubles
    # (10.860219 -> 21.720437 W/m) and the stored 9.95631 W/m read -54.16156 % instead of -8.32312 %
    cfg, res = m.load(), _stored()
    runs = res["sink"]["runs"]
    assert all("reference_inputs" not in r for g in runs.values() for r in g.values())
    assert m.compare_sink(cfg, runs)["sweep"]["7.5"]["diff_q_fins_bcr_pct"] == pytest.approx(-8.32312, abs=1e-5)
    assert {q: cfg["sink"][q] for q in m.REFERENCE_INPUTS} == m.LEGACY_SINK_INPUTS
    cfg["sink"]["air"] = {**cfg["sink"]["air"], "k": 2 * 0.0263, "cp": 2 * 1007.0}
    with pytest.raises(ValueError, match="differ from case.yaml"):
        m.compare_sink(cfg, runs)


def test_reduction_writes_where_doc_points(monkeypatch, tmp_path):
    # round 3 note: write_results bound DOC as a default at import, so patching DOC did not redirect it
    doc, before = _doc_copy(monkeypatch, tmp_path)
    m.report(m.load())
    assert {f: (doc / f).read_bytes() for f in before} == before
    assert (RESULTS / "results.json").read_bytes() == before["results.json"]
    monkeypatch.setattr(m, "markdown", lambda *a: "redirected")
    m.report(m.load())
    assert (doc / "results.md").read_text() == "redirected" and (RESULTS / "results.md").read_text() != "redirected"


# ------------------------------------------------------- review round 5 (22 Dec) ---
def test_optimum_does_not_depend_on_the_order_of_the_ra_star_runs():
    # point 1: reversed keys gave 35.30143 % for both references; in increasing ln Ra* the curve
    # gives 98.89545 % (BCR) and 97.43191 % (Elenbaas); moving "50" to the end moved 2.927116
    cfg, p = m.load(), _stored()["plates"]["runs"]
    ref = m.compare_plates(cfg, p)["optimum"]
    assert ref["cfd"]["b_p14"] == pytest.approx(2.927116, abs=1e-6)
    at = ref["heat_at_reference_optimum_pct"]
    assert 100 + at["bar_cohen_rohsenow"] == pytest.approx(98.89545, abs=1e-5)
    assert 100 + at["elenbaas"] == pytest.approx(97.43191, abs=1e-5)
    rest = {k: v for k, v in p.items() if k != "50"}
    for order in (dict(reversed(list(p.items()))), {**rest, "50": p["50"]}):
        assert m.compare_plates(cfg, order)["optimum"] == ref
        assert list(m.compare_plates(cfg, order)["rows"]) == list(p)


def test_reference_optimum_outside_the_sampled_range_is_unavailable():
    # point 1: with Ra* 50, 70, 100 only, Elenbaas peaks at Ra* 45.88809 below the first sample;
    # np.interp clamped it to the Ra* 50 value (98.53609 %)
    cfg, p = m.load(), _stored()["plates"]["runs"]
    part = {k: p[k] for k in ("50", "70", "100")}
    cp = m.compare_plates(cfg, part)
    assert cp["optimum"]["correlations"]["elenbaas"]["ra_star"] == pytest.approx(45.88809, abs=1e-5)
    at = cp["optimum"]["heat_at_reference_optimum_pct"]
    assert at["elenbaas"] is None and at["bar_cohen_rohsenow"] is not None
    md = m.markdown(cfg, part, {}, cp, {})
    assert "unavailable (outside sampled Ra*)" in md and "98.5 %" not in md


@pytest.mark.parametrize("path, value", [(("fin", "k"), 20.0), (("front_gap_m",), 0.02),
                                         (("entry_length_m",), 0.03)])
def test_a_grid_study_with_mixed_setups_is_refused(tmp_path, path, value):
    # point 2: fin k 200 -> 20 on the coarse grid only still gave 0.155079 % GCI and "yes"
    case = tmp_path / "s7.5mm_coarse"
    shutil.copytree(FIX / "ht00c_sink_s7.5_coarse", case)
    setup = json.loads((case / "case_setup.json").read_text())
    node = setup
    for q in path[:-1]:
        node = node[q]
    node[path[-1]] = value
    (case / "case_setup.json").write_text(json.dumps(setup))
    stored = _stored()
    old = stored["sink"]["runs"]["7.5"]["coarse"]
    row = m.reduce_sink_case(case) | {"cells": old["cells"], "manifest": old["manifest"]}
    runs = copy.deepcopy(stored["sink"]["runs"])
    runs["7.5"]["coarse"] = row
    with pytest.raises(ValueError, match="differ from case.yaml"):
        m.compare_sink(m.load(), runs)
    # the unchanged fixture with the same stored history is accepted
    row = m.reduce_sink_case(FIX / "ht00c_sink_s7.5_coarse") | {"cells": old["cells"], "manifest": old["manifest"]}
    runs["7.5"]["coarse"] = row
    assert "gci" in m.compare_sink(m.load(), runs)["grid_study"]


# ------------------------------------------------------------------- review round 6 (22 Dec) ---
def test_a_run_filed_under_another_ra_star_or_spacing_is_refused():
    # point 1: the Ra* 10 coarse run filed as Ra* 20 coarse turned Elenbaas "no" into "yes" at
    # -12.30598 %: 3 x (0.634974 - 0.363495) / 0.633305 = 128.60107 % widened the band to 113.21794 %
    cfg, res = m.load(), _stored()
    plates = copy.deepcopy(res["plates"]["runs"])
    plates["20"]["coarse"] = plates["10"]["coarse"]
    with pytest.raises(ValueError, match="does not belong"):
        m.compare_plates(cfg, plates)
    # swapping the 5 and 7.5 mm medium runs turned BCR "no" into "yes" at -10.59481 %
    # (3 x (1.17836 - 0.447312) / 1.17281 = 186.99909 %, band 167.48569 %)
    sink = copy.deepcopy(res["sink"]["runs"])
    sink["5"]["medium"], sink["7.5"]["medium"] = sink["7.5"]["medium"], sink["5"]["medium"]
    with pytest.raises(ValueError, match="does not belong"):
        m.compare_sink(cfg, sink)
    # a run under another grid key is refused as well
    plates = copy.deepcopy(res["plates"]["runs"])
    plates["20"]["medium"], plates["20"]["fine"] = plates["20"]["fine"], plates["20"]["medium"]
    with pytest.raises(ValueError, match="does not belong"):
        m.compare_plates(cfg, plates)


def test_a_plate_study_with_another_entry_length_is_refused(tmp_path):
    # point 2: entry 0.03 -> 0.06 m on the Ra* 50 coarse run left the reduced row unchanged and gave
    # 0.226811 % GCI and yes / yes from 1.184182975, 1.17990 and 1.17776
    case = tmp_path / "ra50_coarse"
    shutil.copytree(FIX / "ht00c_plates_ra50_coarse", case)
    setup = json.loads((case / "case_setup.json").read_text())
    setup["entry_length_m"] = 0.06
    (case / "case_setup.json").write_text(json.dumps(setup))
    stored = _stored()
    old = stored["plates"]["runs"]["50"]["coarse"]
    runs = copy.deepcopy(stored["plates"]["runs"])
    runs["50"]["coarse"] = m.reduce_plate_case(case) | {"manifest": old["manifest"]}
    with pytest.raises(ValueError, match=r"\['entry_length_m'\] differ from case.yaml"):
        m.compare_plates(m.load(), runs)
    # the unchanged fixture with the same stored history is accepted
    runs["50"]["coarse"] = m.reduce_plate_case(FIX / "ht00c_plates_ra50_coarse") | {"manifest": old["manifest"]}
    assert "gci" in m.compare_plates(m.load(), runs)["rows"]["50"]


def test_legacy_plate_runs_are_bound_to_their_original_inputs():
    cfg, res = m.load(), _stored()
    runs = res["plates"]["runs"]
    assert all("plate_inputs" not in r for g in runs.values() for r in g.values())
    assert {q: cfg["plates"][q] for q in m.PLATE_INPUTS} == m.LEGACY_PLATE_INPUTS
    fixture = m.reduce_plate_case(FIX / "ht00c_plates_ra50_coarse")["plate_inputs"]
    assert fixture == m.LEGACY_PLATE_INPUTS
    for key, value in (("prandtl", 0.7), ("height_m", 0.2), ("entry_length_m", 0.06)):
        other = copy.deepcopy(cfg)
        other["plates"][key] = value
        with pytest.raises(ValueError, match="differ from case.yaml"):
            m.compare_plates(other, runs)


# ------------------------------------------------------- review round 6 (23 Dec) ---
@pytest.mark.parametrize("canonical", ["stopped", "missing"])
def test_a_backup_folder_cannot_stand_in_for_a_sink_run(tmp_path, canonical):
    # a copy such as s7.5mm_coarse.old sorted after the stopped run and replaced it in collect(),
    # or alone counted as the missing run; only sink_case(root, spacing, grid) is a run folder
    cfg, root = m.load(), tmp_path / "raw"
    case = m.sink_case(root, 7.5, "coarse")
    shutil.copytree(FIX / "ht00c_sink_s7.5_coarse", case)
    manifest = _stored()["sink"]["runs"]["7.5"]["coarse"]["manifest"]
    (case / "manifest.json").write_text(json.dumps(manifest))
    old = case.with_name(case.name + ".old")
    shutil.copytree(case, old)
    if canonical == "stopped":
        (case / "manifest.json").write_text(json.dumps(dict(manifest, stopped_at_time_limit=True)))
    else:
        shutil.rmtree(case)
    with pytest.raises(ValueError, match=r"s7\.5mm_coarse\.old.*not the case folder"):
        m.collect(root, cfg)
    old.rename(case.with_name("backup"))  # outside the s*mm_* pattern: not read
    _, sink = m.collect(root, cfg)
    if canonical == "stopped":
        assert sink["7.5"]["coarse"]["manifest"]["stopped_at_time_limit"] is True
    else:
        assert sink == {}
