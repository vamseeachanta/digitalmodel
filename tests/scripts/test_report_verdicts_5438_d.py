"""Reader-facing verdicts of script writers under scripts/ (#5438, area D).

Each writer receives a failing, a missing, a not-evaluated or a just-over-limit
result through its real rendering path. The page must never show a pass, a
green colour, a zero, a dash, "nan" or an empty cell for these, and a value
that rounds to its limit beside a fail must carry one more digit.
"""
from __future__ import annotations

import importlib.util
import math
import sys
import types
from pathlib import Path

import pytest

REPO = Path(__file__).resolve().parents[2]


def _load(relative: str, name: str):
    path = REPO / relative
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module  # dataclasses resolve their module by name
    spec.loader.exec_module(module)
    return module


# --- scripts/build_sme_report.py -------------------------------------------
def _sme():
    return _load("scripts/build_sme_report.py", "sme_report_5438")


def _bm(name, overall=True, mono_bending=10.0):
    comparison = {
        "line_name_mono": "L", "line_name_mod": "L",
        "end_a_tension_mono_kN": 100.0, "end_a_tension_mod_kN": 100.0, "end_a_tension_diff_pct": 0.0,
        "end_b_tension_mono_kN": 50.0, "end_b_tension_mod_kN": 50.0, "end_b_tension_diff_pct": 0.0,
        "max_tension_mono_kN": 100.0, "max_tension_mod_kN": 100.0, "max_tension_diff_pct": 0.0,
        "max_bending_mono_kNm": mono_bending, "max_bending_mod_kNm": 10.0,
        "length_mono_m": 1000.0, "length_mod_m": 1000.0, "length_diff_pct": 0.0,
    }
    side = {"statics_converged": True, "statics_time_seconds": 1.0, "object_count": 3}
    return {"model_name": name, "overall_pass": overall, "comparisons": [comparison],
            "monolithic": dict(side), "modular": dict(side)}


def test_sme_model_badge_shows_recorded_fail_not_fixed_pass():
    sme = _sme()
    sme.benchmark = [_bm("a01_catenary_riser", overall=False)]
    section = sme.build_model_section("a01_catenary_riser", 0)
    heading = section.split("<h3>", 1)[1].split("</h3>", 1)[0]
    assert "FAIL" in heading and "PASS" not in heading


def test_sme_model_without_benchmark_reads_not_evaluated():
    sme = _sme()
    sme.benchmark = []
    heading = sme.build_model_section("a01_catenary_riser", 0).split("<h3>", 1)[1].split("</h3>", 1)[0]
    assert "NOT EVALUATED" in heading and "PASS" not in heading


def test_sme_headline_is_not_all_pass_when_one_model_fails():
    sme = _sme()
    sme.benchmark = [_bm(name, overall=name != "a01_lazy_wave_riser") for name in sme.MODEL_INFO]
    sme.range_data = {name: {"monolithic": {}, "modular": {}} for name in sme.MODEL_INFO}
    page = sme.render_html()
    assert "ALL 4 PASS" not in page
    assert "1 OF 4 FAIL" in page


def test_sme_derived_difference_with_zero_base_is_not_zero_percent():
    sme = _sme()
    sme.benchmark = [_bm("a01_catenary_riser", mono_bending=0.0)]
    section = sme.build_model_section("a01_catenary_riser", 0)
    row = section.split("<td>Max Bending (kN.m)</td>", 1)[1].split("</tr>", 1)[0]
    assert "0.0%" not in row and "diff-ok" not in row
    assert "not evaluated" in row


# --- scripts/riser_capability ----------------------------------------------
def test_worked_configuration_number_shows_nan_as_not_established():
    report = _load("scripts/riser_capability/worked_configuration_report.py", "wcr_5438")
    assert report.number(math.nan) == "not established"
    assert report.percentage(math.nan) == "not established"
    assert report.number(1.004) == "1.004"


def test_code_check_headline_names_worst_row_when_first_value_is_missing():
    builder = _load("scripts/riser_capability/build_riser_code_check_worked_configurations.py", "cc_5438")
    data = builder.build_results()
    steps = [step for case in data["cases"] for step in case["sensitivity"]]
    worst = max(step["governing_utilisation"] for step in steps)
    steps[0]["governing_utilisation"] = math.nan
    headline = builder.render_report(data).split("## Revision history", 1)[0]
    assert f"**{builder.sibling('worked_configuration_report').number(worst)}**" in headline
    assert "nan" not in headline
    assert "1 of 18 wall maxima are not evaluated" in headline


def test_drilling_riser_violated_margin_never_reads_zero():
    builder = _load("scripts/riser_capability/build_drilling_riser_worked_configurations.py", "drw_5438")
    check = {"limit_deg": 2.0, "margin_deg": -0.0004, "status": "violation"}
    assert builder.limit_text(check) == "violation (-0.0004)"
    assert builder.angle_text(2.0004, [check]) == "2.0004"
    passing = {"limit_deg": 2.0, "margin_deg": 0.5, "status": "pass"}
    assert builder.limit_text(passing) == "pass (+0.500)"


def test_cwo_riser_missing_value_reads_not_evaluated():
    builder = _load("scripts/riser_capability/build_cwo_riser_worked_configurations.py", "cwo_5438")
    criterion = {"name": "c", "relation": "<=", "limit_n": 1.0e6, "basis": "assumed: test"}
    result = {
        "case_id": "probe", "data_basis": "synthetic", "effective_tension_chain": [],
        "comparators": {"q": {"reference_value_n": 1.0, "comparator_value_n": None,
                              "difference_n": None, "status": "not established"}},
        "criteria": {"c": {"criterion": criterion, "computed_n": math.nan, "margin_n": None,
                           "status": "violation"}},
        "not_established": {}, "not_covered": [],
    }
    page = builder.render_html(result, "probe.yml")
    assert "not evaluated" in page
    assert ">nan<" not in page and ">None<" not in page


# --- scripts/drilling_riser -------------------------------------------------
@pytest.mark.slow
def test_operability_explorer_serialises_a_missing_utilisation():
    explorer = _load("scripts/drilling_riser/build_operability_explorer.py", "explorer_5438")
    real = explorer.screen_operability
    calls = []

    def escalating(token, off, cur, atlas_root=None):
        screen = real(token, off, cur, atlas_root=atlas_root)
        if not calls:
            calls.append(token)
            return types.SimpleNamespace(governing_utilisation=None, light="ESCALATE")
        return screen

    explorer.screen_operability = escalating
    data = explorer.build_results()
    first = data["configs"][calls[0]]
    assert first["uc"][0][0] is None and first["light"][0][0] == "ESCALATE"


# --- scripts/cfd -------------------------------------------------------------
def test_calm_water_report_number_shows_nan_as_not_established():
    study = _load("scripts/cfd/build_calm_water_study.py", "calm_5438")
    assert study.report_number(math.nan) == "not established"
    assert study.report_number(math.inf, percent=True) == "not established"


def _kcs():
    return _load("scripts/cfd/generate-kcs-verification.py", "kcs_5438")


def _kcs_manifest(**v1):
    criterion = {"quantity": "Ct", "computed": 3.8e-3, "reference": 3.56e-3,
                 "relative_error": 0.0699, "tolerance": 0.03, "passed": False}
    criterion.update(v1)
    other = {"quantity": "Cv", "computed": 3.4e-3, "reference": 2.8e-3,
             "relative_error": 0.01, "tolerance": 0.05, "passed": True}
    return {
        "generated_utc": "2026-12-20T00:00:00+00:00",
        "wall_resolution": {"production": {"available": False, "reason": "absent"}, "companion": None},
        "mesh_quality": {"production": {"available": True, "mesh_ok": False, "failed_checks": 2,
                                        "passed": False}},
        "criteria": {"V1": criterion,
                     "V2a": {"quantity": "Cp", "computed": 3.9e-4, "reference": 7.28e-4,
                             "relative_error": -0.05, "tolerance_low": -0.15,
                             "tolerance_high": 0.06, "passed": True},
                     "V2b": other},
        "identity_check": {"holds": True},
        "detection_floor": {"ct_fraction": 0.0091},
        "measurement": {"ct": 3.8e-3, "cp": 3.9e-4, "cv": 3.4e-3, "force_total_N": 86.59,
                        "averaging_window": 2000, "window_first_iteration": 8000,
                        "window_last_iteration": 10000, "iterative_scatter_ct": 1.2e-5,
                        "mesh_cells": 1539965},
        "normalisation": {"reference_area_m2": 9.4379, "generated_surface_area_m2": 9.5609,
                          "generated_vs_reference": 0.013, "note": "n", "diagnosis": "d",
                          "bias_direction": "b"},
        "provenance": {"reference": {"ct": 3.56e-3}, "body_condition": "fixed", "appendages": "none",
                       "wetted_surface_m2": 9.4379, "reynolds": 1.4e7, "froude": 0.26, "hull": "KCS",
                       "geometry_source": "g", "model_scale": "1:31.6", "nu": 1.1e-6,
                       "velocity_used_for_nu": 2.2, "density": 998.8, "iterations": 25000,
                       "ranks": 8, "declared_deviations": {}},
    }


def _v1_row(page):
    return page.split("<td><b>V1</b></td>", 1)[1].split("</tr>", 1)[0]


def test_kcs_error_just_over_tolerance_gains_a_digit_beside_fail():
    page = _kcs().build_html(_kcs_manifest(relative_error=0.03004))
    row = _v1_row(page)
    assert "FAIL" in row and "+3.00%" not in row and "+3.004%" in row


def test_kcs_missing_verdict_and_value_read_not_evaluated():
    page = _kcs().build_html(_kcs_manifest(passed=None, computed=None))
    row = _v1_row(page)
    assert "NOT EVALUATED" in row and ">FAIL<" not in row and ">PASS<" not in row
    assert "not evaluated" in row


def test_kcs_failed_check_mesh_reads_fail_not_see_manifest():
    page = _kcs().build_html(_kcs_manifest())
    mesh = page.split("<tr><td>mesh</td>", 1)[1].split("</tr>", 1)[0]
    assert "FAIL" in mesh and "see manifest" not in mesh


# --- scripts/_seed_eq_report.py ----------------------------------------------
def _seed_report(tmp_path, summaries):
    sys.path.insert(0, str(REPO / "scripts"))
    try:
        report = _load("scripts/_seed_eq_report.py", "seed_eq_5438")
    finally:
        sys.path.remove(str(REPO / "scripts"))
    report.OUTPUT_ROOT = tmp_path
    report.REPORT_PATH = tmp_path / "report.html"
    report.generate_html_report(summaries(report), mock=True)
    return report, report.REPORT_PATH.read_text(encoding="utf-8")


def test_seed_report_zero_fail_card_is_not_green_when_all_skipped(tmp_path):
    def summaries(report):
        skip = report.BenchmarkPassFail.SKIP
        return [report.BenchmarkSummary("m", report.ModelCategory.TIME_DOMAIN, True,
                                        skip, skip, skip, skip)]
    _, page = _seed_report(tmp_path, summaries)
    fail_card = page.split('<div class="lbl">Fail</div>', 1)[1].split("</div>", 1)[0]
    assert "#27ae60" not in fail_card
    row = page.split("<tbody>")[-1]
    assert "not evaluated" in row and "—" not in row


def test_seed_report_cov_just_over_threshold_gains_a_digit(tmp_path):
    def summaries(report):
        fail = report.BenchmarkPassFail.FAIL
        skip = report.BenchmarkPassFail.SKIP
        cov = report.SEED_COV_THRESHOLD + 4e-5
        return [report.BenchmarkSummary("m", report.ModelCategory.TIME_DOMAIN, True,
                                        fail, skip, fail, fail, seed_cov=cov)]
    report, page = _seed_report(tmp_path, summaries)
    shown = format(report.SEED_COV_THRESHOLD, ".4f")
    row = page.split("<tbody>")[-1]
    assert f">{shown}<" not in row


# --- scripts/hull_library/screen_inventory.py -------------------------------
def test_hull_inventory_missing_metric_cell_reads_not_evaluated():
    inventory = _load("scripts/hull_library/screen_inventory.py", "hull_5438")
    assert inventory.cell(None) == "not evaluated"
    assert inventory.cell(math.nan) == "not evaluated"


# --- scripts/benchmark_model_library.py --------------------------------------
@pytest.fixture
def model_library(monkeypatch):
    monkeypatch.setitem(sys.modules, "OrcFxAPI", types.ModuleType("OrcFxAPI"))
    return _load("scripts/benchmark_model_library.py", "model_library_5438")


def _line(lib, name, tension=100.0):
    return lib.LineResult(name=name, length_m=1000.0, segments=10, end_a_tension_kN=tension,
                          end_b_tension_kN=tension, max_tension_kN=tension, max_bending_kNm=10.0)


def _model(lib, **paths):
    return lib.ModelBenchmark(name="probe", category="riser", dat_path="probe.dat", file_size_kb=1,
                              object_count=1, line_count=1, link_count=0, vessel_count=0,
                              buoy_count=0, statics_converged=True, statics_time_s=1.0,
                              error_message=None, lines={"A": _line(lib, "A")}, **paths)


def test_model_library_unmatched_path_is_not_a_zero_percent_ok(model_library):
    lib = model_library
    summary = lib._build_3way_summary([_model(lib, spec_lines={"other": _line(lib, "other")})])
    row = summary.split("<td>probe</td>", 1)[1].split("</tr>", 1)[0]
    assert "0.00%" not in row and ">OK<" not in row
    assert "not evaluated" in row


def test_model_library_fail_just_over_five_percent_gains_a_digit(model_library):
    lib = model_library
    summary = lib._build_3way_summary([_model(lib, spec_lines={"A": _line(lib, "A", 100.0 / 0.94996)})])
    row = summary.split("<td>probe</td>", 1)[1].split("</tr>", 1)[0]
    assert "FAIL" in row and "5.00%" not in row and "5.004%" in row


def test_model_library_missing_metric_does_not_hide_a_failure(model_library):
    # Review note on #5445: a NaN in one metric must not discard an evaluated FAIL.
    lib = model_library
    spec = _line(lib, "A", 120.0)
    spec.max_bending_kNm = math.nan
    summary = lib._build_3way_summary([_model(lib, spec_lines={"A": spec})])
    row = summary.split("<td>probe</td>", 1)[1].split("</tr>", 1)[0]
    assert "FAIL" in row
    assert "not evaluated" not in row.split("</td>", 2)[1]


def test_model_library_missing_metric_leaves_a_small_difference_unproven(model_library):
    lib = model_library
    spec = _line(lib, "A", 100.5)
    spec.max_bending_kNm = math.nan
    summary = lib._build_3way_summary([_model(lib, spec_lines={"A": spec})])
    row = summary.split("<td>probe</td>", 1)[1].split("</tr>", 1)[0]
    assert ">OK<" not in row and "not evaluated" in row


# --- scripts/semantic_validate.py --------------------------------------------
def test_semantic_batch_with_no_sections_is_not_pass():
    validate = _load("scripts/semantic_validate.py", "semantic_5438")
    result = validate.ValidationResult(model_name="probe", monolithic_path="m.yml",
                                       modular_path="mod", timestamp="t")
    page = validate.generate_batch_html([result])
    row = page.split('<a href="#model-probe">probe</a></td>', 1)[1].split("</tr>", 1)[0]
    assert "badge-pass" not in row and "PASS" not in row
    assert "NOT EVALUATED" in row
