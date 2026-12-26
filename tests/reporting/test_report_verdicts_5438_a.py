# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""What the reader sees: verdicts, missing values and near-limit ratios (#5438).

Each test feeds a writer one of four probes through its real code path: a
failing result, a missing value, a not-evaluated result, or a utilisation just
over the limit (1.004 or 1.00004, which a fixed-decimal format rounds to the
limit). A writer must never show these as a pass, green, a zero or an empty
cell; a missing result reads "not evaluated"; a ratio that would round to the
limit beside a fail shows the extra digits.
"""

from __future__ import annotations

import csv
import math
import re
import shutil
import subprocess
from pathlib import Path
from types import SimpleNamespace

import pandas as pd
import pytest

NE = "not evaluated"
ROOT = Path(__file__).resolve().parents[2]


# ---------------------------------------------------------------------------
# Shared renderer (digitalmodel.reporting)
# ---------------------------------------------------------------------------


def test_shared_renderer_cell_shows_missing_as_not_evaluated():
    from digitalmodel.reporting.engine import _format_cell

    assert _format_cell(None) == NE  # was an empty cell
    assert _format_cell(float("nan")) == NE  # was "nan"
    assert _format_cell(1.004) == "1.004"


def test_thickness_table_utilisation_over_limit_is_not_100_0_percent():
    from digitalmodel.reporting.thickness import ThicknessRow, thickness_table

    row = ThicknessRow("shell", 10.0, None, None, 10.0004, 10.0, 0.0, "hoop")
    table = thickness_table("t", [row], "s")
    utilisation = table.rows[0][table.columns.index("Utilisation")]
    assert utilisation != "100.0%"
    assert utilisation == "100.004%"


@pytest.mark.skipif(shutil.which("node") is None, reason="node not installed")
def test_envelope_dashboard_labels_fail_and_missing():
    import digitalmodel.reporting as reporting

    template = (
        Path(reporting.__file__).parent / "assets/envelope_dashboard.html"
    ).read_text(encoding="utf-8")
    match = re.search(r"^const fmtU = .*$", template, re.MULTILINE)
    assert match, "envelope dashboard has no utilisation formatter"
    # Every utilisation the reader sees goes through the formatter.
    for shown in ("peak U ${fmtU(mx, 3)}", "${fmtU(r.u, 3)}", "t.textContent = fmtU(u)"):
        assert shown in template
    script = match.group(0) + (
        "\nconsole.log([fmtU(1.004), fmtU(1.0004, 3), fmtU(null, 3), fmtU(0.5)].join('|'));"
    )
    out = subprocess.run(
        ["node", "-e", script], capture_output=True, text=True, check=True, timeout=30
    ).stdout.strip()
    assert out == "1.004|1.0004|not evaluated|0.50"


# ---------------------------------------------------------------------------
# Wall thickness (structural/analysis)
# ---------------------------------------------------------------------------


def _pipe():
    from digitalmodel.structural.analysis.wall_thickness import (
        DesignLoads,
        PipeGeometry,
        PipeMaterial,
    )

    return (
        PipeGeometry(outer_diameter=0.27305, wall_thickness=0.0127),
        PipeMaterial(grade="X65", smys=448e6, smts=531e6),
        DesignLoads(internal_pressure=20e6),
    )


def _code_result(label, checks, max_u, safe, governing="burst"):
    from digitalmodel.structural.analysis.wall_thickness import DesignCode
    from digitalmodel.structural.analysis.wall_thickness_comparison import (
        CodeComparisonResult,
    )

    return CodeComparisonResult(
        code=DesignCode.DNV_ST_F101, code_label=label, checks=checks,
        governing_check=governing if checks else None,
        max_utilisation=max_u, is_safe=safe,
    )


def test_code_comparison_html_fail_digits_missing_and_unevaluated():
    from digitalmodel.structural.analysis.wall_thickness_comparison import (
        _build_comparison_html,
    )

    results = [
        _code_result("A", {"burst": 0.5}, 0.5, True),
        _code_result("B", {"burst": 0.6, "collapse": 0.4}, 0.6, True),
        _code_result("C", {"burst": 1.00004}, 1.00004, False),
        _code_result("D", {}, 0.0, True),
    ]
    html = _build_comparison_html(*_pipe(), results, "t")
    summary = html.split("Executive Summary")[1].split("</table>")[0]
    assert "1.00004" in summary and ">1.000<" not in summary
    # A code with no check result is not shown as a PASS with 0.000.
    row_d = summary.split("<strong>D</strong>")[1].split("</tr>")[0]
    assert "PASS" not in row_d and "0.000" not in row_d and "NOT EVALUATED" in row_d
    # A check that a code did not evaluate reads "not evaluated", not N/A.
    assert "N/A" not in html and NE in html
    # The failing third code's bar is not green.
    bar = re.findall(r'<rect x="[^"]+" y="[^"]+" width="80" [^>]*fill="([^"]+)"', html)
    assert bar[2] != "#2ca02c" and bar[2] == "#c62828"


def test_compare_note_headline_and_missing():
    from digitalmodel.structural.analysis.wall_thickness_compare_workflow import (
        build_compare_note,
    )

    results = [
        _code_result("A", {"burst": 0.5}, 0.5, True),
        _code_result("B", {}, 0.0, True),
    ]
    note = build_compare_note(*_pipe(), results, "t")
    assert "**Overall status:** NOT EVALUATED" in note
    assert "| B | not evaluated | not evaluated | NOT EVALUATED |" in note
    fail = build_compare_note(
        *_pipe(), [_code_result("C", {"burst": 1.00004, "hoop": 0.2}, 1.00004, False)], "t"
    )
    assert "utilisation 1.00004" in fail and "| 1.00004 | FAIL |" in fail


def test_mt_report_pressure_row_missing_is_not_zero_or_pass():
    from digitalmodel.structural.analysis.wall_thickness_mt_report import (
        _pressure_check_row,
    )

    row = _pressure_check_row("Burst", "code", {}, "p_b", "f_d", "p_b_design", "p_net")
    assert "PASS" not in row and "0.000" not in row and "0.00" not in row
    assert NE in row and "NOT EVALUATED" in row
    fail = _pressure_check_row(
        "Burst", "code", {"p_b": 1e6, "f_d": 0.8, "p_b_design": 8e5, "p_net": 8e5,
                          "utilisation": 1.0004},
        "p_b", "f_d", "p_b_design", "p_net",
    )
    assert "1.0004" in fail and "FAIL" in fail


def test_mt_report_headline_and_key_point_rows():
    from digitalmodel.structural.analysis.wall_thickness import DesignCode
    from digitalmodel.structural.analysis.wall_thickness_mt_report import (
        _build_html,
        _point_row,
    )

    geometry, material, _ = _pipe()
    points = [_point_row("P1", 1e5, 1e4, 1e6, 1e5, 1.0004)]
    html = _build_html(
        geometry, material, 20e6, 0.0, DesignCode.API_RP_1111,
        {"burst": (float("nan"), {})}, 1e-2, 1e-4, 1e-6, 1e6, 1e5, 1e8, points, "",
    )
    summary = re.sub(r"\s+", " ", html.split("<h2>Executive Summary</h2>")[1].split("</table>")[0])
    # A check without a utilisation does not give a PASS headline at 0.000.
    assert ">PASS<" not in summary and "0.000" not in summary
    assert "NOT EVALUATED" in summary and "<td>Governing Utilisation</td><td>not evaluated</td>" in summary
    row = html.split("<td>P1</td>")[1].split("</tr>")[0]
    assert "<td>1.0004</td>" in row and "<td>exceeded</td>" in row and "0.0%" not in row


def test_parametric_heatmap_shows_worst_case_and_red_above_one():
    from digitalmodel.structural.analysis.wall_thickness_parametric import (
        plot_utilisation_heatmap,
    )

    df = pd.DataFrame({
        "outer_diameter_mm": [273.0, 273.0, 324.0, 324.0],
        "wall_thickness_mm": [12.7, 12.7, 12.7, 14.3],
        "max_utilisation": [0.5, 1.004, 4.0, float("nan")],
    })
    trace = plot_utilisation_heatmap(df).data[0]
    z = [list(r) for r in trace.z]
    # The cell holding 0.5 and 1.004 shows the worst (1.004), not the best.
    assert 1.004 in z[0]
    # Colour at U = 1.004 sits above the red break, wherever the range ends.
    scale = trace.colorscale
    red_from = min(pos for pos, colour in scale if colour == "red")
    assert 1.004 / trace.zmax >= red_from
    assert [list(r) for r in trace.text][1][1] == NE


def test_parametric_summary_table_verdict_digits_and_missing(tmp_path):
    from digitalmodel.structural.analysis.wall_thickness_parametric import (
        export_to_excel,
        generate_report,
    )

    df = pd.DataFrame({
        "wall_thickness_mm": [12.7, 14.3], "outer_diameter_mm": [273.0, 273.0],
        "grade": ["X65", "X65"], "max_utilisation": [1.0004, float("nan")],
        "governing_check": ["burst", None], "is_safe": [False, True],
    })
    html = generate_report(df).split("Summary Table")[1].split("</table>")[0]
    assert "1.0004" in html and ">1.000<" not in html
    assert "NaN" not in html and "None" not in html and NE in html
    assert ">True<" not in html  # the missing row is not shown as safe
    path = export_to_excel(df, str(tmp_path / "r.xlsx"))
    sheet = pd.read_excel(path, keep_default_na=False)
    assert "" not in set(sheet["governing_check"])
    assert NE in set(sheet["max_utilisation"].astype(str))


def test_phase_bar_colours_have_no_green():
    from digitalmodel.structural.analysis.wall_thickness_phases import _CHECK_COLORS
    from digitalmodel.structural.analysis.wall_thickness_parametric import (
        plot_governing_check,
    )

    assert "#2ca02c" not in _CHECK_COLORS.values()
    df = pd.DataFrame({"wall_thickness_mm": [12.7], "max_utilisation": [1.2],
                       "governing_check": ["propagation_buckling"]})
    assert plot_governing_check(df).data[0].marker.color != "#2ca02c"


def test_phase_report_summary_table(monkeypatch):
    import plotly.graph_objects as go

    from digitalmodel.structural.analysis import wall_thickness_phases as phases

    monkeypatch.setattr(phases, "plot_phase_utilisation_comparison", lambda c: go.Figure())
    monkeypatch.setattr(phases, "plot_phase_tm_interaction", lambda *a, **k: go.Figure())
    table = pd.DataFrame({"phase": ["op", "ht"], "code": ["DNV", "DNV"],
                          "max_utilisation": [1.0004, float("nan")],
                          "governing_check": ["burst", None], "is_safe": [False, True]})
    comparison = SimpleNamespace(
        summary_dataframe=lambda: table, phases=[], codes=[],
        pipe=SimpleNamespace(outer_diameter=0.27305, wall_thickness=0.0127, grade="X65",
                             smys=448e6, smts=531e6),
    )
    shown = phases.generate_phase_report(comparison).split("Summary Table")[1].split("</table>")[0]
    assert "1.0004" in shown and "FAIL" in shown and NE in shown
    assert ">1.000<" not in shown and "NaN" not in shown and "None" not in shown
    assert ">True<" not in shown


def test_coordinator_wt_table_digits_and_missing():
    from digitalmodel.structural.parametric_report import build_simple_html, build_wt_html

    df = pd.DataFrame({"wall_thickness_mm": [12.7], "max_utilisation": [1.00004],
                       "governing_check": [None], "is_safe": [False]})
    html = build_wt_html(df, "t")
    assert "1.00004" in html and "FAIL" in html and NE in html
    assert ">1.0000<" not in html and "None" not in html
    assert "NaN" not in build_simple_html(pd.DataFrame({"u": [float("nan")]}), "t")


def test_wall_thickness_cli_fail_digits_and_missing(monkeypatch):
    from click.testing import CliRunner

    from digitalmodel.structural.analysis import cli

    fake = SimpleNamespace(checks={"burst": 1.0004, "collapse": float("nan")},
                           governing_check="burst", max_utilisation=1.0004, is_safe=False)

    class Analyzer:
        def __init__(self, *a, **k):
            pass

        def perform_analysis(self):
            return fake

    monkeypatch.setattr(cli, "WallThicknessAnalyzer", Analyzer)
    out = CliRunner().invoke(cli.cli, ["check", "--od", "0.27305", "--wt", "0.0127",
                                       "--pi", "20e6"]).output
    assert "utilisation=1.0004  [FAIL]" in out
    assert "utilisation=not evaluated  [NOT EVALUATED]" in out
    assert "Max Utilisation:    1.0004" in out


# ---------------------------------------------------------------------------
# Structural: buckling sweeps, jacket checks, result comparison, CLI
# ---------------------------------------------------------------------------


def test_plate_buckling_sweep_keeps_fail_from_rounding_to_one(monkeypatch):
    from digitalmodel.structural import buckling_parametric as bp

    class Analyzer:
        def __init__(self, material):
            pass

        def check_plate_buckling(self, plate, **_):
            return SimpleNamespace(utilization=1.00004, critical_stress=100.0,
                                   safety_factor=0.99996, not_evaluated=())

    monkeypatch.setattr(bp, "PlateBucklingAnalyzer", Analyzer)
    cfg = bp.BucklingSweepConfig([10.0], [800.0], [2400.0], [(100.0, 0.0, 0.0)], ["AH36"])
    row = bp.run_sweep(cfg)[0]
    assert row["status"] == "FAIL" and row["utilization"] != 1.0


def test_panel_buckling_sweep_keeps_fail_from_rounding_to_one(monkeypatch):
    from digitalmodel.structural import panel_buckling_parametric as pp

    class Analyzer:
        def __init__(self, material):
            pass

        def check_panel(self, panel, **_):
            return SimpleNamespace(utilization=1.00004, governing_mode="plate",
                                   plate_utilization=1.00004, column_utilization=0.5,
                                   stiffener_utilization=0.5, critical_stress=100.0)

    monkeypatch.setattr(pp, "StiffenedPanelBucklingAnalyzer", Analyzer)
    profile = {"name": "T", "web_height": 300.0, "web_thickness": 10.0,
               "flange_width": 100.0, "flange_thickness": 12.0}
    cfg = pp.PanelSweepConfig([12.0], [700.0], [profile], [(100.0, 0.0)], ["AH36"])
    row = pp.run_sweep(cfg)[0]
    assert row["status"] == "FAIL" and row["utilization"] != 1.0


def test_jacket_checks_with_nothing_checked_do_not_pass(tmp_path):
    from digitalmodel.structural.jacket_topside.workflow import (
        JacketChecksWorkflow,
        _write_csv,
    )

    cfg = JacketChecksWorkflow().router({"jacket_checks": {"members": [], "joints": []}})
    assert cfg["jacket_checks"]["overall_status"] == "NOT_EVALUATED"
    path = tmp_path / "m.csv"
    _write_csv([{"member_id": "M1", "status": "NOT_EVALUATED", "governing_uc": None}],
               path, ["member_id", "status", "governing_uc"])
    rows = list(csv.DictReader(path.open(encoding="utf-8")))
    assert rows[0]["governing_uc"] == NE


def test_result_comparison_fail_does_not_read_equal_to_bound():
    from digitalmodel.structural.result_comparison_io import render_markdown

    row = SimpleNamespace(
        key=SimpleNamespace(identifier="N1", component="Fx", location="end"),
        reference=100.0, candidate=101.004, signed_difference=1.004,
        absolute_difference=1.004, relative_difference=0.01004,
        allowed_difference=1.0, unit="kN", status="FAIL",
    )
    report = SimpleNamespace(
        status="FAIL", candidate_name="c", reference_name="r", differences=(row,),
        metadata=SimpleNamespace(model_id="m", load_case="l", state="s"),
    )
    line = [x for x in render_markdown({"h": report}, title="t").splitlines() if "| N1 |" in x][0]
    cells = [c.strip() for c in line.split("|")]
    assert cells[6] != cells[8], line  # difference vs allowed
    assert cells[6] == "1.004" and cells[-2] == "FAIL"


def test_structural_cli_stress_safety_factor_below_one_is_not_1_00():
    from click.testing import CliRunner

    from digitalmodel.structural.structural_analysis.cli import cli

    out = CliRunner().invoke(cli, ["stress", "--sigma-x", "355.4", "--material", "S355"]).output
    assert "Status:               FAIL" in out
    assert "Safety Factor:        1.00\n" not in out
    assert "Safety Factor:        0.999" in out


# ---------------------------------------------------------------------------
# Lifting lug
# ---------------------------------------------------------------------------


def test_padeye_utilization_over_one_is_not_shown_as_1_0():
    from digitalmodel.lifting_lug import report as lug_report

    check = SimpleNamespace(name="weld", demand_mpa=104.0, allowable_mpa=100.0,
                            utilization=1.04, status="FAIL", method_source="m",
                            allowable_source="a", reason="r")
    missing = SimpleNamespace(name="tear", demand_mpa=None, allowable_mpa=None,
                              utilization=None, status="NOT_EVALUATED", method_source="m",
                              allowable_source="", reason="r")
    synthetic = __import__("runpy").run_path(
        str(ROOT / "examples/workflows/lifting-lug-design/padeye_assessment.py")
    )["synthetic_assessment"]()
    from dataclasses import replace

    page = lug_report.render_report(replace(synthetic, checks=(check, missing)))
    assert "<td>1.04</td><td>FAIL</td>" in page
    assert "<td>not evaluated</td><td>NOT_EVALUATED</td>" in page


# ---------------------------------------------------------------------------
# Fatigue writers
# ---------------------------------------------------------------------------


def _example(damage, life, passes):
    from digitalmodel.structural.fatigue.worked_examples import ExampleResult

    return ExampleResult(
        name="e", description="d", histogram=pd.DataFrame(), sn_curve=SimpleNamespace(name="D"),
        scf=1.0, dff=1.0, design_life_years=20.0, damage=damage, life_years=life,
        passes=passes,
        damage_contributions=[{"stress_range": 50.0, "damage_increment": 0.1}],
    )


def test_worked_example_summary_fail_digits_and_missing():
    from digitalmodel.structural.fatigue.worked_examples import (
        _damage_table_html,
        _summary_html,
    )

    fail = _summary_html(_example(1.00004, 19.9992, False))
    assert "D × DFF = 1.00004" in fail and "FAIL" in fail
    missing = _summary_html(_example(float("nan"), float("nan"), False))
    assert "nan" not in missing and "NOT EVALUATED" in missing and ">FAIL<" not in missing
    table = _damage_table_html(_example(0.1, 200.0, True))
    assert "<td>0.00e+00</td>" not in table and NE in table


def test_design_code_report_summary_fail_digits_and_missing():
    from digitalmodel.structural.fatigue.design_code_report import DesignCodeReport

    rep = DesignCodeReport.__new__(DesignCodeReport)
    rep.payload = {"damage": 1.00004, "life_years": 19.9992, "dff": 1.0,
                   "damage_contributions": [{"stress_range": 50.0}]}
    html = rep._summary_html()
    assert "D×DFF=1.00004" in html and "FAIL" in html
    rep.payload.update(damage=float("nan"), life_years=float("nan"))
    html = rep._summary_html()
    assert "nan" not in html and "NOT EVALUATED" in html and ">FAIL<" not in html
    table = rep._damage_table_html()
    assert "0.000e+00" not in table and NE in table


def _sweep_results(n_pass=3):
    rows = [dict(scf=1.0 + 0.1 * i, curve_label="D", thickness_mm=25.0, dff=1.0,
                 damage=0.1 * i, life_factor=10.0, dff_adjusted_damage=0.1 * i,
                 passes_dff=True) for i in range(1, n_pass + 1)]
    rows.append(dict(scf=3.0, curve_label="D", thickness_mm=25.0, dff=1.0, damage=1.00004,
                     life_factor=0.99996, dff_adjusted_damage=1.00004, passes_dff=False))
    rows.append(dict(scf=4.0, curve_label="D", thickness_mm=25.0, dff=1.0,
                     damage=float("nan"), life_factor=float("nan"),
                     dff_adjusted_damage=float("nan"), passes_dff=float("nan")))
    return pd.DataFrame(rows)


def test_fatigue_sweep_table_shows_worst_case_and_missing():
    from digitalmodel.structural.fatigue.parametric_sweep import (
        _build_summary,
        _build_table_html,
    )

    results = _sweep_results()
    table = _build_table_html(results, max_rows=2)
    # The headline's worst case (1.00004, FAIL) is in the truncated table.
    assert "1.00004" in table and "FAIL" in table
    assert "nan" not in table.lower().replace("not evaluated", "")
    assert "✓ PASS" not in table.split("</tr>")[1]  # missing row is not a pass
    summary = _build_summary(results)
    worst = summary.split("<b>Worst:</b>")[1]
    assert "D×DFF=1.00004" in worst and "nan" not in worst
    assert "Not evaluated:</b> 1" in summary


def test_fatigue_sweep_failing_points_are_red():
    import json

    from digitalmodel.structural.fatigue.parametric_sweep import _build_scatter_json

    results = _sweep_results().iloc[:4].astype({"passes_dff": bool})
    traces = json.loads(_build_scatter_json(results))["data"]
    fail = [t for t in traces if t.get("name", "").endswith("(FAIL)")][0]
    assert fail["marker"].get("color") == "#c62828"


def _locations():
    from digitalmodel.fatigue.fatigue_reporting import FatigueCheckLocation

    return [
        FatigueCheckLocation(location_id="F", utilisation=1.00004, calculated_life_years=24.999),
        FatigueCheckLocation(location_id="M"),
    ]


def test_fatigue_report_markdown_digits_and_missing():
    from digitalmodel.fatigue.fatigue_reporting import generate_report, report_to_markdown

    md = report_to_markdown(generate_report(_locations()))
    assert "Maximum utilisation: **1.00004**" in md
    assert "| 1.00004 |" in md and "| 1.0000 |" not in md
    missing = [x for x in md.splitlines() if x.startswith("| M |")][0]
    assert "n/a" not in missing and "∞" not in missing and "0.0000" not in missing
    assert NE in missing


def test_fatigue_report_html_summary_has_no_none():
    from digitalmodel.fatigue.fatigue_reporting import (
        _sec_fatigue_locations,
        _sec_fatigue_summary,
        generate_report,
    )

    open_only = generate_report([_locations()[1]])
    summary = _sec_fatigue_summary(open_only)
    assert "None" not in summary and ">inf<" not in summary and NE in summary
    both = generate_report(_locations())
    assert "<td>1.00004</td>" in _sec_fatigue_summary(both)
    rows = _sec_fatigue_locations(both)
    assert "n/a" not in rows and ">inf<" not in rows


def test_fatigue_damage_text_report_life_short_of_design_life(tmp_path):
    from digitalmodel.structural.fatigue_apps.fatigue_damage import FatigueDamageCalculator

    calc = FatigueDamageCalculator(design_life_years=25.0, output_dir=str(tmp_path))
    text = calc.generate_fatigue_report({
        "C1": {"S1": {"fatigue_life": 24.96}, "S2": {"fatigue_life": float("nan")}},
    })
    assert "S1: 24.96 years ✗ FAIL" in text and "Critical: S1 (24.96 years)" in text
    assert "(Min life: 24.96 years)" in text
    assert "S2: not evaluated NOT EVALUATED" in text and "nan" not in text
    assert "Overall Status: FAIL" in text
    text = calc.generate_fatigue_report({"C1": {"S2": {"fatigue_life": float("nan")}}})
    assert "Overall Status: NOT EVALUATED" in text and "inf" not in text


def test_weld_quickcheck_html_fail_digits():
    from digitalmodel.fatigue.weld_fatigue_quickcheck import WeldFatigueResult, result_to_html

    result = WeldFatigueResult(
        weld_class="D", environment="air", standard="DNV-RP-C203", thickness_mm=25.0,
        t_ref_mm=25.0, thickness_exponent=0.2, design_life_years=25.0, block_years=1.0,
        total_damage=1.00004, allowable_damage=1.0, life_factor=0.99996, pass_fail="FAIL",
        bins=pd.DataFrame({"damage": [1.00004]}),
    )
    html = result_to_html(result)
    assert "1.00004 / 1.00 allowable" in html
    assert "<td><b>Life factor</b></td><td>0.99996</td>" in html


def test_fatigue_assessment_export_utilisation_not_shown_as_1_0e00(tmp_path):
    from openpyxl import load_workbook

    from digitalmodel.fatigue.assessment import AssessmentResult
    from digitalmodel.fatigue.assessment_export import _report_sections, _write_excel
    from digitalmodel.reporting import DocumentMeta

    result = AssessmentResult(block_damage=0.25, life_years=None, utilisation=1.004,
                              passed=False, governing_load_case="LC1", cases=[])
    document = DocumentMeta(number="B0000-RPT-001-00", revision="00", title="F",
                            project="P", client="C")
    rows = dict((r[0], r[1]) for r in _report_sections(result, document)[0].blocks[0].rows)
    assert rows["Design utilisation"] == "1.004"
    assert rows["Life (years)"] not in (None, "", NE)
    inp = SimpleNamespace(model_dump=lambda: {})
    _write_excel(tmp_path / "f.xlsx", result, inp)
    book = load_workbook(tmp_path / "f.xlsx")
    cell = [r for r in book["Summary"].iter_rows(min_row=2) if r[0].value == "Design utilisation"][0][1]
    assert cell.number_format == "0.000"
    life = [r for r in book["Summary"].iter_rows(min_row=2) if r[0].value == "Life (years)"][0][1]
    assert life.value not in (None, "")
    book.close()


# ---------------------------------------------------------------------------
# Benchmarks and visualisation exporters
# ---------------------------------------------------------------------------


def test_benchmark_summary_without_required_results_is_not_pass():
    from digitalmodel.benchmarks.metrics import (
        BenchmarkPassFail,
        ModelCategory,
        build_benchmark_summary,
    )

    summary = build_benchmark_summary("m", ModelCategory.TIME_DOMAIN, True, None, None)
    assert summary.overall_status != BenchmarkPassFail.PASS
    assert summary.overall_status == BenchmarkPassFail.SKIP
    statics = build_benchmark_summary("s", ModelCategory.STATICS_ONLY, True, None, None)
    assert statics.overall_status == BenchmarkPassFail.PASS


def _standard_report(results):
    from digitalmodel.visualization.reporting.models import ReportMetadata, StandardReport

    return StandardReport(
        metadata=ReportMetadata(module="m", analysis_type="a", execution_time_seconds=1.0),
        results=results,
    )


def test_visualization_exporters_fail_digits_and_missing(tmp_path):
    from digitalmodel.visualization.reporting.exporters import export_to_csv, export_to_html
    from digitalmodel.visualization.reporting.models import AnalysisResult

    report = _standard_report([
        AnalysisResult(metric_name="u", value=1.00004, unit="-", passed=False, threshold=1.0),
        AnalysisResult(metric_name="d", value=float("nan"), unit="-"),
    ])
    html = export_to_html(report, tmp_path / "r.html", include_plots=False).read_text(
        encoding="utf-8"
    )
    assert "<td>1.00004</td>" in html and "<td>1.0000</td>" not in html
    d_html = html.split("<td><strong>d</strong></td>")[1].split("</tr>")[0]
    assert "<td>nan</td>" not in d_html and NE in d_html
    assert d_html.rstrip().endswith(f"<td>{NE}</td>")  # status cell, was "-"
    rows = list(csv.reader((export_to_csv(report, tmp_path / "r.csv")).open(encoding="utf-8")))
    d_row = [r for r in rows if r and r[0] == "d"][0]
    assert d_row[1] == NE and d_row[4] == NE


def test_visualization_parametric_table_missing_metric(tmp_path):
    from digitalmodel.visualization.reporting.exporters import export_parametric_study_html
    from digitalmodel.visualization.reporting.models import (
        AnalysisResult,
        ParameterSet,
        ParametricStudy,
    )

    with_metric = _standard_report([AnalysisResult(metric_name="u", value=0.5)])
    with_metric.parameters = [ParameterSet(name="t", value=1.0)]
    without = _standard_report([])
    without.parameters = [ParameterSet(name="t", value=2.0)]
    study = ParametricStudy(study_name="s", parameter_name="t", reports=[with_metric, without])
    html = export_parametric_study_html(study, tmp_path / "p.html").read_text(encoding="utf-8")
    table = html.split("Comparison Table")[1]
    assert "<td>None</td>" not in table and f"<td>{NE}</td>" in table


def test_display_helper_contract():
    from digitalmodel.reporting.display import format_ratio

    assert format_ratio(1.004, 2) == "1.004"
    assert format_ratio(1.00004, 3) == "1.00004"
    assert format_ratio(0.5, 3) == "0.500"
    assert format_ratio(None) == NE and format_ratio(math.nan) == NE
    assert format_ratio(24.96, 1, limit=25.0) == "24.96"
