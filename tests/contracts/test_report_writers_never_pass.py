"""Every registered report writer shows a failed or missing result as not passing (PRO-122).

Each writer in ``WRITERS`` is fed two synthetic one-row results through its real
code path: a failed result and a missing result (None, NaN or an absent value).
The output must never show a pass for that row: no PASS / OK / ACCEPT / GO / SAFE
verdict word, no tick and no green verdict colour. For the missing result the
output must also read "not evaluated" and show no "nan", "None", "N/A", empty
cell or zero for the missing value (PRO-112 rules, issue #5438).

Registry: the repository has one registry of report writers, the standard report
engine's ``digitalmodel.reporting.adapters.ADAPTERS`` (``@report_adapter``). Its
entries are covered here and ``test_every_report_adapter_is_covered`` fails when a
new adapter is registered without a probe. The other writers are not registered
anywhere, so ``WRITERS`` below is the explicit registry: the writers that the
PRO-112 audit (``docs/audits/report-verdicts-2026-12-20.md``) checked and that
can be called offline with a synthetic result. ``test_new_writer_modules_are_registered``
fails when a module with a writer function appears in one of the scanned writer
folders without being registered or excluded with a reason.
"""

from __future__ import annotations

import ast
import csv
import html
import json
import re
from dataclasses import dataclass
from pathlib import Path
from types import SimpleNamespace
from typing import Callable

import pytest

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "src" / "digitalmodel"
NAN = float("nan")
KINDS = ("failed", "missing")


# ---------------------------------------------------------------------------
# What the reader sees
# ---------------------------------------------------------------------------

_PASS_WORD = re.compile(
    r"(?<![\w-])(?:ALL PASS|PASS(?:ED)?|OK|ACCEPT(?:ED|ABLE)?|GO|SAFE)(?![\w-])|[✓✔✅]"
)
_GREEN_CLASS = re.compile(
    r"""class\s*=\s*["'][^"']*\b(?:\w+-)?(?:pass|success|ok|green|good)\b[^"']*["']""",
    re.I,
)
# Green verdict colours used by the repository's writers.
_GREEN = re.compile(
    r"#(?:27ae60|2ecc71|38a169|28a745|2ca02c|2e7d32|4caf50|198754|1a7f37|10b981"
    r"|16a34a|22c55e|059669|00b050|1b5e20|388e3c|43a047|66bb6a|81c784|c8e6c9|d4edda)\b"
    r"|(?<![\w-])(?:green|lightgreen|darkgreen|limegreen|forestgreen)(?![\w-])",
    re.I,
)
_MISSING_WORD = re.compile(
    r"(?<![\w/])(?:nan|NaN|N/A|n/a)(?![\w/])|(?:^|[>|:=])[ \t]*None[ \t]*(?=$|[<|,])",
    re.M,
)
_EMPTY_HTML_CELL = re.compile(r"<td[^>]*>\s*</td>", re.I)
_EMPTY_MD_CELL = re.compile(r"^\|.*\|[ \t]*\|.*$", re.M)
_LIBRARY_SIZE = 50_000  # inline chart libraries carry palettes, not verdicts
_ZERO = re.compile(r"(?<![\w.])[-+]?0(?:\.0+)?(?:e[-+]?0+)?%?(?![\w.])", re.I)


def _strip_blocks(markup: str) -> str:
    """Drop stylesheets and inline libraries (class and palette definitions are not verdicts)."""
    markup = re.sub(r"<style\b.*?</style>", " ", markup, flags=re.S | re.I)
    return re.sub(
        r"<script\b[^>]*>(.*?)</script>",
        lambda m: " " if len(m.group(1)) > _LIBRARY_SIZE else m.group(0),
        markup,
        flags=re.S | re.I,
    )


def _tr(markup: str, needle: str) -> str:
    """The first HTML table row that contains ``needle``."""
    rows = re.findall(r"<tr\b(?:(?!</tr>).)*</tr>", markup, re.S)
    return next(row for row in rows if needle in row)


def _visible(markup: str) -> str:
    text = re.sub(
        r"<script\b.*?</script>", " ", _strip_blocks(markup), flags=re.S | re.I
    )
    text = re.sub(r"<[^>]+>", " ", text)
    return re.sub(r"\s+", " ", html.unescape(text))


@dataclass(frozen=True)
class Probe:
    """Rendered output of one writer for one synthetic result."""

    output: str
    row: str | None = None  # the reader's row for the probed result, if separable


@dataclass(frozen=True)
class Writer:
    """A registered writer: where it lives and how to feed it a result."""

    key: str
    module: str  # dotted module (src) or repository path (scripts)
    functions: tuple[str, ...]
    render: Callable[[str, Path], Probe]
    ignore: tuple[str, ...] = ()  # fixed text that is not a verdict for the probed row
    also: tuple[str, ...] = ()  # further modules (dotted) rendered by the same probe


def _assert_not_a_pass(writer: Writer, kind: str, probe: Probe) -> None:
    output = probe.output
    for fixed in writer.ignore:
        output = output.replace(fixed, " ")
    visible = _visible(output)
    shown = _PASS_WORD.findall(visible)
    assert not shown, f"{writer.key} shows {shown} for a {kind} result: {visible[:400]}"
    markup = _strip_blocks(output)
    assert not _GREEN_CLASS.search(markup), (
        f"{writer.key}: green/pass class for a {kind} result"
    )
    green = _GREEN.findall(markup)
    assert not green, f"{writer.key}: green verdict colour {green} for a {kind} result"
    if kind != "missing":
        return
    assert "not evaluated" in visible.lower(), (
        f"{writer.key}: missing result not 'not evaluated'"
    )
    words = _MISSING_WORD.findall(visible)
    assert not words, f"{writer.key}: missing value shown as {words}"
    if probe.row is None:
        return
    # The row of the probed result: no empty cell and no zero for the missing value.
    assert not _EMPTY_HTML_CELL.search(probe.row), (
        f"{writer.key}: empty cell: {probe.row[:300]}"
    )
    assert not _EMPTY_MD_CELL.search(probe.row), (
        f"{writer.key}: empty cell: {probe.row[:300]}"
    )
    zeros = _ZERO.findall(_visible(probe.row))
    assert not zeros, f"{writer.key}: missing value shown as {zeros}: {probe.row[:300]}"


# ---------------------------------------------------------------------------
# Adapters: one synthetic failed and missing result per writer
# ---------------------------------------------------------------------------


def _cp_anode_design(kind: str, tmp: Path) -> Probe:
    from digitalmodel.reporting import ADAPTERS, render_html

    import digitalmodel.cathodic_protection.report_adapters  # noqa: F401  (registers)

    fixture = ROOT / "tests/fixtures/reporting/cp_anode_design_result.json"
    cfg = json.loads(fixture.read_text(encoding="utf-8"))
    status = cfg["results"]["status"]
    if kind == "failed":
        status.update(result="FAIL", checks={name: False for name in status["checks"]})
    else:
        status.update(result=None, checks={name: None for name in status["checks"]})
        status.pop("governing_case", None)
        status.pop("reason", None)
    page = render_html(ADAPTERS["cathodic_protection.anode_design"](cfg))
    checks = page.split("Adequacy checks")[1].split("</table>")[0]
    return Probe(page, checks.split("<tbody>")[-1])


def _cp_assessment(kind: str, tmp: Path) -> Probe:
    from digitalmodel.cathodic_protection.cp_reporting import ComplianceStatus
    from digitalmodel.reporting import ADAPTERS, render_html

    import digitalmodel.cathodic_protection.report_adapters  # noqa: F401  (registers)

    status = (
        ComplianceStatus.NON_COMPLIANT
        if kind == "failed"
        else ComplianceStatus.NOT_ASSESSED
    )
    report = {
        "report_title": "CP assessment",
        "report_date": "2026-12-20",
        "system_id": "S-1",
        "asset_description": "synthetic line",
        "overall_status": status.value,
        "compliance_checks": [
            {
                "check_id": "POT-1",
                "description": "Off potential",
                "unit": "V",
                "standard_reference": "ISO 15589-1 Table 1",
                "criterion_value": -0.85,
                "measured_value": -0.79 if kind == "failed" else NAN,
                "status": status.value,
                "notes": "KP 1.2",
            }
        ],
    }
    page = render_html(
        ADAPTERS["cathodic_protection.assessment"]({"assessment": {"report": report}})
    )
    return Probe(page, _tr(page, "<td>POT-1</td>").replace("<td>-0.85</td>", ""))


def _catenary_data(kind: str):
    from digitalmodel.subsea.catenary_riser.report import (
        CodeCheck,
        FatigueResult,
        RiserReportData,
        StrengthResult,
    )

    util = 1.004 if kind == "failed" else NAN
    damage = 1 / 49.96 if kind == "failed" else None
    return RiserReportData(
        "p",
        "r",
        "SCR",
        1000,
        strength_results=[StrengthResult("Top", 5.0, 1.0, 1.0, 1.0, util)],
        fatigue_results=[
            FatigueResult(
                "TDP",
                10.0,
                damage,
                25.0,
                design_fatigue_factor=2.0,
                design_fatigue_factor_basis="test input",
            )
        ],
        code_checks=[CodeCheck("combined", "std", "Top", util, method="LRFD")],
    )


def _catenary_html(kind: str, tmp: Path) -> Probe:
    from digitalmodel.subsea.catenary_riser.report import render_html

    out = render_html(_catenary_data(kind))
    row = out.split("<td>Top</td>")[1].split("</tr>")[0]
    return Probe(out, row)


def _catenary_markdown(kind: str, tmp: Path) -> Probe:
    from digitalmodel.subsea.catenary_riser.report import render_markdown

    out = render_markdown(_catenary_data(kind))
    row = next(line for line in out.splitlines() if line.startswith("| Top |"))
    return Probe(out, row.replace("| Top | 5.0 | 1.0 | 1.0 | 1.0 |", "|"))


def _orcawave_qa(kind: str, tmp: Path) -> Probe:
    from unittest.mock import MagicMock, PropertyMock

    import numpy as np

    from digitalmodel.orcawave.reporting.config import QASummaryConfig
    from digitalmodel.orcawave.reporting.sections.qa_summary import build_qa_summary

    diff = MagicMock()
    if kind == "failed":
        raos = np.full((1, 2, 6), NAN, dtype=complex)
        diff.frequencies, diff.headings, diff.displacementRAOs = (
            np.array([0.2, 0.1]),
            [180.0],
            raos,
        )
        diff.addedMass = np.full((2, 6, 6), NAN)
        diff.damping = -np.ones((2, 6, 6))
    else:
        for name in (
            "displacementRAOs",
            "addedMass",
            "damping",
            "frequencies",
            "headings",
        ):
            setattr(type(diff), name, PropertyMock(side_effect=RuntimeError("no data")))
    return Probe(build_qa_summary(diff, QASummaryConfig()))


def _orcaflex_qa(kind: str, tmp: Path) -> Probe:
    from digitalmodel.orcaflex.reporting.sections import qa_summary

    passed = False if kind == "failed" else None
    (tmp / "a_qa_results.json").write_text(
        json.dumps({"example_id": "a", "checks": [{"name": "x", "passed": passed}]}),
        encoding="utf-8",
    )
    original = qa_summary._QA_DIR
    qa_summary._QA_DIR = tmp
    try:
        return Probe(qa_summary.build_qa_summary(None, None))
    finally:
        qa_summary._QA_DIR = original


def _fatigue_locations(kind: str):
    from digitalmodel.fatigue.fatigue_reporting import (
        FatigueCheckLocation,
        generate_report,
    )

    if kind == "failed":
        loc = FatigueCheckLocation(
            location_id="L1",
            sn_curve="D",
            utilisation=1.00004,
            calculated_life_years=24.999,
        )
    else:
        loc = FatigueCheckLocation(location_id="L1", sn_curve="D")
    return generate_report([loc])


def _fatigue_markdown(kind: str, tmp: Path) -> Probe:
    from digitalmodel.fatigue.fatigue_reporting import report_to_markdown

    out = report_to_markdown(_fatigue_locations(kind))
    row = next(line for line in out.splitlines() if line.startswith("| L1 |"))
    return Probe(out, row.replace("| L1 |", "|"))


def _fatigue_html_sections(kind: str, tmp: Path) -> Probe:
    from digitalmodel.fatigue.fatigue_reporting import (
        _sec_fatigue_locations,
        _sec_fatigue_summary,
    )

    report = _fatigue_locations(kind)
    return Probe(_sec_fatigue_summary(report) + _sec_fatigue_locations(report))


def _worked_example(kind: str, tmp: Path) -> Probe:
    import pandas as pd

    from digitalmodel.structural.fatigue.worked_examples import (
        ExampleResult,
        _summary_html,
    )

    damage, life = (1.00004, 19.9992) if kind == "failed" else (NAN, NAN)
    result = ExampleResult(
        name="e",
        description="d",
        histogram=pd.DataFrame(),
        sn_curve=SimpleNamespace(name="D"),
        scf=1.0,
        dff=1.0,
        design_life_years=20.0,
        damage=damage,
        life_years=life,
        passes=False,
        damage_contributions=[{"stress_range": 50.0, "damage_increment": 0.1}],
    )
    return Probe(_summary_html(result))


def _design_code_report(kind: str, tmp: Path) -> Probe:
    from digitalmodel.structural.fatigue.design_code_report import DesignCodeReport

    report = DesignCodeReport.__new__(DesignCodeReport)
    damage, life = (1.00004, 19.9992) if kind == "failed" else (NAN, NAN)
    report.payload = {
        "damage": damage,
        "life_years": life,
        "dff": 1.0,
        "damage_contributions": [{"stress_range": 50.0}],
    }
    return Probe(report._summary_html())


def _fatigue_sweep(kind: str, tmp: Path) -> Probe:
    import pandas as pd

    from digitalmodel.structural.fatigue.parametric_sweep import (
        _build_summary,
        _build_table_html,
    )

    if kind == "failed":
        row = dict(
            damage=1.00004,
            life_factor=0.99996,
            dff_adjusted_damage=1.00004,
            passes_dff=False,
        )
    else:
        row = dict(damage=NAN, life_factor=NAN, dff_adjusted_damage=NAN, passes_dff=NAN)
    results = pd.DataFrame(
        [dict(scf=3.0, curve_label="D", thickness_mm=25.0, dff=1.5, **row)]
    )
    table = _build_table_html(results, max_rows=5)
    body = table.split("</tr>", 1)[1]
    return Probe(
        _build_summary(results) + table,
        body.replace("<td>3.00</td>", "").replace("<td>25.0</td>", ""),
    )


def _weld_quickcheck(kind: str, tmp: Path) -> Probe:
    import pandas as pd

    from digitalmodel.fatigue.weld_fatigue_quickcheck import (
        WeldFatigueResult,
        result_to_html,
    )

    damage, factor = (1.00004, 0.99996) if kind == "failed" else (NAN, NAN)
    result = WeldFatigueResult(
        weld_class="D",
        environment="air",
        standard="DNV-RP-C203",
        thickness_mm=25.0,
        t_ref_mm=25.0,
        thickness_exponent=0.2,
        design_life_years=25.0,
        block_years=1.0,
        total_damage=damage,
        allowable_damage=1.0,
        life_factor=factor,
        pass_fail="FAIL" if kind == "failed" else "NOT EVALUATED",
        bins=pd.DataFrame({"stress_range_MPa": [50.0]}),
    )
    out = result_to_html(result)
    row = out.split("<b>Total Miner damage</b>")[1].split("</table>")[0]
    return Probe(out, row.replace("1.00 allowable", ""))


def _fatigue_damage_text(kind: str, tmp: Path) -> Probe:
    from digitalmodel.structural.fatigue_apps.fatigue_damage import (
        FatigueDamageCalculator,
    )

    life = 24.96 if kind == "failed" else NAN
    calc = FatigueDamageCalculator(design_life_years=25.0, output_dir=str(tmp))
    return Probe(calc.generate_fatigue_report({"C1": {"S1": {"fatigue_life": life}}}))


def _fatigue_engine_text(kind: str, tmp: Path) -> Probe:
    import numpy as np

    from digitalmodel.structural.fatigue.analysis import (
        FatigueAnalysisConfig,
        FatigueAnalysisEngine,
    )

    engine = FatigueAnalysisEngine(FatigueAnalysisConfig(sn_standard="DNV", sn_curve_class="D"))
    hz = np.linspace(0.01, 1.0, 50)
    result = engine.analyze_psd(100.0 * np.exp(-(((hz - 0.2) / 0.05) ** 2)), hz)
    damage = 1.0000004 if kind == "failed" else NAN
    result["damage_results"].update(
        total_damage=damage, safety_factor=1 / damage if damage > 0 else np.inf
    )
    out = engine.generate_report(result)
    row = out.split("FATIGUE DAMAGE ASSESSMENT")[1].split("ENGINEERING ASSESSMENT")[0]
    return Probe(out, row)


def _visualization_html(kind: str, tmp: Path) -> Probe:
    from digitalmodel.visualization.reporting.exporters import (
        export_to_csv,
        export_to_html,
    )
    from digitalmodel.visualization.reporting.models import (
        AnalysisResult,
        ReportMetadata,
        StandardReport,
    )

    if kind == "failed":
        result = AnalysisResult(
            metric_name="u", value=1.00004, unit="-", passed=False, threshold=1.0
        )
    else:
        result = AnalysisResult(metric_name="u", value=NAN, unit="-")
    report = StandardReport(
        metadata=ReportMetadata(
            module="m", analysis_type="a", execution_time_seconds=1.0
        ),
        results=[result],
    )
    page = export_to_html(report, tmp / "r.html", include_plots=False).read_text(
        encoding="utf-8"
    )
    rows = list(csv.reader(export_to_csv(report, tmp / "r.csv").open(encoding="utf-8")))
    csv_row = next(r for r in rows if r and r[0] == "u")
    md = "| " + " | ".join(csv_row) + " |"
    row = page.split("<td><strong>u</strong></td>")[1].split("</tr>")[0]
    return Probe(page + "\n" + md, row)


def _ansys_results(kind: str, tmp: Path) -> Probe:
    from digitalmodel.ansys.report_generator import (
        MeshMetrics,
        ReportGenerator,
        ResultEntry,
    )

    gen = ReportGenerator()
    if kind == "failed":
        entry = ResultEntry(
            result_type="Stress",
            location="weld",
            max_value=138.0552,
            allowable=138.0,
            utilization=1.0004,
            status="FAIL",
        )
        mesh = MeshMetrics(max_aspect_ratio=1000.0)
    else:
        entry = ResultEntry(
            result_type="Stress",
            location="weld",
            max_value=NAN,
            allowable=138.0,
            utilization=NAN,
        )
        mesh = MeshMetrics(max_aspect_ratio=NAN)
    results = gen.generate_results_summary([entry])
    mesh_row = next(
        line
        for line in gen.generate_mesh_summary(mesh).splitlines()
        if "Max aspect ratio" in line
    )
    row = results.strip().splitlines()[-1]
    return Probe(row + "\n" + mesh_row, row.replace("138.0", ""))


def _wamit_case(kind: str):
    from digitalmodel.hydrodynamics.diffraction.wamit_l00_validation import (
        CaseValidation,
        DofComparison,
    )

    status, deviation = (
        ("FAIL", 5.004) if kind == "failed" else ("NOT_ESTABLISHED", None)
    )
    return CaseValidation(
        "c1",
        status,
        [
            DofComparison(
                "added_mass",
                "heave",
                status,
                deviation_pct=deviation,
                tolerance_pct=5.0,
                n_points=10,
            ),
        ],
    )


def _wamit_markdown(kind: str, tmp: Path) -> Probe:
    from digitalmodel.hydrodynamics.diffraction.wamit_l00_validation import (
        render_markdown,
    )

    out = render_markdown([_wamit_case(kind)])
    row = out.split("| added_mass | heave |")[1].splitlines()[0]
    return Probe(out, "| " + row.split("|")[2].strip() + " |")  # the deviation cell


def _wamit_html(kind: str, tmp: Path) -> Probe:
    from digitalmodel.hydrodynamics.diffraction.wamit_l00_validation import render_html

    return Probe(render_html([_wamit_case(kind)]))


def _openfoam_case(kind: str, tmp: Path) -> Probe:
    from digitalmodel.solvers.openfoam.report import render_case_report

    validation = (
        {
            "mass_balance_ok": False,
            "dry_out": True,
            "overflow": True,
            "impact": True,
            "mass_balance_residual": 0.2,
        }
        if kind == "failed"
        else {}
    )
    channel = {"values": [0.1, 1.0, 0.5], "units": "m"}
    history = {
        "case_id": "case_00",
        "time": [0.0, 1.0, 2.0],
        "channels": {
            name: dict(channel)
            for name in (
                "free_surface_elevation",
                "wall_pressure",
                "liquid_mass",
                "com_x",
                "com_y",
                "com_z",
                "inlet_flow_rate",
                "outlet_flow_rate",
                "roll_angle",
            )
        },
        "validation": validation,
        "metadata": {"solver": "gravity_conduit_surrogate"},
    }
    page = render_case_report(history)
    return Probe(page, page.split("Overall status")[1].split("</table>")[0])


def _orcaflex_report(kind: str):
    from digitalmodel.solvers.orcaflex.reporting.models import OrcaFlexAnalysisReport
    from digitalmodel.solvers.orcaflex.reporting.models.design_checks import (
        DesignCheckData,
        UtilizationData,
    )

    check = (
        {
            "name": "Stress",
            "value": 100.04,
            "allowable": 100.0,
            "uc": 1.0004,
            "load_case": "LC1",
        }
        if kind == "failed"
        else {"name": "Stress", "uc": NAN, "load_case": "LC1"}
    )
    return OrcaFlexAnalysisReport(
        project_name="p",
        structure_id="s",
        structure_type="riser",
        analysis_ref="R-1",
        analyst="a",
        orcaflex_version="11.4",
        design_checks=DesignCheckData(
            code="API RP 2RD", checks=[UtilizationData(**check)]
        ),
    )


def _orcaflex_design_checks(kind: str, tmp: Path) -> Probe:
    from digitalmodel.solvers.orcaflex.reporting.section_builders.design_checks import (
        _build_design_checks_html,
    )

    out = _build_design_checks_html(_orcaflex_report(kind), include_plotlyjs=False)
    return Probe(out, out.split("<tbody>")[1].split("</tbody>")[0])


def _orcaflex_executive_summary(kind: str, tmp: Path) -> Probe:
    from digitalmodel.solvers.orcaflex.reporting.section_builders.executive_summary import (
        _build_executive_summary_html,
    )
    from digitalmodel.solvers.orcaflex.reporting.section_builders.header import (
        _build_header_html,
    )

    report = _orcaflex_report(kind)
    return Probe(
        _build_header_html(report)
        + _build_executive_summary_html(report, include_plotlyjs=False)
    )


def _ffs_report(kind: str, tmp: Path) -> Probe:
    import pandas as pd

    from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport

    decision = (
        dict(
            verdict="REPAIR",
            rsf=0.89996,
            rsf_a=0.9,
            level1_verdict="FAIL",
            level2_verdict="FAIL",
        )
        if kind == "failed"
        else dict(verdict=None, rsf=None, rsf_a=0.9, level2_verdict=None)
    )
    grid = pd.DataFrame([[0.49996, 0.52], [0.53, 0.54]])
    page = FFSReport.generate_html(
        grid, decision, "C1", 10.75, 0.6, 0.5, "B31.8", 1000.0
    )
    return Probe(page, _tr(page, "Remaining Strength Factor (RSF)"))


def _screening_report(kind: str, tmp: Path) -> Probe:
    from digitalmodel.asset_integrity.assessment.screening_report import (
        generate_screening_html,
    )

    decision = (
        {"governing_criterion": "strain", "verdict": "FAIL"}
        if kind == "failed"
        else {"governing_criterion": "strain"}
    )
    value = 1.004 if kind == "failed" else NAN
    out = generate_screening_html(
        "C1", "Dent screen", decision, {"Metrics": {"strain ratio (-)": value}}, ["l"]
    )
    text = _visible(out)
    return Probe(out, text[text.index("strain ratio (-)") :][:40])


def _input_validation(kind: str, tmp: Path) -> Probe:
    from digitalmodel.solvers.orcaflex.modular_input_validation.models import (
        ValidationResult,
        ValidationStatus,
    )
    from digitalmodel.solvers.orcaflex.modular_input_validation.reporters import (
        CSVReporter,
        HTMLReporter,
        MarkdownReporter,
    )

    status = ValidationStatus.FAIL if kind == "failed" else ValidationStatus.INCOMPLETE
    results = [ValidationResult(file_path=Path("a.yml"), overall_status=status)]
    reporter = HTMLReporter(tmp / "r.html")
    page = reporter._generate_summary_html(results) + reporter._generate_results_table(
        results
    )
    md = MarkdownReporter(tmp / "r.md")._generate_summary(results)
    CSVReporter(tmp / "r.csv").report(results)
    with (tmp / "r.csv").open(encoding="utf-8", newline="") as handle:
        rows = list(csv.reader(handle))
    csv_md = "| " + " | ".join(rows[1]) + " |"
    return Probe(page + "\n" + md + "\n" + csv_md)


def _diffraction_summary(kind: str, tmp: Path) -> Probe:
    from digitalmodel.hydrodynamics.diffraction.report_builders_header import (
        _build_executive_summary_html,
    )
    from digitalmodel.hydrodynamics.diffraction.report_data_models import (
        DiffractionReportData,
    )

    data = DiffractionReportData(
        vessel_name="v", gm_transverse=-0.5 if kind == "failed" else NAN
    )
    out = _build_executive_summary_html(data)
    return Probe(out, out.split("GM_T (transverse)")[1].split("</tr>")[0])


def _floating_wind(kind: str, tmp: Path) -> Probe:
    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
    from digitalmodel.floating_wind.report import concept_data_sheet
    from digitalmodel.floating_wind.screening import (
        CheckResult,
        LoadCase,
        ScreeningCriteria,
        screen_concept,
    )
    from digitalmodel.orcaflex.batch_parametric import ParameterSweep

    base = dict(
        n_columns=3,
        column_diameter=12.5,
        column_radius=51.75,
        draft=20.0,
        pontoon_height=7.0,
        pontoon_volume=10000.0,
        steel_mass_t=4000.0,
    )
    variant = screen_concept(
        "semi",
        base,
        sweeps=[ParameterSweep(name="column_diameter", values=[12.5])],
        topside=IEA_15MW_RNA,
        load_cases=[LoadCase(name="op", hs_m=2.5, tp_s=8.0, steady_load_kN=2400.0)],
        criteria=ScreeningCriteria(mooring_stiffness_kN_per_m=400.0, max_offset_m=30.0),
    ).variants[0]
    value, margin = (1.004, -0.004) if kind == "failed" else (NAN, NAN)
    check = CheckResult(
        name="probe", value=value, limit=1.0, passed=False, margin=margin, basis="b"
    )
    variant = variant.model_copy(
        update=dict(
            checks=[check],
            passed=False,
            governing_check="probe",
            governing_margin=margin,
        )
    )
    blob = "".join(concept_data_sheet(variant))
    verdict = blob[blob.find('id="verdict"') :]
    verdict = verdict[: verdict.find('id="', 10)]
    return Probe(verdict)


def _mooring_workflow(kind: str, tmp: Path) -> Probe:
    from digitalmodel.mooring_analysis_workflow import (
        assess_case,
        build_case_table,
        render_report,
    )

    case = build_case_table(ROOT)[0]
    if kind == "failed":
        tensions = {name: 10.0 for name in case["active_lines"]}
        tensions[case["active_lines"][0]] = 50.02
        result = {
            "basis_sha256": case["basis_sha256"],
            "tensions_kn": tensions,
            "offset_xy_m": [3, 4],
            "solver_version": "v1",
            "source": "synthetic",
        }
        out = assess_case(
            case,
            result,
            capacities_kn={n: 100.0 for n in case["active_lines"]},
            limit={"ratio": 0.5, "source": "test-only"},
        )
        assessments = {case["case_id"]: out}
    else:
        assessments = {}
    page = render_report([case], assessments, revision="00", date="2026-10-20")
    rows = re.findall(r"<tr>(?:(?!</tr>).)*</tr>", page, re.S)
    row = next(r for r in rows if f"<td>{case['case_id']}</td>" in r)
    return Probe(page, row)


def _vessel_screening_envelope(kind: str, tmp: Path) -> Probe:
    from digitalmodel.workflows.vessel_capability_layout import _screening_envelope

    status = "FAIL" if kind == "failed" else "NOT_EVALUATED"
    case = {
        "index": 0,
        "hs_m": 1.0,
        "tp_s": 10.0,
        "status": "EXCEEDS_ASSUMPTIONS" if kind == "failed" else "NOT_EVALUATED",
        "checks": [
            {
                "id": "tension",
                "status": status,
                "utilization": 1.0004 if kind == "failed" else None,
                "governing_channel": "hook",
            }
        ],
    }
    screening = {
        "criteria": [
            {"id": "tension", "label": "Hook tension", "limit": 100, "units": "kN"}
        ]
    }
    return Probe(_screening_envelope([case], screening))


def _seastate_matrix(kind: str, tmp: Path) -> Probe:
    from digitalmodel.workflows.installation_seastate_report import _html

    case = {"index": 0, "hs_m": 1.5, "tp_s": 8.0, "seed": 7}
    if kind == "failed":
        case.update(status="FAILED", reason="Evidence verification failed: digest")
    else:
        case.update(
            status="NOT EVALUATED",
            reason="Component capacities and slack/snap criteria unverified",
            settings={"buildup_s": NAN, "duration_s": None},
            heading_degrees=NAN,
            minimum_signed_tension_kN=NAN,
            peak_tension_kN=NAN,
            maximum_low_tension_duration_s=None,
        )
    page = _html({"matrix_sha256": "a" * 64, "cases": [case]})
    return Probe(page, _tr(page, "<th>1.5</th>"))


def _forecast_metrics(kind: str, tmp: Path) -> Probe:
    from digitalmodel.workflows.installation_forecast_report import _metrics_table

    if kind == "failed":
        rmse = {"autoregression": 1.0000000001, "persistence": 1.0, "history_mean": 2.0}
        cells = {"bias": 0.25, "correlation": 0.5, "sample_count": 60}
    else:
        rmse = {"autoregression": NAN, "persistence": None, "history_mean": float("inf")}
        cells = {"bias": None, "correlation": NAN, "sample_count": None}
    methods = {name: {"rmse": value, **cells} for name, value in rmse.items()}
    results = {"hook": {"metrics": {"30": methods}, "origin_metrics": {}}}
    table = _metrics_table(results, {"channels": {"hook": {"units": "kN"}}})
    return Probe(table, _tr(table, "<td>history_mean</td>"))


def _replay_diagnostic(kind: str, tmp: Path) -> Probe:
    from digitalmodel.workflows.installation_replay_diagnostic import render_diagnostic

    settings = {"absolute_tolerance": 1.0, "relative_tolerance": 0}
    lineage = {"status": "failed", "manifest": {
        "case_index": 0, "comparison": settings,
        "inputs": {"reference_summary": {"path": "reference.json", "sha256": "b" * 64}}}}
    case = {"index": 0, "hs_m": 1.5, "tp_s": 8.0, "seed": 7, "run_dir": "pilot/run",
            "channels": {"sling": {"units": "kN"}}}
    if kind == "missing":
        case.update(hs_m=None, tp_s=NAN, seed=True, settings={"buildup_s": None})
    actual = 11.000000002  # difference 1.000000002 just over the 1.0 tolerance
    row = {"channel": "sling", "metric": "maximum", "actual": actual, "reference": 10,
           "absolute_difference": abs(actual - 10), "tolerance": 1.0, "passed": False}
    files = {"lineage": lineage,
             "summary": {"engineering_acceptance": "NOT EVALUATED", "cases": [case]},
             "comparison": {"passed": False, "settings": settings, "metrics": [row]}}
    (tmp / "pilot").mkdir()
    paths = []
    for name, value in files.items():
        paths.append(tmp / "pilot" / f"{name}.json")
        paths[-1].write_text(json.dumps(value), encoding="utf-8")
    page = render_diagnostic(*paths, tmp / "diagnostic")["html"].read_text(encoding="utf-8")
    assert "1.000000002" in _tr(page, "<td>maximum</td>")
    return Probe(page, _tr(page, "<th>Hs (m)</th>"))


def _added_mass_comparison(kind: str, tmp: Path) -> Probe:
    from digitalmodel.workflows.installation_added_mass_comparison import render_html

    # A diagnostic with no acceptance: the "failed" case is a demand without capacity.
    value = 1250.0 if kind == "failed" else NAN
    case = {"id": "c0-f1", "source_case_index": 0, "factor": 1.0, "added_mass_t": 4.0,
            "sample_count": 601, "extraction_interval_s": [20.0, 80.0],
            "logging_interval_s": 0.1, "warnings": []}
    point = {"value": value, "case_id": "c0-f1", "hs_m": 1.5, "tp_s": 8.0,
             "object": "Wire", "position": "End A"}
    result = {
        "cases": [case], "limitations": [],
        "rankings": [{"factor": 1.0, "metric": "maximum_tension_kN",
                      "treatment": "As-observed, unfiltered",
                      "governing": point if kind == "failed" else None}],
        "comparisons": [{"case_id": "c0-f1", "factor": 1.0, "object": "Wire",
                         "position": "End A", "values": {"maximum_tension_kN": value},
                         "absolute_delta_from_factor_1": {"maximum_tension_kN": None}}],
    }
    page = render_html(result)
    return Probe(page, _tr(page, "<td>End A</td><td>maximum_tension_kN</td>"))


def _subsea_lowering(kind: str, tmp: Path) -> Probe:
    from digitalmodel.workflows.subsea_lowering import assess_sweep, build_cases, build_report

    def quantity(value, unit):
        return {"value": value, "unit": unit, "source": "synthetic"}

    basis = {
        "basis_id": "b", "purpose": "illustrative", "model_sha256": "a" * 64,
        "hs": [quantity(1, "m")], "tp": [quantity(6, "s")],
        "wave_direction_deg": [{**quantity(0, "deg"),
                                "convention": "orcaflex_global_propagation"}],
        "criteria": [{"name": "hook_tension", "phase": p, "bound": "maximum",
                      "limit": quantity(100, "kN")} for p in ("splash", "submerged", "landing")],
    }
    case = build_cases(basis)[0]
    # Failed: 100.0004 kN against 100 kN in every phase. Missing: no landing metric.
    phases = ("splash", "submerged", "landing") if kind == "failed" else ("splash", "submerged")
    record = {
        "case_id": case["case_id"], "basis_id": "b", "model_sha256": "a" * 64,
        "solver_version": "not-run", "kind": "illustrative",
        "sea_state": {k: case[k] for k in ("hs_m", "tp_s", "wave_direction_deg")},
        "metrics": [{"name": "hook_tension", "phase": p, "unit": "kN", "value": 100.0004}
                    for p in phases],
    }
    page = build_report(basis, assess_sweep(basis, [record]), date="2026-12-26")
    return Probe(page, _tr(page, "<td>landing</td>"))


_VALIDATION_REPORTERS = (
    "digitalmodel.solvers.orcaflex.modular_input_validation.reporters"
)

# Registry of writers checked by PRO-112 that run offline on a synthetic result.
WRITERS: tuple[Writer, ...] = (
    Writer(
        "cathodic_protection.anode_design (ADAPTERS)",
        "digitalmodel.cathodic_protection.report_adapters",
        ("anode_design_report",),
        _cp_anode_design,
        # Climate of non-submerged coating zones: "N/A" is an input echo (not applicable).
        ignore=("<td>N/A</td>",),
    ),
    Writer(
        "cathodic_protection.assessment (ADAPTERS)",
        "digitalmodel.cathodic_protection.report_adapters",
        ("assessment_report",),
        _cp_assessment,
    ),
    Writer(
        "catenary riser report (HTML)",
        "digitalmodel.subsea.catenary_riser.report",
        ("render_html",),
        _catenary_html,
    ),
    Writer(
        "catenary riser report (Markdown)",
        "digitalmodel.subsea.catenary_riser.report",
        ("render_markdown",),
        _catenary_markdown,
    ),
    Writer(
        "OrcaWave QA summary",
        "digitalmodel.orcawave.reporting.sections.qa_summary",
        ("build_qa_summary",),
        _orcawave_qa,
    ),
    Writer(
        "OrcaFlex QA summary",
        "digitalmodel.orcaflex.reporting.sections.qa_summary",
        ("build_qa_summary",),
        _orcaflex_qa,
    ),
    Writer(
        "fatigue report (Markdown)",
        "digitalmodel.fatigue.fatigue_reporting",
        ("report_to_markdown",),
        _fatigue_markdown,
    ),
    Writer(
        "fatigue report (HTML sections)",
        "digitalmodel.fatigue.fatigue_reporting",
        ("_sec_fatigue_summary", "_sec_fatigue_locations"),
        _fatigue_html_sections,
    ),
    Writer(
        "fatigue worked example summary",
        "digitalmodel.structural.fatigue.worked_examples",
        ("_summary_html",),
        _worked_example,
    ),
    Writer(
        "fatigue design-code report summary",
        "digitalmodel.structural.fatigue.design_code_report",
        ("_summary_html",),
        _design_code_report,
    ),
    Writer(
        "fatigue parametric sweep table and summary",
        "digitalmodel.structural.fatigue.parametric_sweep",
        ("_build_table_html", "_build_summary"),
        _fatigue_sweep,
        # The green "Pass:" count label, which reads 0 for these one-row probes.
        ignore=("<b style='color:green'>Pass:</b> 0",),
    ),
    Writer(
        "weld fatigue quick-check",
        "digitalmodel.fatigue.weld_fatigue_quickcheck",
        ("result_to_html",),
        _weld_quickcheck,
    ),
    Writer(
        "fatigue damage text report",
        "digitalmodel.structural.fatigue_apps.fatigue_damage",
        ("generate_fatigue_report",),
        _fatigue_damage_text,
    ),
    Writer(
        "fatigue analysis engine text report",
        "digitalmodel.structural.fatigue.analysis",
        ("generate_report",),
        _fatigue_engine_text,
    ),
    Writer(
        "visualisation exporters (HTML, CSV)",
        "digitalmodel.visualization.reporting.exporters",
        ("export_to_html", "export_to_csv"),
        _visualization_html,
    ),
    Writer(
        "ANSYS results and mesh summary",
        "digitalmodel.ansys.report_generator",
        ("generate_results_summary", "generate_mesh_summary"),
        _ansys_results,
    ),
    Writer(
        "WAMIT L00 validation (Markdown)",
        "digitalmodel.hydrodynamics.diffraction.wamit_l00_validation",
        ("render_markdown",),
        _wamit_markdown,
        # Count headings of the case summary ("PASS 0 / FAIL 1"), not a verdict.
        ignore=("| PASS |",),
    ),
    Writer(
        "WAMIT L00 validation (HTML)",
        "digitalmodel.hydrodynamics.diffraction.wamit_l00_validation",
        ("render_html",),
        _wamit_html,
        # Count headings of the case summary ("PASS 0 / FAIL 0"), not a verdict.
        ignore=("<th>PASS</th>",),
    ),
    Writer(
        "OpenFOAM case report",
        "digitalmodel.solvers.openfoam.report",
        ("render_case_report",),
        _openfoam_case,
        # A row label, and the colour of the z data series in the time-history chart.
        ignore=("Mass balance OK", 'stroke="#1a7f37"', 'fill="#1a7f37"'),
    ),
    Writer(
        "OrcaFlex design-check table",
        "digitalmodel.solvers.orcaflex.reporting.section_builders.design_checks",
        ("_build_design_checks_html",),
        _orcaflex_design_checks,
    ),
    Writer(
        "OrcaFlex header and executive summary",
        "digitalmodel.solvers.orcaflex.reporting.section_builders.executive_summary",
        ("_build_executive_summary_html",),
        _orcaflex_executive_summary,
    ),
    Writer(
        "FFS assessment report",
        "digitalmodel.asset_integrity.assessment.ffs_report",
        ("generate_html",),
        _ffs_report,
    ),
    Writer(
        "asset screening report",
        "digitalmodel.asset_integrity.assessment.screening_report",
        ("generate_screening_html",),
        _screening_report,
    ),
    Writer(
        "OrcaFlex input validation reporters (HTML, Markdown, CSV)",
        f"{_VALIDATION_REPORTERS}.html_reporter",
        ("_generate_summary_html", "_generate_results_table"),
        _input_validation,
        # The "Passed" count card and row, which read 0 for these one-file probes.
        ignore=('<p class="value pass">0</p>', "| ✅ Passed | 0 |"),
        also=(
            f"{_VALIDATION_REPORTERS}.markdown_reporter",
            f"{_VALIDATION_REPORTERS}.csv_reporter",
        ),
    ),
    Writer(
        "diffraction executive summary",
        "digitalmodel.hydrodynamics.diffraction.report_builders_header",
        ("_build_executive_summary_html",),
        _diffraction_summary,
    ),
    Writer(
        "floating wind concept data sheet",
        "digitalmodel.floating_wind.report",
        ("concept_data_sheet",),
        _floating_wind,
    ),
    Writer(
        "mooring analysis workflow report",
        "digitalmodel.mooring_analysis_workflow",
        ("render_report",),
        _mooring_workflow,
        ignore=("PASS applies only to a supplied tension criterion.",),
    ),
    Writer(
        "vessel capability screening envelope",
        "digitalmodel.workflows.vessel_capability_layout",
        ("_screening_envelope",),
        _vessel_screening_envelope,
    ),
    Writer(
        "installation sea-state response matrix",
        "digitalmodel.workflows.installation_seastate_report",
        ("_html", "_matrix_table", "_details"),
        _seastate_matrix,
    ),
    Writer(
        "installation forecast benchmark metrics",
        "digitalmodel.workflows.installation_forecast_report",
        ("_metrics_table",),
        _forecast_metrics,
    ),
    Writer(
        "installation failed-replay diagnostic",
        "digitalmodel.workflows.installation_replay_diagnostic",
        ("render_diagnostic", "_html", "_pdf"),
        _replay_diagnostic,
    ),
    Writer(
        "installation added-mass diagnostic comparison",
        "digitalmodel.workflows.installation_added_mass_comparison",
        ("render_html", "_findings", "_summary_rows"),
        _added_mass_comparison,
    ),
    Writer(
        "subsea structure lowering screening report",
        "digitalmodel.workflows.subsea_lowering",
        ("build_report", "_value_text", "_verdict_text"),
        _subsea_lowering,
    ),
)


@pytest.mark.parametrize("kind", KINDS)
@pytest.mark.parametrize("writer", WRITERS, ids=[w.key for w in WRITERS])
def test_report_writer_never_shows_a_pass(writer, kind, tmp_path):
    probe = writer.render(kind, tmp_path)
    _assert_not_a_pass(writer, kind, probe)


def test_contract_catches_a_writer_that_shows_a_pass():
    """The checks reject the displays the rules forbid (self-test of the contract)."""
    writer = Writer("self-test", "-", (), lambda kind, tmp: Probe(""))
    bad = [
        ("failed", Probe("<td>FAIL?</td><td>PASS</td>")),
        ("failed", Probe('<span class="status-pass">1.004</span>')),
        ("failed", Probe('<td style="color:#27ae60">1.004</td>')),
        ("failed", Probe("| u | 1.004 | ✓ |")),
        ("missing", Probe("<td>nan</td><td>not evaluated</td>")),
        ("missing", Probe("not evaluated", row="<td></td><td>not evaluated</td>")),
        ("missing", Probe("not evaluated", row="| u | not evaluated |  |")),
        ("missing", Probe("<td>FAIL</td>")),
        ("missing", Probe("not evaluated", row="<td>0.00</td>")),
    ]
    for kind, probe in bad:
        with pytest.raises(AssertionError):
            _assert_not_a_pass(writer, kind, probe)
    _assert_not_a_pass(
        writer, "missing", Probe("<td>NOT EVALUATED</td>", row="<td>10.5</td>")
    )


# ---------------------------------------------------------------------------
# Completeness: the engine registry and the writer folders
# ---------------------------------------------------------------------------


def test_every_report_adapter_is_covered():
    from digitalmodel.reporting.adapters import ADAPTERS

    adapter_modules = sorted(p for p in SRC.rglob("report_adapters.py"))
    for path in adapter_modules:
        __import__(".".join(path.relative_to(SRC.parent).with_suffix("").parts))
    covered = {w.key.split(" ")[0] for w in WRITERS if "(ADAPTERS)" in w.key}
    assert set(ADAPTERS) <= covered, (
        f"report adapters without a probe in WRITERS: {sorted(set(ADAPTERS) - covered)}"
    )


# Folders whose modules hold the registered writers. A new module in one of them
# with a writer-named function must be registered in WRITERS or excluded below.
WRITER_FOLDERS = sorted(
    {(SRC / Path(*w.module.split(".")[1:])).parent for w in WRITERS}
)

_WRITER_NAME = re.compile(
    r"^(?:render_\w*|generate_\w*report\w*|build_\w*(?:report|summary|html)\w*"
    r"|\w*_to_(?:html|markdown)|export_to_\w+|write_\w*report\w*)$"
)

# Modules in the scanned folders that have writer-named functions but are not
# probed here, with the reason. Paths are relative to src/digitalmodel. The
# "not probed yet" entries are the baseline on 20 December 2026: a writer added
# after it fails the scan until it has a probe or a reason of its own.
_DECK = "writes solver input (deck or dictionary text), not a result or verdict"
_INPUT = "input or model summary; shows no result verdict"
_NOT_YET = "existing result writer, not probed yet (PRO-122 baseline)"
_NEEDS_RUN = "existing result writer that needs solver output files; not probed (PRO-122 baseline)"
EXCLUDED: dict[str, str] = {
    "ansys/batch_runner.py": "run-status CSV with no verdict column; its missing cells are "
    "covered by test_ansys_batch_csv_missing_result_is_not_an_empty_cell (#5438)",
    "ansys/cylinder_deck.py": _DECK,
    "cathodic_protection/_provisional.py": "renders provisional input values and their "
    "sources; no result verdict",
    "cathodic_protection/cp_reporting.py": "assessment data model; its report is rendered "
    "by the registered cathodic_protection.assessment adapter (probed above)",
    "floating_wind/economics_report.py": "LCOE cost data sheet; no pass/fail verdict",
    "floating_wind/solver_chain.py": _NOT_YET + "; needs the chain example inputs",
    "hydrodynamics/diffraction/benchmark_correlation.py": _NEEDS_RUN,
    "hydrodynamics/diffraction/benchmark_dof_sections.py": _NEEDS_RUN,
    "hydrodynamics/diffraction/benchmark_input_comparison.py": "compares solver input "
    "parameters (input match counts), not an engineering result",
    "hydrodynamics/diffraction/benchmark_input_files.py": _INPUT,
    "hydrodynamics/diffraction/benchmark_mesh_schematic.py": _INPUT,
    "hydrodynamics/diffraction/benchmark_plotter.py": _NEEDS_RUN,
    "hydrodynamics/diffraction/benchmark_rao_summary.py": _NEEDS_RUN,
    "hydrodynamics/diffraction/comparison_framework.py": _NEEDS_RUN,
    "hydrodynamics/diffraction/geometry_quality.py": _NOT_YET,
    "hydrodynamics/diffraction/mesh_preflight.py": _NEEDS_RUN,
    "hydrodynamics/diffraction/multi_solver_comparator.py": _NEEDS_RUN,
    "hydrodynamics/diffraction/report_catalog.py": _NOT_YET,
    "hydrodynamics/diffraction/report_generator.py": _NEEDS_RUN,
    "orcaflex/reporting/sections/model_summary.py": _INPUT,
    "orcawave/reporting/sections/model_summary.py": _INPUT,
    "solvers/openfoam/beach_damping.py": _DECK,
    "solvers/openfoam/block_mesh.py": _DECK,
    "solvers/openfoam/hull_case_dicts.py": _DECK,
    "solvers/openfoam/motion.py": _DECK,
    "solvers/openfoam/partial_fill.py": _DECK,
    "solvers/openfoam/pressure_taps.py": _DECK,
    "solvers/openfoam/residual_report.py": _NEEDS_RUN + "; reads an OpenFOAM solver log (#9061)",
    "solvers/openfoam/solver_contracts.py": _DECK,
    "solvers/openfoam/residual_report.py": "residual-history report from #9061; its "
    "diverging verdicts are covered by tests/solvers/openfoam/test_residual_report.py, "
    "not probed here yet",
    "structural/fatigue/sn_comparison_report.py": "S-N curve comparison plots; no verdict",
    "structural/fatigue_apps/cli_load_scaling.py": _NOT_YET,
    "structural/fatigue_apps/validate_load_scaling_interactive.py": "interactive input() "
    "script; left open in the PRO-112 audit",
    "workflows/installation_envelope_dashboard.py": _NOT_YET,
    "workflows/installation_envelope_pdf.py": _NOT_YET + "; PDF output",
    "workflows/installation_full_report.py": _NOT_YET,
    "workflows/installation_full_report_pdf.py": _NOT_YET + "; PDF output",
    "workflows/installation_partial_report.py": _NOT_YET,
    "workflows/installation_pdf_appendices.py": _NOT_YET + "; PDF output",
    "workflows/installation_replay_report.py": _NOT_YET,
    "workflows/openfoam_batch_config.py": _DECK,
    "workflows/vessel_capability_report.py": _NOT_YET + "; renders through "
    "vessel_capability_layout (probed above)",
    "workflows/vessel_capability_snapshot.py": _NOT_YET + "; renders through "
    "vessel_capability_layout (probed above)",
}


def _writer_modules() -> dict[str, list[str]]:
    found: dict[str, list[str]] = {}
    for folder in WRITER_FOLDERS:
        for path in sorted(folder.glob("*.py")):
            tree = ast.parse(path.read_text(encoding="utf-8"), filename=str(path))
            names = [
                node.name
                for node in ast.walk(tree)
                if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef))
                and _WRITER_NAME.match(node.name)
            ]
            if names:
                found[path.relative_to(SRC).as_posix()] = sorted(set(names))
    return found


def test_new_writer_modules_are_registered():
    registered = {
        Path(*module.split(".")[1:]).with_suffix(".py").as_posix()
        for w in WRITERS
        for module in (w.module, *w.also)
    }
    found = _writer_modules()
    missing = {
        module: names
        for module, names in found.items()
        if module not in registered and module not in EXCLUDED
    }
    assert not missing, (
        "writer modules not registered in tests/contracts/test_report_writers_never_pass.py "
        f"(add a probe to WRITERS, or an EXCLUDED entry with the reason): {missing}"
    )
    stale = sorted(set(EXCLUDED) - set(found))
    assert not stale, f"EXCLUDED entries with no writer module any more: {stale}"


def test_registered_writer_functions_exist():
    for writer in WRITERS:
        path = SRC / Path(*writer.module.split(".")[1:]).with_suffix(".py")
        source = path.read_text(encoding="utf-8")
        for name in writer.functions:
            assert re.search(rf"^\s*def {re.escape(name)}\(", source, re.M), (
                f"{writer.key}: {writer.module} has no function {name}"
            )


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(pytest.main([__file__, "-q"]))
