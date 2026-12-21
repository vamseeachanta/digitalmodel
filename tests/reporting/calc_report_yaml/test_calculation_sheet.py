"""Rendered front pages use only the saved check results and sources."""

import json
from copy import deepcopy
from pathlib import Path

import pandas as pd
import plotly.graph_objects as go
import pytest

from .conftest import REPO_ROOT

ROOT = Path(REPO_ROOT)


def front(page):
    assert "@media print" in page
    assert "break-before:page" in page
    first, appendix = page.split('<h2 class="sheet-appendix">')
    assert "Appendix" in appendix and "Methodology" in appendix
    assert "<th>Source</th>" in first
    return first.split('<div class="calculation-sheet">')[1]


@pytest.mark.parametrize("stem,status,ratio", [
    # Worked examples: 0.032 × 10 = 0.32 and 4.921 × 3 = 14.763 (reported as 14.76).
    ("fatigue-scr-touchdown", "PASS", "0.32000"),
    ("fatigue-pipeline-girth-weld", "FAIL", "14.760"),
])
def test_saved_fatigue_reports(tmp_path, stem, status, ratio):
    from generate_calc_report import generate_report

    output = tmp_path / "report.html"
    generate_report(ROOT / "examples/reporting" / f"{stem}.yaml", output_path=output)
    sheet = front(output.read_text(encoding="utf-8"))
    assert f"Verdict</span><strong>{status}</strong>" in sheet
    assert f"Utilisation</span><strong>{ratio}</strong>" in sheet
    assert "Governing check</span><strong>Factored Damage</strong>" in sheet
    assert "Code spread" not in sheet  # two references, one damage check
    assert sheet.count("<tr>") == 8  # header and all seven input rows
    assert "<td>yr</td><td>not established</td>" in sheet
    if status == "PASS":
        assert "25.400</td><td>mm</td>" in sheet
        assert "<td>FEA hot-spot stress extraction</td>" in sheet
    else:
        assert "95238000</td><td>cycles</td>" in sheet


def test_cached_wall_sweep_uses_only_comparable_cases(tmp_path, monkeypatch):
    gtm = ROOT / "examples/demos/gtm"
    monkeypatch.syspath_prepend(str(gtm))
    import demo_02_wall_thickness_multicode as demo

    saved = json.loads((gtm / "results/demo_02_wall_thickness_results.json").read_text())
    rows = deepcopy(saved["results"])
    charts = [go.Figure() for _ in range(5)]
    page = demo.build_report(
        *charts, pd.DataFrame(saved["summary"]), rows, {}, len(rows),
        output_path=tmp_path / "wall.html",
    )
    assert rows == saved["results"]
    sheet = front(page)
    # Read by hand from the frozen demo_02 baseline, 508 mm OD at 10 MPa.
    assert "Verdict</span><strong>FAIL" in sheet
    assert "Utilisation</span><strong>3.4104" in sheet
    assert "Governing check</span><strong>DNV-ST-F101 · propagation buckling" in sheet
    assert "15.100</td><td>mm</td><td>Selected catalogue wall" in sheet
    assert "10.00</td><td>MPa</td><td>Pressure sweep" in sheet
    assert ("Code spread (utilisation) · API RP 1111 2.6988 · PD 8010-2 3.1811"
            " · DNV-ST-F101 3.4104") in sheet


def test_incomplete_checks_preserve_sources_and_precision(minimal_valid):
    from generate_calc_report import render_html, render_markdown

    data = minimal_valid
    data["inputs"][0].update(source="  ", unit="kg/m^3")
    check = data["outputs"][0]
    check.update(value=1.000001, pass_fail="FAIL", limit=1)
    data["outputs"].append(dict(check, value=None, pass_fail=None))
    original = deepcopy(data)
    md = render_markdown(data)
    html = render_html(data, md)
    for text in (html, md):
        assert "kg/m³" in text and "not established" in text
        assert "1.000001" in text and "FAIL" in text
    assert data == original
    check.update(value=0.5, pass_fail="pass")
    assert "Verdict</span><strong>not established" in render_html(data, "")


def test_computed_report_keeps_sheet_and_signoff(minimal_valid):
    from generate_calc_report import render_html, render_markdown
    from calc_report_html import ILLUSTRATIVE_EXAMPLE_LINE

    data = minimal_valid
    data["_computed_by"] = ["calculation.py"]
    data["metadata"].update(
        ai_assistance="Tool X reviewed inputs",
        independent_check={"method": "Hand check", "result": "Ratio confirmed"},
    )
    data["inputs"][0]["source"] = "https://example.org/load"
    original = deepcopy(data)
    markdown = render_markdown(data)
    page = render_html(data, markdown)
    assert 'class="calculation-sheet"' in page
    for output in (markdown, page):
        assert ILLUSTRATIVE_EXAMPLE_LINE not in output
        assert "Tool X reviewed inputs" in output
        assert "https://example.org/load" in output
        assert "Hand check — Ratio confirmed" in output
    assert data == original


def test_mudmat_case_preserves_marginal_verdict(tmp_path, monkeypatch):
    gtm = ROOT / "examples/demos/gtm"
    monkeypatch.syspath_prepend(str(gtm))
    import demo_03_deepwater_mudmat_installation as demo

    saved = json.loads((gtm / "results/demo_03_mudmat_installation_results.json").read_text())
    rows = saved["cases"]
    page = demo.build_report(
        *(go.Figure() for _ in range(5)), pd.DataFrame(saved["summary"]), rows, len(rows),
        output_path=tmp_path / "mudmat.html",
    )
    sheet = front(page)
    # Saved design hook load / crane capacity = 7092.2 / 7845.3 ≈ 0.9040.
    assert "Verdict</span><strong>MARGINAL" in sheet
    assert "Utilisation</span><strong>0.90400" in sheet
    assert "Governing check</span><strong>Splash zone" in sheet
    assert "1025</td><td>kg/m³</td><td>Sweep settings" in sheet
    assert "Code spread" not in sheet


def test_code_results_and_long_sources_are_retained(minimal_valid):
    from generate_calc_report import load_and_validate, render_html, render_markdown

    data = minimal_valid
    data["conclusions"] = {
        "adequacy": "Example comparison",
        "governing_check": "Load < capacity",
        "utilisation": 0.65,
        "code_utilisations": {"A & B": 0.65, "C": None},
    }
    source = "Example <source> " * 12
    data["inputs"].append(dict(data["inputs"][0], name="Second load", source=source))
    load_and_validate(data)
    page = render_html(data, render_markdown(data))
    sheet = front(page)
    assert "Code spread (utilisation) · A &amp; B 0.65000 · C not established" in sheet
    assert "Load &lt; capacity" in sheet
    assert "Second load" not in sheet
    assert page.count("Example &lt;source&gt;") == 12
    data["conclusions"]["code_utilisations"] = {"A": True}
    with pytest.raises(ValueError, match="code_utilisations"):
        load_and_validate(data)
