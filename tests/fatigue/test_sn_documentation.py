"""Regression checks for the S-N demo plots and VIV weld-class guide."""

import json
import re
from pathlib import Path

import numpy as np
import plotly.graph_objects as go
import pytest

from digitalmodel.fatigue import sn_library_api as api
from digitalmodel.fatigue.c203_sn_tables import BILINEAR


DOCS = Path(__file__).resolve().parents[2] / "docs"
NOTEBOOK = DOCS / "notebooks" / "fatigue-sn-library-demo.ipynb"


@pytest.fixture
def run_plot(monkeypatch):
    cells = json.loads(NOTEBOOK.read_text(encoding="utf-8"))["cells"]
    monkeypatch.setattr(go.Figure, "show", lambda self: None)

    def run(cell_id, **overrides):
        cell = next(cell for cell in cells if cell["id"] == cell_id)
        namespace = dict(np=np, go=go, compare_curves=api.compare_curves,
                         get_curve=api.get_curve, calculate_endurance=api.calculate_endurance)
        namespace.update(overrides)
        exec("".join(cell["source"]), namespace)
        return namespace

    return run


def test_class_d_comparison(run_plot):
    traces = run_plot("b949e12b")["fig"].data
    assert [trace.name for trace in traces] == [
        "DNV-RP-C203:D:air", "BS7608:D:air (library demonstration, transition unverified)",
    ]


def test_class_d_comparison_hover_includes_warning(run_plot):
    bs = run_plot("b949e12b")["fig"].data[1]
    assert "transition unverified" in bs.name
    assert "%{fullData.name}" in bs.hovertemplate


def test_environment_plot_includes_all_three_environments(run_plot):
    traces = run_plot("edadadb9")["fig_env"].data
    assert [(trace.name, trace.meta) for trace in traces] == [
        ("Air", "DNV-RP-C203:D:air"),
        ("Seawater with CP", "DNV-RP-C203:D:seawater_cp"),
        ("Free Corrosion", "DNV-RP-C203:D:free_corrosion"),
    ]


def test_explorer_plots_both_families(run_plot):
    traces = run_plot("09d3b5af")["fig_all"].data
    expected = [
        *(f"DNV-RP-C203 {cls}" for cls in ("B1", "C", "D", "E", "F", "F3", "W3")),
        "BS7608 C", "BS7608 D (library demonstration, transition unverified)",
        *(f"BS7608 {cls}" for cls in ("E", "F", "F2", "G")),
        "BS7608 W1 (before #4258, endurance was overstated at 500 MPa)",
    ]
    assert [trace.name for trace in traces] == expected


def test_explorer_w1_hover_shows_qualified_name(run_plot):
    traces = run_plot("09d3b5af")["fig_all"].data
    w1 = next(trace for trace in traces if trace.name.startswith("BS7608 W1"))
    assert "%{fullData.name}" in w1.hovertemplate
    assert w1.name == "BS7608 W1 (before #4258, endurance was overstated at 500 MPa)"


def test_explorer_propagates_missing_key(run_plot):
    def missing(cid):
        raise KeyError(cid)

    with pytest.raises(KeyError, match="DNV-RP-C203:B1:air"):
        run_plot("09d3b5af", get_curve=missing)


@pytest.mark.parametrize("cell_id", ["b949e12b", "edadadb9", "09d3b5af"])
def test_plot_detects_missing_traces(run_plot, monkeypatch, cell_id):
    monkeypatch.setattr(go.Figure, "add_trace", lambda self, trace: self)
    with pytest.raises(AssertionError):
        run_plot(cell_id)


def test_viv_air_class_list_matches_c203():
    guide = (DOCS / "domains/viv/VIV_ANALYSIS_IMPLEMENTATION.md").read_text(encoding="utf-8")
    section = guide.split("**Available S-N Curves**", 1)[1].split("**Fatigue Life**", 1)[0]
    assert "DNV-RP-C203" in section
    assert "Fatigue Design of Offshore Steel Structures" in section
    assert "October 2011" in section
    assert "section 2.4, S-N curves, Table 2-1" in section
    assert "consult the cited edition for coefficients" in section
    rows = [line.strip("|").split("|") for line in section.splitlines() if line.startswith("| DNV-")]
    classes = ("B1", "B2", "C", "C1", "C2", "D", "E", "F", "F1", "F3", "G", "W1", "W2", "W3")
    assert [[field.strip() for field in row] for row in rows] == [
        [f"DNV-{cls}", f"`DNV-RP-C203:{cls}:air`"] for cls in classes
    ]
    assert set(classes) == set(BILINEAR)
    for cls in classes:
        assert api.get_curve(f"DNV-RP-C203:{cls}:air").weld_class == cls
    assert not re.search(r"\|\s*(?:m1|log10\(a1\))\s*\|", section)
    assert "offshore wind" not in section.lower()


def test_viv_class_d_is_only_an_api_input_example():
    guide = (DOCS / "domains/viv/VIV_ANALYSIS_IMPLEMENTATION.md").read_text(encoding="utf-8")
    section = guide.split("### 4. VIV Fatigue Analysis", 1)[1].split("## Standards Compliance", 1)[0]
    assert "plated details" in section
    assert "tubular joints require the separate T-curve route" in section
    assert "outside weld toe" in section
    assert "separate weld root assessment" in section
    assert "section 3.3.3 and Appendix D.10" in section
    example = section.split("**Illustrative Example**", 1)[1]
    assert "API input example" in example
    assert 'sn_curve="DNV-D"' in example
    assert "5-50 years" not in example


def test_riser_example_limits_class_d_and_life_output():
    guide = (DOCS / "domains/viv/VIV_ANALYSIS_IMPLEMENTATION.md").read_text(encoding="utf-8")
    example = guide.split("### Example 3", 1)[1].split("### Example 4", 1)[0]
    assert 'sn_curve="DNV-D"' in example
    assert "illustrative API input" in example
    assert "weld detail and stress basis" in example
    assert "duration_hours=hours" in example
    assert "Illustrative life" in example
    assert "Design Life" not in example


def test_viv_guide_cites_adapter_and_limits_weld_qualification():
    guide = (DOCS / "domains/viv/VIV_ANALYSIS_IMPLEMENTATION.md").read_text(encoding="utf-8")
    reference = guide.split('3. **DNV-RP-C203**', 1)[1].split('4. **API RP 2A**', 1)[0]
    assert "(October 2011)" in reference
    assert "2016" not in reference
    assert "sn_parameters.py" in reference and "SN_CITATION" in reference
    assert "Table 2-1" in reference and "class D endurance" in reference
    assert "do not qualify a particular weld" in reference


def test_notebook_states_library_limits():
    cells = json.loads(NOTEBOOK.read_text(encoding="utf-8"))["cells"]
    sources = {cell["id"]: "".join(cell["source"]) for cell in cells}
    assert "library transition count" in sources["b949e12b"]
    assert "not a qualified design curve" in sources["09d3b5af"]
    assert "pending" not in sources["09d3b5af"]
    assert all(cell.get("execution_count") is None and not cell.get("outputs") for cell in cells)
