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
    assert [trace.name for trace in traces] == ["DNV-RP-C203:D:air", "BS7608:D:air"]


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
        *(f"BS7608 {cls}" for cls in ("C", "D", "E", "F", "F2", "G")),
        "BS7608 W1 (unverified)",
    ]
    assert [trace.name for trace in traces] == expected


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


def test_viv_guide_states_detail_scope_and_edition():
    guide = (DOCS / "domains/viv/VIV_ANALYSIS_IMPLEMENTATION.md").read_text(encoding="utf-8")
    section = guide.split("### 4. VIV Fatigue Analysis", 1)[1].split("## Standards Compliance", 1)[0]
    assert "plated details" in section
    assert "tubular joints require the separate T-curve route" in section
    assert "assumed plated welded detail" in section
    reference = guide.split('3. **DNV-RP-C203**', 1)[1].split('4. **API RP 2A**', 1)[0]
    assert "(October 2011)" in reference
    assert "2016" not in reference
    assert "not independently verified" in reference


def test_notebook_states_library_limits():
    cells = json.loads(NOTEBOOK.read_text(encoding="utf-8"))["cells"]
    sources = {cell["id"]: "".join(cell["source"]) for cell in cells}
    assert "library transition count" in sources["b949e12b"]
    assert "not a qualified design curve" in sources["09d3b5af"]
    assert all(cell.get("execution_count") is None and not cell.get("outputs") for cell in cells)
