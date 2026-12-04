"""Regression checks for the S-N demo plots and VIV weld-class guide."""

import json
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


def test_explorer_plots_both_families(run_plot):
    traces = run_plot("09d3b5af")["fig_all"].data
    expected = [
        *(f"DNV-RP-C203 {cls}" for cls in ("B1", "C", "D", "E", "F", "F3", "W3")),
        *(f"BS7608 {cls}" for cls in ("C", "D", "E", "F", "F2", "G", "W1")),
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


def test_viv_air_table_matches_c203():
    guide = (DOCS / "domains/viv/VIV_ANALYSIS_IMPLEMENTATION.md").read_text(encoding="utf-8")
    section = guide.split("**Available S-N Curves**", 1)[1].split("**Fatigue Life**", 1)[0]
    assert "DNV-RP-C203, October 2011, Table 2-1" in section
    rows = [line.strip("|").split("|") for line in section.splitlines() if line.startswith("| DNV-")]
    assert {name.strip(): (float(m1), float(log_a1)) for name, m1, log_a1 in rows} == {
        f"DNV-{cls}": (row.m1, row.log_a1_air) for cls, row in BILINEAR.items()
    }
    assert "offshore wind" not in section.lower()
