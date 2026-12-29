"""Check plotted engineering values before rasterisation."""

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.custom.API579.plotContourf import plotContourf
from digitalmodel.asset_integrity.custom.API579.plotCustom import plotCustom as api
from digitalmodel.asset_integrity.custom.ASMEB31.plotCustom import plotCustom as asme


@pytest.fixture
def grid():
    return pd.DataFrame([[1., 2.], [3., 4.]], columns=[10, 20], index=[100, 200])


@pytest.fixture
def settings(monkeypatch):
    monkeypatch.setattr(plt, "savefig", lambda *a, **kw: None)
    fig = plt.figure()
    yield dict(PltSupTitle="", PltTitle="", PltXLabel="", PltYLabel="", FileName="probe",
               PltColumns=[10, 20], Label=["P"], TextFields=[], YLim=None,
               PltShowContourLines=True, PltLims=dict(xlim=None, ylim=None, zlim=None),
               PltOrigin="lower", DataFrameRowReversed=False)
    plt.close(fig)


@pytest.mark.parametrize("plot,limit", [(api, [5]), (api, [{"Outer_Pipe": 5}]), (asme, 5)])
def test_line_values(grid, settings, plot, limit):
    axes = plt.gca()
    plot(grid, dict(settings, Axhline=limit))
    assert list(axes.lines[0].get_ydata()) == [2, 4]
    assert list(axes.lines[1].get_ydata()) == [5, 5]


@pytest.mark.parametrize("plot", [api, asme])
@pytest.mark.parametrize("bad", ["5", True, np.nan, None, []])
def test_invalid_limit(grid, settings, plot, bad):
    with pytest.raises(ValueError, match="Axhline"):
        plot(grid, dict(settings, Axhline=[bad] if plot is api else bad))


@pytest.mark.parametrize("plot", [api, asme, plotContourf])
@pytest.mark.parametrize("kind", ["text", "flag", "empty", "missing"])
def test_unusable_plot_values(grid, settings, plot, kind):
    data = {"text": grid.astype(str), "flag": grid.astype(bool),
            "empty": grid.iloc[:0], "missing": grid * np.nan}[kind]
    with pytest.raises(ValueError):
        plot(data, dict(settings, Axhline=[5] if plot is api else 5))


def test_heatmap_uses_column_x_and_row_y(grid, monkeypatch):
    pytest.importorskip("bokeh")
    from digitalmodel.asset_integrity.custom.API579 import plotHeatMap as heat

    figures = []
    make = heat.figure

    def capture(**kw):
        figures.append(make(**kw))
        return figures[-1]

    monkeypatch.setattr(heat, "figure", capture)
    monkeypatch.setattr(heat, "output_file", lambda *args: None)
    data = dict(FileName="probe", Title="", Columns_Name="x", Index_Name="y")
    heat.plotHeatMap(grid, data)
    assert figures[0].x_range.factors == ["10", "20"]
    assert figures[0].y_range.factors == ["100", "200"]


def test_heatmap_requires_cells():
    pytest.importorskip("bokeh")
    from digitalmodel.asset_integrity.custom.API579.plotHeatMap import plotHeatMap

    with pytest.raises(ValueError):
        plotHeatMap(pd.DataFrame(), {})
