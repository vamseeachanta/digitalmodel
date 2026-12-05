"""Wave fatigue life plot names in FatigueAnalysisComponents (issue 4349)."""

import sys
import types

import pandas as pd

import digitalmodel.infrastructure.utils.visualization.visualizations as viz_module
from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis_components import (
    FatigueAnalysisComponents,
)


class FakeReadData:
    def superseded_xlsx_to_df_by_keyword_search(self, customdata):
        return pd.DataFrame({
            "Arc Length": [0.0, 10.0],
            "Life (years)": [400.0, 200.0],
            "S-N Curve": ["D", "D"],
        })


class FakeSaveData:
    def saveDataFrame(self, df, file_name):
        pass


class FakeVisualization:
    calls = []

    def plotCustomFatigue(self, df, customdata):
        FakeVisualization.calls.append(customdata)

    def plotCustomFatigueComparison(self, df_array, customdata, cfg):
        pass

    def from_df_get_plot(self, df, plt_settings):
        pass


def test_fatigue_life_plot_file_name_uses_reading_set_basename(monkeypatch, tmp_path):
    # A fake module, not the real one: the real data.py has non-raw '\d' strings
    # that the error warning policy turns into a SyntaxError on Python 3.12.
    data_name = "digitalmodel.infrastructure.utils.data"
    fake_data = types.ModuleType(data_name)
    fake_data.ReadData = FakeReadData
    fake_data.SaveData = FakeSaveData
    monkeypatch.setitem(sys.modules, data_name, fake_data)
    monkeypatch.setattr(viz_module, "Visualization", FakeVisualization)
    FakeVisualization.calls = []
    plot_settings = {
        "PltSupTitle": "", "PltTitle": "", "PltXLabel": "", "PltYLabel": "",
        "PltLabel": ["D"], "LifeLimit": 100, "XLimRanges": None, "YLimRanges": None,
        "LineStyles": None, "Colors": None,
    }
    cfg = {
        "default": {"plot_fatigue_life": True, "plot_damage_distribution": True},
        "Analysis": {"result_folder": "results/", "file_name": "wave"},
        "FatigueLifeReadingSets": [{
            "io": str(tmp_path / "case_a.xlsx"), "sheet_name": "S", "KeyWords": [],
            "RowsToSkip": 0, "RowsToRead": 2, "Columns": 3, "FactorOfSafety": 2,
            "Label": ["D"],
        }],
        "FatigueLifePlotSettings": plot_settings,
        "DamageContribution": {"ReadingSets": [], "viz": {}},
    }

    FatigueAnalysisComponents(cfg).orcaflex_wave_fatigue_analysis()

    assert [call["FileName"] for call in FakeVisualization.calls] == ["results/case_a"]
