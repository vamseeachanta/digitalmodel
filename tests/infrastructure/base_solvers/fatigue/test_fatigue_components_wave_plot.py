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


def _patch_modules(monkeypatch, read_data_cls, viz_cls):
    data_name = "digitalmodel.infrastructure.utils.data"
    fake_data = types.ModuleType(data_name)
    fake_data.ReadData = read_data_cls
    fake_data.SaveData = FakeSaveData
    monkeypatch.setitem(sys.modules, data_name, fake_data)
    monkeypatch.setattr(viz_module, "Visualization", viz_cls)


class DamageReadData:
    """Damage table: rows 0-3 per-direction damage, row 4 totals; columns 0..19."""

    def superseded_xlsx_to_df_by_keyword_search(self, customdata):
        df = pd.DataFrame(0.0, index=range(5), columns=range(20))
        df.loc[4, 3:18] = 1.0
        df.loc[4, 5] = 10.0  # governing (maximum) total damage column
        df.loc[0:3, 5] = [2.0, 3.0, 1.0, 4.0]
        return df


class DamageVisualization(FakeVisualization):
    frames = []

    def from_df_get_plot(self, df, plt_settings):
        DamageVisualization.frames.append((df.copy(), plt_settings["file_name"]))


def test_damage_distribution_percent_by_direction(monkeypatch):
    # Direction A rows 0-1 (2, 3), direction B rows 2-3 (1, 4); total 10 in column 5.
    _patch_modules(monkeypatch, DamageReadData, DamageVisualization)
    DamageVisualization.frames = []
    cfg = {
        "default": {"plot_fatigue_life": False, "plot_damage_distribution": True},
        "Analysis": {"result_folder": "results/", "file_name": "wave"},
        "DamageContribution": {
            "ReadingSets": [{
                "io": "x.xlsx", "sheet_name": "S", "KeyWords": [], "RowsToSkip": 0,
                "RowsToRead": 5, "Columns": None, "label": "case_a", "viz": {},
                "direction_sets": {
                    "sets": [{"start_row": 0, "end_row": 1}, {"start_row": 2, "end_row": 3}],
                    "columns": ["A", "B"],
                },
            }],
            "viz": {},
        },
    }

    FatigueAnalysisComponents(cfg).orcaflex_wave_fatigue_analysis()

    by_direction, name = DamageVisualization.frames[0]
    assert name == "results/wave_damage_by_direction_0.png"
    assert by_direction["A"].tolist() == [20.0, 30.0]
    assert by_direction["B"].tolist() == [10.0, 40.0]
    summed, summed_name = DamageVisualization.frames[1]
    assert summed_name == "results/wave_damage_by_direction.png"
    assert summed["case_a"].to_dict() == {"A": 50.0, "B": 50.0}


def test_fatigue_life_only_run_does_not_touch_damage_settings(monkeypatch, tmp_path):
    _patch_modules(monkeypatch, FakeReadData, FakeVisualization)
    FakeVisualization.calls = []
    cfg = {
        "default": {"plot_fatigue_life": True, "plot_damage_distribution": False},
        "Analysis": {"result_folder": "results/", "file_name": "wave"},
        "FatigueLifeReadingSets": [{
            "io": str(tmp_path / "case_a.xlsx"), "sheet_name": "S", "KeyWords": [],
            "RowsToSkip": 0, "RowsToRead": 2, "Columns": 3, "FactorOfSafety": 2,
            "Label": ["D"],
        }],
        "FatigueLifePlotSettings": {
            "PltSupTitle": "", "PltTitle": "", "PltXLabel": "", "PltYLabel": "",
            "PltLabel": ["D"], "LifeLimit": 100, "XLimRanges": None, "YLimRanges": None,
            "LineStyles": None, "Colors": None,
        },
    }

    FatigueAnalysisComponents(cfg).orcaflex_wave_fatigue_analysis()

    assert [call["FileName"] for call in FakeVisualization.calls] == ["results/case_a"]
