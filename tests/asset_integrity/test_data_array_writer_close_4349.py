"""asset_integrity SaveData.DataFrameArray_To_xlsx_openpyxl under pandas 2 (#4349).

The method called writer.save(), which pandas 2 removed, so it raised
AttributeError, including from its live caller
VisualizationComponents.save_raw_data. The method writes a complete new
workbook ("Opening new workbook"); an existing file is replaced, as before
pandas 2 and as in the infrastructure copy fixed by #4494.
"""

from types import SimpleNamespace

import pandas as pd

from digitalmodel.asset_integrity.common.data import SaveData
from digitalmodel.asset_integrity.common.visualization_components import VisualizationComponents

FRAMES = [pd.DataFrame({"a": [1, 2]}), pd.DataFrame({"b": [3.5]})]


def read_all(path):
    return pd.read_excel(path, sheet_name=None, index_col=0)


def test_array_writes_every_sheet_and_reads_back(tmp_path):
    path = tmp_path / "array.xlsx"
    SaveData().DataFrameArray_To_xlsx_openpyxl(FRAMES, {"FileName": str(path), "SheetNames": ["S1", "S2"]})
    sheets = read_all(path)
    assert list(sheets) == ["S1", "S2"]
    for got, want in zip(sheets.values(), FRAMES):
        pd.testing.assert_frame_equal(got, want)


def test_array_replaces_an_existing_workbook(tmp_path):
    # Whole-workbook writer by design: a stale sheet does not survive.
    path = tmp_path / "array.xlsx"
    pd.DataFrame({"z": [0]}).to_excel(path, sheet_name="Old")
    SaveData().DataFrameArray_To_xlsx_openpyxl(FRAMES, {"FileName": str(path), "SheetNames": ["S1", "S2"]})
    assert list(read_all(path)) == ["S1", "S2"]


class _Cfg(dict):
    pass


def test_visualization_save_raw_data_writes_the_workbook(tmp_path):
    cfg = _Cfg(Analysis={"result_folder": str(tmp_path) + "/", "file_name": "raw"})
    cfg.default = {"input_data": {
        "save": {"flag": True, "to_csv": False, "to_xlsx": True},
        "sets": [{"label": "S1"}, {"label": "S2"}],
    }}
    components = VisualizationComponents(cfg)
    components.dbe = SimpleNamespace(input_data_S1=FRAMES[0], input_data_S2=FRAMES[1])
    components.save_raw_data()
    sheets = read_all(tmp_path / "raw.xlsx")
    assert list(sheets) == ["S1", "S2"]
    pd.testing.assert_frame_equal(sheets["S2"], FRAMES[1])
