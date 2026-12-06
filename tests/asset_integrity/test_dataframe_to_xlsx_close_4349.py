"""asset_integrity DataFrame_To_xlsx.DataFrameArray_To_xlsx_openpyxl closes its writer (#4349).

The live function (used by API579_components for the LML summary workbook)
called pandas' private writer._save() and passed sheet names positionally.
It must write a complete new workbook through the public close().
"""

import pandas as pd

from digitalmodel.asset_integrity.common import DataFrame_To_xlsx as module

FRAMES = [pd.DataFrame({"a": [1, 2]}), pd.DataFrame({"b": [3.5]})]


def test_array_writes_every_sheet_and_reads_back(tmp_path):
    path = tmp_path / "lml.xlsx"
    module.DataFrameArray_To_xlsx_openpyxl(FRAMES, {"FileName": str(path), "SheetNames": ["S1", "S2"]})
    sheets = pd.read_excel(path, sheet_name=None, index_col=0)
    assert list(sheets) == ["S1", "S2"]
    for got, want in zip(sheets.values(), FRAMES):
        pd.testing.assert_frame_equal(got, want)


def test_array_replaces_an_existing_workbook(tmp_path):
    path = tmp_path / "lml.xlsx"
    pd.DataFrame({"z": [0]}).to_excel(path, sheet_name="Old")
    module.DataFrameArray_To_xlsx_openpyxl(FRAMES, {"FileName": str(path), "SheetNames": ["S1", "S2"]})
    assert list(pd.read_excel(path, sheet_name=None)) == ["S1", "S2"]


def test_writer_is_closed_through_the_public_api(tmp_path, monkeypatch):
    closed = []
    original = pd.ExcelWriter.close

    def spy(self):
        closed.append(True)
        return original(self)

    monkeypatch.setattr(pd.ExcelWriter, "close", spy)
    module.DataFrameArray_To_xlsx_openpyxl(FRAMES, {"FileName": str(tmp_path / "x.xlsx"), "SheetNames": ["S1", "S2"]})
    assert closed == [True]
