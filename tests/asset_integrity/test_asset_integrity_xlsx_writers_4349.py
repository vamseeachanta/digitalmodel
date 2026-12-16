"""asset_integrity xlsx writers under pandas 2 (#4349 leftovers from #4502).

SaveData in common/data.py called writer.save(), which pandas 2 removed; its
xlsxwriter method also lacked self and referenced an undefined wb. The
module-level writers in common/DataFrame_To_xlsx.py called the private
writer._save(), which writes but leaves the file handle open; the xlsxwriter
function referenced an undefined module-global wb. In both files the openpyxl
single-sheet writer raised on a new file and dropped the other sheets of an
existing workbook. Every writer must write a file that reads back, close its
writer, and the openpyxl single-sheet writer must add or replace one sheet
while keeping the others.
"""

import pandas as pd
import pytest

from digitalmodel.asset_integrity.common import DataFrame_To_xlsx as module_writers
from digitalmodel.asset_integrity.common.data import SaveData

DF = pd.DataFrame({"a": [1, 2], "b": [3.5, 4.5]})
DF2 = pd.DataFrame({"c": [5.25, 6.75]})

SINGLE = {
    "SaveData.xlsxwriter": lambda df, data: SaveData().DataFrame_To_xlsx_xlsxwriter(df, data),
    "SaveData.openpyxl": lambda df, data: SaveData().DataFrame_To_xlsx_openpyxl(df, data),
    "module.xlsxwriter": module_writers.DataFrame_To_xlsx_xlsxwriter,
    "module.openpyxl": module_writers.DataFrame_To_xlsx_openpyxl,
}
ARRAY = {
    "SaveData": lambda dfs, data: SaveData().DataFrameArray_To_xlsx_openpyxl(dfs, data),
    "module": module_writers.DataFrameArray_To_xlsx_openpyxl,
}
OPENPYXL_SINGLE = ["SaveData.openpyxl", "module.openpyxl"]


def read(path, sheet):
    return pd.read_excel(path, sheet_name=sheet, index_col=0)


@pytest.fixture
def close_calls(monkeypatch):
    """Record ExcelWriter.close() calls; the engine writers inherit it."""
    calls = []
    original = pd.ExcelWriter.close

    def spy(self):
        calls.append(type(self).__name__)
        return original(self)

    monkeypatch.setattr(pd.ExcelWriter, "close", spy)
    return calls


@pytest.mark.parametrize("name", list(SINGLE))
def test_single_writer_new_file_reads_back_and_closes(tmp_path, close_calls, name):
    path = tmp_path / "new.xlsx"
    SINGLE[name](DF, {"FileName": str(path), "SheetName": "S"})
    assert len(close_calls) == 1
    assert list(pd.read_excel(path, sheet_name=None)) == ["S"]
    pd.testing.assert_frame_equal(read(path, "S"), DF)


@pytest.mark.parametrize("name", list(ARRAY))
def test_array_writer_reads_back_and_closes(tmp_path, close_calls, name):
    path = tmp_path / "array.xlsx"
    ARRAY[name]([DF, DF2], {"FileName": str(path), "SheetNames": ["S1", "S2"]})
    assert len(close_calls) == 1
    assert list(pd.read_excel(path, sheet_name=None)) == ["S1", "S2"]
    pd.testing.assert_frame_equal(read(path, "S1"), DF)
    pd.testing.assert_frame_equal(read(path, "S2"), DF2)


@pytest.mark.parametrize("name", OPENPYXL_SINGLE)
def test_openpyxl_existing_workbook_keeps_other_sheets(tmp_path, name):
    path = tmp_path / "existing.xlsx"
    old = pd.DataFrame({"z": [0, 9]})
    old.to_excel(path, sheet_name="Old")
    SINGLE[name](DF, {"FileName": str(path), "SheetName": "S"})
    assert list(pd.read_excel(path, sheet_name=None)) == ["Old", "S"]
    pd.testing.assert_frame_equal(read(path, "Old"), old)
    pd.testing.assert_frame_equal(read(path, "S"), DF)


@pytest.mark.parametrize("name", OPENPYXL_SINGLE)
def test_openpyxl_existing_sheet_is_replaced(tmp_path, name):
    path = tmp_path / "existing.xlsx"
    with pd.ExcelWriter(path) as writer:
        pd.DataFrame({"z": [0]}).to_excel(writer, sheet_name="Old")
        pd.DataFrame({"a": [7]}).to_excel(writer, sheet_name="S")
    SINGLE[name](DF, {"FileName": str(path), "SheetName": "S"})
    assert list(pd.read_excel(path, sheet_name=None)) == ["Old", "S"]
    pd.testing.assert_frame_equal(read(path, "S"), DF)
