"""SaveData xlsx writers produce a readable workbook under pandas 2 (#4349).

pandas 2 removed ``ExcelWriter.save()``; each writer must call ``close()``.
"""

import warnings

import pandas as pd
import pytest

pytest.importorskip("openpyxl")

# data.py carries unrelated invalid escape sequences in sample paths (#4489);
# under the repository ``filterwarnings = error`` policy they block the import.
with warnings.catch_warnings():
    warnings.simplefilter("ignore", SyntaxWarning)
    from digitalmodel.infrastructure.utils.data import SaveData


def _frame():
    return pd.DataFrame({"a": [1, 2], "b": [3.5, 4.5]})


def test_xlsxwriter_writes_readable_sheet(tmp_path):
    pytest.importorskip("xlsxwriter")
    path = tmp_path / "out.xlsx"
    SaveData().DataFrame_To_xlsx_xlsxwriter(
        _frame(), {"FileName": str(path), "SheetName": "S1"}
    )
    back = pd.read_excel(path, sheet_name="S1", index_col=0)
    pd.testing.assert_frame_equal(back, _frame())


def test_openpyxl_new_file_writes_readable_sheet(tmp_path):
    path = tmp_path / "out.xlsx"
    SaveData().DataFrame_To_xlsx_openpyxl(
        _frame(), {"FileName": str(path), "SheetName": "S1"}
    )
    back = pd.read_excel(path, sheet_name="S1", index_col=0)
    pd.testing.assert_frame_equal(back, _frame())


def test_openpyxl_existing_file_keeps_other_sheets(tmp_path):
    path = tmp_path / "out.xlsx"
    other = pd.DataFrame({"z": [9]})
    other.to_excel(path, sheet_name="Keep")
    SaveData().DataFrame_To_xlsx_openpyxl(
        _frame(), {"FileName": str(path), "SheetName": "S1"}
    )
    sheets = pd.read_excel(path, sheet_name=None, index_col=0)
    assert set(sheets) == {"Keep", "S1"}
    pd.testing.assert_frame_equal(sheets["Keep"], other)
    pd.testing.assert_frame_equal(sheets["S1"], _frame())


def test_array_writer_writes_all_sheets(tmp_path):
    path = tmp_path / "out.xlsx"
    other = pd.DataFrame({"z": [9]})
    SaveData().DataFrameArray_To_xlsx_openpyxl(
        [_frame(), other], {"FileName": str(path), "SheetNames": ["S1", "S2"]}
    )
    sheets = pd.read_excel(path, sheet_name=None, index_col=0)
    assert list(sheets) == ["S1", "S2"]
    pd.testing.assert_frame_equal(sheets["S1"], _frame())
    pd.testing.assert_frame_equal(sheets["S2"], other)
