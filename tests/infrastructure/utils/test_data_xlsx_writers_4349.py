"""SaveData single-DataFrame xlsx writers under pandas 2 (#4349, #4494 review P3).

Both methods called writer.save(), which pandas 2 removed. The xlsxwriter method
also lacked self and a pandas import; the openpyxl method raised on a new file
and, with only save() -> close(), would overwrite an existing workbook and drop
its other sheets. Each method must write a new file that reads back, and the
openpyxl method must add or replace one sheet while keeping the others.
"""

import pandas as pd
import pytest

from digitalmodel.infrastructure.utils.data import SaveData

DF = pd.DataFrame({"a": [1, 2], "b": [3.5, 4.5]})


def read(path, sheet):
    return pd.read_excel(path, sheet_name=sheet, index_col=0)


@pytest.mark.parametrize("method", ["DataFrame_To_xlsx_xlsxwriter", "DataFrame_To_xlsx_openpyxl"])
def test_new_file_reads_back(tmp_path, method):
    path = tmp_path / "new.xlsx"
    getattr(SaveData(), method)(DF, {"FileName": str(path), "SheetName": "S"})
    pd.testing.assert_frame_equal(read(path, "S"), DF)


def test_openpyxl_existing_workbook_keeps_other_sheets(tmp_path):
    path = tmp_path / "existing.xlsx"
    old = pd.DataFrame({"z": [0, 9]})
    old.to_excel(path, sheet_name="Old")
    SaveData().DataFrame_To_xlsx_openpyxl(DF, {"FileName": str(path), "SheetName": "S"})
    assert list(pd.read_excel(path, sheet_name=None)) == ["Old", "S"]
    pd.testing.assert_frame_equal(read(path, "Old"), old)
    pd.testing.assert_frame_equal(read(path, "S"), DF)


def test_openpyxl_existing_sheet_is_replaced(tmp_path):
    path = tmp_path / "existing.xlsx"
    with pd.ExcelWriter(path) as writer:
        pd.DataFrame({"z": [0]}).to_excel(writer, sheet_name="Old")
        pd.DataFrame({"a": [7]}).to_excel(writer, sheet_name="S")
    SaveData().DataFrame_To_xlsx_openpyxl(DF, {"FileName": str(path), "SheetName": "S"})
    assert list(pd.read_excel(path, sheet_name=None)) == ["Old", "S"]
    pd.testing.assert_frame_equal(read(path, "S"), DF)
