"""DataFrame-array Excel writers close the workbook on success and on failure.

Leftover from the #4508 review, filed on issue #4349.
"""

import pandas as pd
import pytest
from openpyxl import load_workbook
from pandas.io.formats.excel import ExcelFormatter

from digitalmodel.asset_integrity.common import DataFrame_To_xlsx as dfx
from digitalmodel.asset_integrity.common.data import SaveData


@pytest.fixture
def close_calls(monkeypatch):
    calls = []
    original = pd.ExcelWriter.close

    def spy(self):
        calls.append(self._handles.handle)
        return original(self)

    monkeypatch.setattr(pd.ExcelWriter, "close", spy)
    return calls


def _frames():
    return [pd.DataFrame({"a": [1, 2]}), pd.DataFrame({"b": [3, 4]})]


WRITERS = [
    pytest.param(dfx.DataFrameArray_To_xlsx_openpyxl, id="DataFrame_To_xlsx"),
    pytest.param(SaveData().DataFrameArray_To_xlsx_openpyxl, id="SaveData"),
]


@pytest.mark.parametrize("writer", WRITERS)
def test_array_writer_saves_all_sheets(writer, tmp_path, close_calls):
    path = tmp_path / "ok.xlsx"
    writer(_frames(), {"FileName": str(path), "SheetNames": ["s1", "s2"]})

    assert len(close_calls) == 1
    assert close_calls[0].closed
    assert load_workbook(path).sheetnames == ["s1", "s2"]


@pytest.mark.parametrize("writer", WRITERS)
def test_array_writer_closes_when_a_sheet_name_is_rejected(writer, tmp_path, close_calls):
    path = tmp_path / "bad.xlsx"
    # openpyxl rejects "[" and "]" in sheet titles.
    with pytest.raises(ValueError, match="Invalid character"):
        writer(_frames(), {"FileName": str(path), "SheetNames": ["s1", "LML[1]"]})

    assert len(close_calls) == 1
    assert close_calls[0].closed
    workbook = load_workbook(path)
    assert list(workbook["s1"].values) == [(None, "a"), (0, 1), (1, 2)]


@pytest.mark.parametrize("writer", WRITERS)
def test_array_writer_preserves_first_frame_error(writer, tmp_path, close_calls):
    frame = pd.DataFrame(index=pd.RangeIndex(ExcelFormatter.max_rows + 1))
    data = {"FileName": str(tmp_path / "oversized.xlsx"), "SheetNames": ["s1"]}

    with pytest.raises(ValueError, match="This sheet is too large"):
        writer([frame], data)

    assert len(close_calls) == 1
    assert close_calls[0].closed


@pytest.mark.parametrize("writer", WRITERS)
def test_array_writer_propagates_save_error(writer, tmp_path, close_calls):
    data = {"FileName": str(tmp_path / "empty.xlsx"), "SheetNames": []}

    with pytest.raises(IndexError, match="At least one sheet must be visible"):
        writer([], data)

    assert len(close_calls) == 1
    assert close_calls[0].closed
