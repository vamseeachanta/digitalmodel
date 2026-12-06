"""SaveData.DataFrameArray_To_xlsx_openpyxl closes the workbook on success and on failure.

Leftover from the #4508 review, filed on issue #4349.
"""

import warnings
from weakref import WeakSet
from zipfile import ZipFile

import pandas as pd
import pytest
from openpyxl import load_workbook
from pandas.io.formats.excel import ExcelFormatter

with warnings.catch_warnings():
    # data.py carries pre-existing non-raw Windows path literals ("\d", "\o")
    # whose compile-time SyntaxWarning the repo's "error" filter would raise.
    warnings.simplefilter("ignore", SyntaxWarning)
    from digitalmodel.infrastructure.utils.data import SaveData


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


def test_array_writer_saves_all_sheets(tmp_path, close_calls):
    path = tmp_path / "ok.xlsx"
    SaveData().DataFrameArray_To_xlsx_openpyxl(
        _frames(), {"FileName": str(path), "SheetNames": ["s1", "s2"]}
    )

    assert len(close_calls) == 1
    assert close_calls[0].closed
    assert load_workbook(path).sheetnames == ["s1", "s2"]


def test_array_writer_closes_when_a_sheet_name_is_rejected(tmp_path, close_calls):
    path = tmp_path / "bad.xlsx"
    # openpyxl rejects "[" and "]" in sheet titles.
    with pytest.raises(ValueError, match="Invalid character"):
        SaveData().DataFrameArray_To_xlsx_openpyxl(
            _frames(), {"FileName": str(path), "SheetNames": ["s1", "LML[1]"]}
        )

    assert len(close_calls) == 1
    assert close_calls[0].closed
    workbook = load_workbook(path)
    assert list(workbook["s1"].values) == [(None, "a"), (0, 1), (1, 2)]


def test_array_writer_preserves_first_frame_error(tmp_path, close_calls):
    frame = pd.DataFrame(index=pd.RangeIndex(ExcelFormatter.max_rows + 1))
    data = {"FileName": str(tmp_path / "oversized.xlsx"), "SheetNames": ["s1"]}

    with pytest.raises(ValueError, match="This sheet is too large"):
        SaveData().DataFrameArray_To_xlsx_openpyxl([frame], data)

    assert len(close_calls) == 1
    assert close_calls[0].closed


def test_array_writer_propagates_save_error(tmp_path, close_calls, monkeypatch):
    data = {"FileName": str(tmp_path / "empty.xlsx"), "SheetNames": []}
    archives = WeakSet()

    def track_archive(*args, **kwargs):
        archive = ZipFile(*args, **kwargs)
        archives.add(archive)
        return archive

    monkeypatch.setattr("openpyxl.writer.excel.ZipFile", track_archive)
    with pytest.raises(IndexError) as caught:
        SaveData().DataFrameArray_To_xlsx_openpyxl([], data)

    assert "At least one sheet must be visible" in str(caught.value)
    assert len(close_calls) == 1
    assert close_calls[0].closed
    # Retaining the exception must not keep a ZIP waiting to write to the closed output.
    assert all(archive.fp is None for archive in archives)
