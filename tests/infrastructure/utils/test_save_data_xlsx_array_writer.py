"""SaveData.DataFrameArray_To_xlsx_openpyxl closes the workbook on success and on failure.

Leftover from the #4508 review, filed on issue #4349.
"""

import warnings

import pandas as pd
import pytest
from openpyxl import load_workbook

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
        calls.append(self)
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
    assert load_workbook(path).sheetnames == ["s1", "s2"]


def test_array_writer_closes_when_a_sheet_name_is_rejected(tmp_path, close_calls):
    path = tmp_path / "bad.xlsx"
    # openpyxl rejects "[" and "]" in sheet titles.
    with pytest.raises(ValueError):
        SaveData().DataFrameArray_To_xlsx_openpyxl(
            _frames(), {"FileName": str(path), "SheetNames": ["s1", "LML[1]"]}
        )

    assert len(close_calls) == 1
