from unittest.mock import Mock

import pandas as pd
import pytest
from openpyxl.utils.exceptions import IllegalCharacterError

from digitalmodel.asset_integrity.common.data import SaveData as IntegritySaveData
from digitalmodel.asset_integrity.common.DataFrame_To_xlsx import (
    DataFrameArray_To_xlsx_openpyxl,
)
from digitalmodel.infrastructure.utils.data import SaveData as InfrastructureSaveData


@pytest.mark.parametrize(
    "write_array",
    [
        DataFrameArray_To_xlsx_openpyxl,
        IntegritySaveData().DataFrameArray_To_xlsx_openpyxl,
        InfrastructureSaveData().DataFrameArray_To_xlsx_openpyxl,
    ],
    ids=["module", "asset-integrity", "infrastructure"],
)
def test_writer_closes_on_second_sheet_error(write_array, tmp_path, monkeypatch):
    first = pd.DataFrame({"value": [1]})
    second = pd.DataFrame({"value": [2]})
    error = ValueError("second sheet failed")
    fail = Mock(side_effect=error)
    monkeypatch.setattr(second, "to_excel", fail)
    destination = tmp_path / "output.xlsx"
    data = {"FileName": str(destination), "SheetNames": ["First", "Second"]}

    with pytest.raises(ValueError) as raised:
        write_array([first, second], data)

    assert raised.value is error
    fail.assert_called_once()
    writer = fail.call_args.args[0]
    assert list(writer.sheets) == ["First"]
    # The output file is closed, and the incomplete workbook is not saved.
    assert writer._handles.handle.closed
    assert destination.read_bytes() == b""


@pytest.mark.parametrize(
    "write_array",
    [
        DataFrameArray_To_xlsx_openpyxl,
        IntegritySaveData().DataFrameArray_To_xlsx_openpyxl,
        InfrastructureSaveData().DataFrameArray_To_xlsx_openpyxl,
    ],
    ids=["module", "asset-integrity", "infrastructure"],
)
def test_first_sheet_error_is_not_masked_by_close(write_array, tmp_path, monkeypatch):
    # No sheet exists yet, so ExcelWriter.close() itself raises
    # IndexError("At least one sheet must be visible"); the caller must still
    # see the original error (#4514 Codex review).
    first = pd.DataFrame({"value": [1]})
    error = ValueError("first sheet failed")
    monkeypatch.setattr(first, "to_excel", Mock(side_effect=error))
    data = {"FileName": str(tmp_path / "output.xlsx"), "SheetNames": ["First"]}

    with pytest.raises(ValueError) as raised:
        write_array([first], data)

    assert raised.value is error


@pytest.mark.parametrize(
    "write_array",
    [
        DataFrameArray_To_xlsx_openpyxl,
        IntegritySaveData().DataFrameArray_To_xlsx_openpyxl,
        InfrastructureSaveData().DataFrameArray_To_xlsx_openpyxl,
    ],
    ids=["module", "asset-integrity", "infrastructure"],
)
def test_failed_export_leaves_no_readable_workbook(write_array, tmp_path):
    # A write that fails part-way through a sheet must not leave a readable
    # workbook that looks complete (#4514 Codex review at 49cabc4b). U+0001 is
    # rejected by openpyxl after "Second" and its first row already exist.
    first = pd.DataFrame({"value": [1]})
    second = pd.DataFrame({"value": [2, "\x01", 3]})
    destination = tmp_path / "output.xlsx"
    data = {"FileName": str(destination), "SheetNames": ["First", "Second"]}

    with pytest.raises(IllegalCharacterError):
        write_array([first, second], data)

    assert destination.read_bytes() == b""
