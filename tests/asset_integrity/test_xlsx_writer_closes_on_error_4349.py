from unittest.mock import Mock, patch

import pandas as pd
import pytest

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
    data = {"FileName": str(tmp_path / "output.xlsx"), "SheetNames": ["First", "Second"]}

    with patch.object(
        pd.ExcelWriter, "close", autospec=True, side_effect=pd.ExcelWriter.close
    ) as close:
        with pytest.raises(ValueError) as raised:
            write_array([first, second], data)

    assert raised.value is error
    fail.assert_called_once()
    writer = fail.call_args.args[0]
    assert list(writer.sheets) == ["First"]
    close.assert_called_once_with(writer)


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
