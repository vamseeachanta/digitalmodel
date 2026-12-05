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
