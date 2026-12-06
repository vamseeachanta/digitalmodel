"""SaveData xlsx writers produce a readable workbook under pandas 2 (#4349).

pandas 2 removed ``ExcelWriter.save()``; each writer must call ``close()``.
"""

import warnings
from io import BytesIO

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


@pytest.mark.parametrize("title", ["Report", "report"])
def test_openpyxl_replaces_existing_sheet_in_place(tmp_path, title):
    path = tmp_path / "out.xlsx"
    sibling = pd.DataFrame({"sentinel": [97]})
    stale = pd.DataFrame({"old": [11, 12, 13, 14]})
    with pd.ExcelWriter(path, engine="openpyxl") as writer:
        stale.to_excel(writer, sheet_name="Report")
        sibling.to_excel(writer, sheet_name="Keep")

    SaveData().DataFrame_To_xlsx_openpyxl(
        _frame(), {"FileName": path, "SheetName": title}
    )

    sheets = pd.read_excel(path, sheet_name=None, index_col=0)
    assert list(sheets) == ["Report", "Keep"]
    pd.testing.assert_frame_equal(sheets["Keep"], sibling)
    pd.testing.assert_frame_equal(sheets["Report"], _frame())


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


@pytest.fixture
def writer_handles(monkeypatch):
    # Keep the real file objects alive so garbage collection cannot hide a leak.
    handles = []
    excel_writer = pd.ExcelWriter

    def record_handle(*args, **kwargs):
        writer = excel_writer(*args, **kwargs)
        handles.append(writer._handles.handle)
        return writer

    monkeypatch.setattr(pd, "ExcelWriter", record_handle)
    return handles


@pytest.mark.parametrize("export", ["xlsxwriter", "openpyxl", "array"])
@pytest.mark.parametrize("existing", [False, True], ids=["new", "existing"])
def test_failed_export_releases_file_and_discards_partial_workbook(
    tmp_path, writer_handles, export, existing
):
    path = tmp_path / "out.xlsx"
    if existing:
        _frame().to_excel(path, sheet_name="Report", engine="openpyxl")
        original = path.read_bytes()
    invalid = pd.DataFrame({"time": [pd.Timestamp("2025-01-01", tz="UTC")]})
    data = {"FileName": str(path), "SheetName": "Report"}
    save = SaveData()

    with pytest.raises(ValueError) as failure:
        if export == "xlsxwriter":
            save.DataFrame_To_xlsx_xlsxwriter(invalid, data)
        elif export == "openpyxl":
            save.DataFrame_To_xlsx_openpyxl(invalid, data)
        else:
            data["SheetNames"] = ["First", "Report"]
            save.DataFrameArray_To_xlsx_openpyxl([_frame(), invalid], data)

    assert "timezones" in str(failure.value)
    assert writer_handles and all(handle.closed for handle in writer_handles)
    assert list(tmp_path.iterdir()) == ([path] if existing else [])
    if existing:
        assert path.read_bytes() == original


def test_array_close_failure_preserves_existing_workbook(tmp_path, writer_handles):
    path = tmp_path / "out.xlsx"
    _frame().to_excel(path, sheet_name="Keep", engine="openpyxl")
    original = path.read_bytes()

    # openpyxl rejects a workbook with no visible sheet during serialization.
    with pytest.raises(IndexError, match="visible"):
        SaveData().DataFrameArray_To_xlsx_openpyxl(
            [], {"FileName": path, "SheetNames": []}
        )

    assert writer_handles and all(handle.closed for handle in writer_handles)
    assert list(tmp_path.iterdir()) == [path]
    assert path.read_bytes() == original


def test_xlsxwriter_leaves_caller_stream_open():
    with BytesIO() as stream:
        SaveData().DataFrame_To_xlsx_xlsxwriter(
            _frame(), {"FileName": stream, "SheetName": "Report"}
        )
        back = pd.read_excel(stream, sheet_name="Report", index_col=0)
        pd.testing.assert_frame_equal(back, _frame())


def test_invalid_extension_preserves_existing_file(tmp_path):
    path = tmp_path / "out.csv"
    path.write_bytes(b"column\nvalue\n")
    with pytest.raises(ValueError, match="Invalid extension"):
        SaveData().DataFrame_To_xlsx_openpyxl(
            _frame(), {"FileName": str(path), "SheetName": "Report"}
        )
    assert path.read_bytes() == b"column\nvalue\n"
