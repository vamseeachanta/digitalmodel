"""DataFrame to Excel export for asset integrity reports."""

import os
import re
import shutil
import tempfile
from collections.abc import Mapping
from contextlib import contextmanager

import pandas as pd
from openpyxl.styles.borders import BORDER_THIN, Border, Side

from digitalmodel.common.validate import in_range, positive

# Excel and XlsxWriter refuse these characters in a worksheet title.
_FORBIDDEN_TITLE_CHARACTERS = set('[]:*?/\\')
# XML 1.0, section 2.2. Tab, line feed and carriage return are legal.
_INVALID_XML = re.compile(r"[\x00-\x08\x0b\x0c\x0e-\x1f\ud800-\udfff\ufffe\uffff]")


def _sheet_title(name):
    """Require a nonblank, XML-compatible string of 1 to 31 characters.

    Excel reserves History regardless of case and forbids ``[]:*?/\\``
    and a leading or trailing apostrophe.
    """
    if not isinstance(name, str) or not name.strip():
        raise ValueError("SheetName must be a nonempty string")
    in_range("SheetName length", len(name), 1, 31)
    if name.casefold() == "history":
        raise ValueError("SheetName 'History' is reserved by Excel")
    if _INVALID_XML.search(name):
        raise ValueError("SheetName contains an invalid XML character")
    if (
        _FORBIDDEN_TITLE_CHARACTERS.intersection(name)
        or name.startswith("'")
        or name.endswith("'")
    ):
        raise ValueError(
            "SheetName cannot contain []:*?/\\ or a leading or trailing apostrophe"
        )
    return name


def _single_sheet(df, data):
    """Check the table and title before any workbook is opened.

    ``df`` must be a DataFrame or Series with at least one reading.
    Missing values and empty strings are gaps. Zero counts as a reading.
    The ``data`` mapping supplies FileName and a valid SheetName.
    """
    if not isinstance(df, (pd.DataFrame, pd.Series)):
        raise ValueError("df must contain a table")
    # pandas counts an empty string as present, but Excel writes a blank cell.
    readings = df.notna() & df.ne("")
    positive("df reading count", readings.to_numpy(dtype=bool).sum())
    if not isinstance(data, Mapping):
        raise ValueError("data must map FileName and SheetName")
    return _sheet_title(data.get('SheetName'))


@contextmanager
def _write_replacing(path, engine):
    """Stage an openpyxl or xlsxwriter workbook for a local .xlsx or empty stream.

    Caller-owned binary streams must be writable, seekable and at offset
    zero. A filename, when present, must end in .xlsx. Streams stay open,
    including in append mode. Only paths get atomic replacement.
    """
    if not isinstance(engine, str) or engine not in ("openpyxl", "xlsxwriter"):
        raise ValueError("engine must be openpyxl or xlsxwriter")
    is_stream = all(
        callable(getattr(path, method, None))
        for method in ("write", "writable", "seekable", "tell", "seek")
    )
    if not is_stream and not isinstance(path, (str, os.PathLike)):
        raise ValueError("FileName must be a local .xlsx path or empty binary stream")
    # pandas cannot check the extension when it receives an open handle.
    filename = getattr(path, "name", None) if is_stream else os.fspath(path)
    # A spooled file rolled to disk can have a descriptor instead of a filename.
    if filename is not None and type(filename) is not int:
        if not isinstance(filename, str) or not filename.lower().endswith(".xlsx"):
            raise ValueError("FileName must have the .xlsx extension")
        filename = os.path.realpath(filename)
        if not filename.lower().endswith(".xlsx"):
            raise ValueError("FileName target must have the .xlsx extension")
    if is_stream:
        if getattr(path, "closed", False) or not path.writable() or not path.seekable():
            raise ValueError("FileName stream must be writable and seekable")
        # A populated ZIP can start at offset zero. Check its full size
        # and restore the cursor before rejecting it.
        in_range("FileName stream position", path.tell(), 0, 0)
        size = path.seek(0, os.SEEK_END)
        path.seek(0)
        in_range("FileName stream size (empty stream required)", size, 0, 0)
        # Test byte support only after ruling out a populated stream.
        try:
            path.write(b"")
        except TypeError as exc:
            raise ValueError("FileName stream must be binary") from exc
        # ZIP revisits earlier headers. Append-mode streams can seek but
        # force every write to the end, so copy only the finished archive.
        with tempfile.TemporaryFile() as target:
            yield target, False
            target.seek(0)
            shutil.copyfileobj(target, path)
            expected = target.tell()
            written = path.seek(0, os.SEEK_END)
            in_range("FileName bytes written", written, expected, expected)
        return
    path = filename
    folder, base = os.path.split(path)
    existing = os.path.exists(path)
    if existing and not os.access(path, os.W_OK):
        raise PermissionError("FileName is not writable")
    append = existing and engine == "openpyxl"
    with tempfile.TemporaryDirectory(dir=folder) as staging:
        temporary = os.path.join(staging, base)
        # Own the handle. A failed pandas save can skip closing it, which
        # prevents Windows from removing the temporary file.
        with open(temporary, "w+b") as target:
            if append:
                with open(path, "rb") as source:
                    shutil.copyfileobj(source, target)
                target.seek(0)
            yield target, append
        if existing:
            shutil.copymode(path, temporary)
        os.replace(temporary, path)


def _close_on_error(writer, df, name):
    try:
        df.to_excel(writer, sheet_name=name)
    finally:
        writer.close()  # public close(); private _save() left the handle open


"""
https://xlsxwriter.readthedocs.io/working_with_pandas.html
"""
def DataFrame_To_xlsx_xlsxwriter(df, data):
    """Write ``df`` to a new workbook ``data['FileName']``, sheet ``data['SheetName']``.

    Supply a DataFrame or Series and a mapping with a valid worksheet
    title and destination. At least one cell must be neither missing nor
    an empty string. FileName must be a local .xlsx path or an
    empty, writable, seekable binary stream at offset zero, including in
    append mode. Named streams also require .xlsx. A successful save
    replaces the entire local file.
    """
    name = _single_sheet(df, data)

    with _write_replacing(data['FileName'], 'xlsxwriter') as (target, _):
        _close_on_error(pd.ExcelWriter(target, engine='xlsxwriter'), df, name)

"""
References:
https://stackoverflow.com/questions/42370977/how-to-save-a-new-sheet-in-an-existing-excel-file-using-pandas/42371251
https://stackoverflow.com/questions/36814050/openpyxl-get-sheet-by-name
"""
def DataFrame_To_xlsx_openpyxl(df, data):
    """Write ``df`` to sheet ``data['SheetName']`` of ``data['FileName']``.

    Supply a DataFrame or Series and a mapping with a valid worksheet
    title and destination. At least one cell must be neither missing nor
    an empty string. FileName must be a local .xlsx path or an
    empty, writable, seekable binary stream at offset zero, including in
    append mode. Named streams also require .xlsx. Existing files keep
    their other sheets and are replaced only after a successful save.
    """
    name = _single_sheet(df, data)

    with _write_replacing(data['FileName'], 'openpyxl') as (target, existing):
        if existing:
            writer = pd.ExcelWriter(
                target, engine='openpyxl', mode='a', if_sheet_exists='replace'
            )
        else:
            writer = pd.ExcelWriter(target, engine='openpyxl')
        # pandas looks up the title exactly, while Excel ignores case.
        title = next((key for key in writer.sheets if key.lower() == name.lower()), name)
        _close_on_error(writer, df, title)

"""
References:
https://stackoverflow.com/questions/24917201/applying-borders-to-a-cell-in-openpyxl
"""
def DataFrameArray_To_xlsx_openpyxl(dfArray, data):
    # Reusing a sheet overlays cells and can leave readings from both surveys.
    names = data.get('SheetNames')
    if not dfArray or not isinstance(names, (list, tuple)) or len(names) != len(dfArray):
        raise ValueError("SheetNames must name each frame in a nonempty dfArray")
    if any(not isinstance(frame, (pd.DataFrame, pd.Series)) for frame in dfArray):
        raise ValueError("dfArray must contain a table for every sheet")
    if any(not isinstance(name, str) or not name.strip() for name in names) or (
        len({name.casefold() for name in names}) != len(names)
    ):
        raise ValueError("SheetNames must be nonempty and distinct")
    # try:
    #     #  Load existing workbook
    #     wb = load_workbook(filename = data['FileName'])
    #     writer = pd.ExcelWriter
    #     writer.wb = wb
    # except:
    print("Opening new workbook")
    writer = pd.ExcelWriter(data['FileName'], engine = 'openpyxl')

    for dfIndex in range(0, len(dfArray)):
        dfArray[dfIndex].to_excel(writer, sheet_name=data['SheetNames'][dfIndex])
        # property cell.border should be used instead of cell.style.border
        # if data['thin_border']:
        #     ws = wb.active
        #     thin_border = Border(
        #         left=Side(border_style=BORDER_THIN, color='00000000'),
        #         right=Side(border_style=BORDER_THIN, color='00000000'),
        #         top=Side(border_style=BORDER_THIN, color='00000000'),
        #         bottom=Side(border_style=BORDER_THIN, color='00000000')
        #     )
        #     rows = len(dfArray[dfIndex])+1
        #     columns = len(dfArray[dfIndex].columns)+1
        #     ws.cell(row=rows, column=columns).border = thin_border

    writer.close()  # public close(); private _save() left the handle open

if __name__ == '__main__':
    import numpy as np

    df = pd.DataFrame(np.random.random([3, 3]), 
        columns=['A', 'B', 'C'], index=['first', 'second', 'third'])
    data = {"FileName" : "example.xlsx",
            "SheetName": 'Sheet1'}
    DataFrame_To_xlsx(df, data)

