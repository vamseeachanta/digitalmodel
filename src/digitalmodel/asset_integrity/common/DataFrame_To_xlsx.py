"""DataFrame to Excel export for asset integrity reports."""

import os
import shutil
import tempfile

import pandas as pd
from openpyxl.styles.borders import BORDER_THIN, Border, Side


# Excel and XlsxWriter refuse these characters in a worksheet title.
_FORBIDDEN_TITLE_CHARACTERS = set('[]:*?/\\')


def _sheet_title(name):
    """Return ``name`` if Excel accepts it as a worksheet title.

    Accepted: a str of 1 to 31 characters, not blank, none of ``[]:*?/\\``,
    neither starting nor ending with an apostrophe. Anything else, including
    None, booleans, numbers and dates, raises ValueError.
    """
    if not isinstance(name, str) or not name.strip():
        raise ValueError("SheetName must be a nonempty string")
    if (
        len(name) > 31
        or _FORBIDDEN_TITLE_CHARACTERS.intersection(name)
        or name.startswith("'")
        or name.endswith("'")
    ):
        raise ValueError(
            "SheetName must be at most 31 characters, without []:*?/\\ "
            "and without a leading or trailing apostrophe"
        )
    return name


def _single_sheet(df, data):
    """Check the table and title before any workbook is opened.

    ``df`` must be a DataFrame or Series holding at least one non-missing
    cell; an empty or fully missing table would replace a populated survey
    sheet with no readings.
    """
    if not isinstance(df, (pd.DataFrame, pd.Series)):
        raise ValueError("df must contain a table")
    if df.size == 0 or bool(df.isna().to_numpy().all()):
        raise ValueError("df must contain at least one reading")
    return _sheet_title(data.get('SheetName'))


def _write_replacing(path, write, keep_existing):
    """Run ``write(target)`` on a temporary workbook, then replace ``path``.

    A failure at any step leaves ``path`` as it was and removes the temporary
    file. A caller-supplied stream is written directly.
    """
    if not isinstance(path, (str, os.PathLike)):
        return write(path)
    path = os.fspath(path)
    folder, base = os.path.split(os.path.abspath(path))
    handle, temporary = tempfile.mkstemp(
        prefix='.' + base + '.', suffix=os.path.splitext(base)[1], dir=folder
    )
    os.close(handle)
    try:
        if keep_existing and os.path.exists(path):
            shutil.copy2(path, temporary)
        else:
            mask = os.umask(0)
            os.umask(mask)
            os.chmod(temporary, 0o666 & ~mask)
        write(temporary)
        os.replace(temporary, path)
    finally:
        if os.path.exists(temporary):
            os.remove(temporary)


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

    An existing file is replaced only after the new workbook is complete.
    """
    name = _single_sheet(df, data)

    def write(target):
        _close_on_error(pd.ExcelWriter(target, engine='xlsxwriter'), df, name)

    _write_replacing(data['FileName'], write, keep_existing=False)

"""
References:
https://stackoverflow.com/questions/42370977/how-to-save-a-new-sheet-in-an-existing-excel-file-using-pandas/42371251
https://stackoverflow.com/questions/36814050/openpyxl-get-sheet-by-name
"""
def DataFrame_To_xlsx_openpyxl(df, data):
    """Write ``df`` to sheet ``data['SheetName']`` of ``data['FileName']``.

    A new file is created. An existing workbook keeps its other sheets; a
    sheet of the same name is replaced (#4349). The destination changes only
    after the updated workbook is complete.
    """
    name = _single_sheet(df, data)
    path = data['FileName']
    existing = isinstance(path, (str, os.PathLike)) and os.path.exists(path)

    def write(target):
        if existing:
            writer = pd.ExcelWriter(
                target, engine='openpyxl', mode='a', if_sheet_exists='replace'
            )
        else:
            writer = pd.ExcelWriter(target, engine='openpyxl')
        # pandas looks up the title exactly, while Excel ignores case.
        title = next((key for key in writer.sheets if key.lower() == name.lower()), name)
        _close_on_error(writer, df, title)

    _write_replacing(path, write, keep_existing=existing)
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

