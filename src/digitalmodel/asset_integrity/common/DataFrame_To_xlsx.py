"""DataFrame to Excel export for asset integrity reports."""

import os

import pandas as pd
from openpyxl.styles.borders import BORDER_THIN, Border, Side


def _single_sheet(df, data):
    # Validate before an ExcelWriter can truncate an existing survey.
    if not isinstance(df, (pd.DataFrame, pd.Series)):
        raise ValueError("df must contain a table")
    name = data.get('SheetName')
    if not isinstance(name, str) or not name.strip():
        raise ValueError("SheetName must be a nonempty string")
    return name


"""
https://xlsxwriter.readthedocs.io/working_with_pandas.html
"""
def DataFrame_To_xlsx_xlsxwriter(df, data):
    """Write ``df`` to a new workbook ``data['FileName']``, sheet ``data['SheetName']``."""
    name = _single_sheet(df, data)
    writer = pd.ExcelWriter(data['FileName'], engine='xlsxwriter')
    df.to_excel(writer, sheet_name=name)
    writer.close()  # public close(); private _save() left the handle open

"""
References:
https://stackoverflow.com/questions/42370977/how-to-save-a-new-sheet-in-an-existing-excel-file-using-pandas/42371251
https://stackoverflow.com/questions/36814050/openpyxl-get-sheet-by-name
"""
def DataFrame_To_xlsx_openpyxl(df, data):
    """Write ``df`` to sheet ``data['SheetName']`` of ``data['FileName']``.

    A new file is created. An existing workbook keeps its other sheets; a
    sheet of the same name is replaced (#4349).
    """
    name = _single_sheet(df, data)
    if os.path.exists(data['FileName']):
        writer = pd.ExcelWriter(
            data['FileName'], engine='openpyxl', mode='a', if_sheet_exists='replace'
        )
    else:
        writer = pd.ExcelWriter(data['FileName'], engine='openpyxl')
    # pandas looks up the title exactly, while Excel ignores case.
    name = next((key for key in writer.sheets if key.lower() == name.lower()), name)
    df.to_excel(writer, sheet_name=name)
    writer.close()  # public close(); private _save() left the handle open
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

