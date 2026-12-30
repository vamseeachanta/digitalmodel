"""Data reading, transformation, and persistence utilities."""

import datetime
import math
from numbers import Integral


def _position(name, value, upper):
    from digitalmodel.common.validate import in_range

    # in_range refuses flags, NaN, None, text and np.timedelta64 (a NumPy integer).
    try:
        in_range(name, value, 1, upper)
    except (TypeError, ValueError):
        value = None
    if not isinstance(value, Integral):
        raise ValueError(f"{name} must be an integer from 1 to {upper}")
    return int(value)


def _number(name, value):
    from digitalmodel.common.validate import finite

    try:
        return finite(name, float(value) if isinstance(value, str) else value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be a finite number") from exc


class ReadFromExcel():
    pass


class ReadData():

    def df_filter_by_column_values(self, cfg, df, file_index=0):
        cfg_template = {}
        if cfg.__contains__('files'):
            filter_dict = cfg['files']['from_xlsx'][file_index]['filter']
        else:
            cfg_template = {'filter': None}
            filter_dict = cfg['filter']
        if filter_dict is not None:
            for filter_index in range(0, len(filter_dict)):
                column = filter_dict[filter_index]['column']
                value = filter_dict[filter_index]['value']
                df = df[df[column] == value].copy()
                df.reset_index(inplace=True, drop=True)

        return df

    def from_df_delete_unwanted_columns(self, df, dropped_column_array):
        sample_input_dropped_columns = [3, 5]
        df.drop(df.columns[dropped_column_array], axis=1, inplace=True)

        return df

    def from_xlsx(self, cfg, file_index=0):
        cfg_template_single_xlsx = {'io': 'data_manager/data/sample_data.xlsx'}
        import pandas as pd

        if cfg.__contains__('files'):
            cfg_temp = cfg['files']['from_xlsx'][file_index]
        else:
            cfg_temp = cfg

        if cfg_temp.__contains__('sheet_name'):
            result = pd.read_excel(cfg_temp['io'],
                                   sheet_name=cfg_temp['sheet_name'],
                                   skiprows=cfg_temp['skiprows'],
                                   skipfooter=cfg_temp['skipfooter'],
                                   index_col=cfg_temp['index_col'])
        else:
            xls = pd.ExcelFile(cfg_temp['io'])
            result = {}
            for sheet_name in xls.sheet_names:
                result[sheet_name] = xls.parse(sheet_name)

        return result

    def from_xlsx_get_line_number_containing_keyword(self, cfg):
        """
        https://stackoverflow.com/questions/38056233/python-search-excel-sheet-for-specific-strings-in-a-column-and-extract-those-ro/38056526
        https://www.tutorialspoint.com/How-to-check-if-multiple-strings-exist-in-another-string-in-Python
        """
        import xlrd
        wb = xlrd.open_workbook(cfg['io'])

        sh = wb.sheet_by_name(cfg['sheet_name'])
        keyword_row_number = self.from_xlsx_get_WorkSheetRowNumberWithText(sh, cfg["key_words"])
        return keyword_row_number

    def xlsx_to_df_by_keyword_search(self, cfg):
        import pandas as pd
        cfg.update(cfg['start_row'])
        row_number_with_keyword = self.from_xlsx_get_line_number_containing_keyword(cfg)
        start_row = cfg['start_row']['transform']['scale'] * row_number_with_keyword + \
                    cfg['start_row']['transform']['shift']
        cfg.update(cfg['end_row'])
        row_number_with_keyword = self.from_xlsx_get_line_number_containing_keyword(cfg)
        end_row = cfg['end_row']['transform']['scale'] * row_number_with_keyword + \
                  cfg['end_row']['transform']['shift']
        number_of_rows = end_row - start_row + 1
        df = pd.read_excel(io=cfg['io'], sheet_name=cfg['sheet_name'], skiprows=start_row - 1, nrows=number_of_rows)
        if cfg.__contains__('column'):
            if cfg['column'].__contains__('drop_unwanted_columns'):
                dropped_column_array = [column for column in range(len(cfg['column']['names']), len(df.columns))]
                df = self.from_df_delete_unwanted_columns(df, dropped_column_array)
            if cfg['column'].__contains__('names'):
                df.columns = cfg['column']['names']

        return df

    def superseded_xlsx_to_df_by_keyword_search(self, data):
        """
        https://stackoverflow.com/questions/38056233/python-search-excel-sheet-for-specific-strings-in-a-column-and-extract-those-ro/38056526
        https://www.tutorialspoint.com/How-to-check-if-multiple-strings-exist-in-another-string-in-Python
        """
        import pandas as pd
        import xlrd
        ReadData = []
        wb = xlrd.open_workbook(data['FileName'])

        sh = wb.sheet_by_name(data['SheetName'])
        KeyWordRowNumber = self.from_xlsx_get_WorkSheetRowNumberWithText(sh, data["KeyWords"])

        if KeyWordRowNumber == None:
            raise Exception("Error in keyword provided for search criteria")

        StartRowNumber = KeyWordRowNumber + data['RowsToSkip']
        EndRowNumber = KeyWordRowNumber + data['RowsToSkip'] + data['RowsToRead']
        if EndRowNumber > sh.nrows:
            EndRowNumber = sh.nrows
        for rownum in range(StartRowNumber, EndRowNumber):
            ReadData.append((sh.row_values(rownum)))

        df = pd.DataFrame(ReadData)

        # Assign columns
        if data['Columns'] != None:
            if data['Columns'] == '1st Row':
                df.columns = df.iloc[0]
                df.drop([0], inplace=True)
                df.reset_index(inplace=True)
            elif len(data['Columns']) <= len(df.columns):
                AdditionalColumns = list(range(len(data['Columns']), len(df.columns)))
                df.columns = data['Columns'] + AdditionalColumns
            else:
                df.columns = data['Columns'][0:len(df.columns)]

        return df

    def from_xlsx_get_WorkSheetRowNumberWithText(self, sh, KeyWordArray):
        """
        Objective: To obtain the row number of the worksheet with specified keyword(s)
        """
        rownum = None
        for rownum in range(0, sh.nrows):
            if any(keyword in sh.row_values(rownum) for keyword in KeyWordArray):
                return rownum
                break

    def read_yml_file(self, data):
        import yaml
        with open(data['io'], 'r') as ymlfile:
            data_as_dictionary = yaml.safe_load(ymlfile)

        return data_as_dictionary

    def extract_from_dictionary(self, data_dictionary, map_list):
        import operator
        from functools import reduce  # forward compatibility for Python 3
        return reduce(operator.getitem, map_list, data_dictionary)

    def getFromDict(dataDict, mapList):

        return reduce(operator.getitem, mapList, dataDict)

    def from_pdf(self, cfg, file_index=0):
        if cfg['files']['from_pdf'][file_index].__contains__('package'):
            if cfg['files']['from_pdf'][file_index]['package'] in [None, 'tabula']:
                df = self.from_pdf_tabula(cfg, file_index)
            elif cfg['files']['from_pdf'][file_index]['package'] == 'camelot':
                df = self.from_pdf_camelot(cfg, file_index)
        else:
            df = self.from_pdf_tabula(cfg, file_index)

        return df

    def from_pdf_tabula(self, cfg, file_index=0):
        import tabula
        df = tabula.read_pdf(cfg['files']['from_pdf'][file_index]['io'],
                             pages=cfg['files']['from_pdf'][file_index]['page'],
                             multiple_tables=True)
        return df

    def from_pdf_camelot(self, cfg, file_index=0):
        import camelot
        df = camelot.read_pdf(cfg['files']['from_pdf'][file_index]['io'],
                              pages=cfg['files']['from_pdf'][file_index]['page'],
                              suppress_stdout=False)
        print(df)
        return df

    def update_extension_of_filename(self):
        # TODO add facility to update file extension from one to another
        # old_extension = .plt
        # new_extension = .out
        pass

    def from_ascii_file_get_line_number_containing_keywords(self, cfg):
        sample_data_1 = {
            'io': 'data_manager\\data\\shear7\\lid_02_cp01_2500ft_WT0750_064pcf.out',
            'line': {
                'key_words': ['5. Fundamental natural frequency'],
                'transform': {
                    'scale': 1,
                    'shift': 0
                }
            }
        }

        lines, start, total = self._ascii_selection(cfg)
        row = self.get_array_rows_containing_keywords(lines, cfg['line']['key_words'])
        if row is None:
            raise ValueError("key_words did not match any line")
        line = start + row - 1
        if 'transform' in cfg['line']:
            transform = cfg['line']['transform']
            scale = _number('scale', transform['scale'])
            shift = _number('shift', transform['shift'])
            line = line * scale + shift
            if not line.is_integer():
                raise ValueError("transformed line must be an integer")
        return _position("line", int(line), total)

    def get_array_rows_containing_keywords(self, array, key_words):
        if isinstance(key_words, str):
            key_words = [key_words]
        if not isinstance(key_words, (list, tuple)) or not key_words or any(
            not isinstance(key, str) or not key.strip() for key in key_words
        ):
            raise ValueError("key_words must contain nonempty strings")
        for rownum in range(0, len(array)):
            if any(keyword in array[rownum] for keyword in key_words):
                return rownum + 1
                break

    def from_ascii_file_get_value(self, cfg):
        sample_cfg_format_1 = {'io': r'data_manager\data\orcaflex\common.mds'}
        sample_cfg_format_2 = {'io': r'data_manager\data\orcaflex\common.mds', 'start_line': 5, 'end_line': None}
        sample_cfg_format_3 = {'io': r'data_manager\data\orcaflex\common.mds', 'start_line': 5, 'end_line': 10}

        from_string = FromString()
        line_text = self.from_ascii_file_get_lines_as_string_arrays(cfg)
        if isinstance(line_text, list):
            if len(line_text) != 1:
                raise ValueError("select one line for a single value")
            line_text = line_text[0]
        line_text = from_string.remove_next_line_values(line_text)
        cfg_temp = {'text': line_text}
        cfg_temp.update(cfg['filter'])
        result = from_string.get_value_by_delimiter(cfg_temp)

        return result

    def from_ascii_file_get_structured_data_delimited_white_space(self, cfg):
        import pandas as pd
        sample_cfg_format_1 = {'io': r'data_manager\data\orcaflex\common.mds'}
        sample_cfg_format_2 = {'io': r'data_manager\data\orcaflex\common.mds', 'start_line': 5, 'DataFrame': True}
        sample_cfg_format_2 = {
            'io': r'data_manager\data\orcaflex\common.mds',
            'start_line': 5,
            'end_line': None,
            'DataFrame': True
        }  # Get only 1 line
        sample_cfg_format_3 = {
            'io': r'data_manager\data\orcaflex\common.mds',
            'start_line': 5,
            'end_line': 10,
            'DataFrame': True
        }

        all_lines_as_strings = self.from_ascii_file_get_lines_as_string_arrays(cfg)
        if isinstance(all_lines_as_strings, str):  # end_line=None selects one record
            all_lines_as_strings = [all_lines_as_strings]
        if cfg['delimiter'] != 'space':
            raise ValueError("delimiter must be space")
        rows = [[_number("measurement", item) for item in line.split()]
                for line in all_lines_as_strings]
        if not rows or not rows[0] or any(len(row) != len(rows[0]) for row in rows):
            raise ValueError("expected nonempty lines with equal measurement counts")
        if cfg['DataFrame']:
            return pd.DataFrame(rows, columns=cfg['columns'])
        return [list(column) for column in zip(*rows)]

    def from_ascii_file_get_lines_as_string_arrays(self, cfg):
        lines, _, _ = self._ascii_selection(cfg)
        if 'lines_from_end' not in cfg and cfg.get('end_line', 0) is None:
            return lines[0]
        return lines

    def _ascii_selection(self, cfg):
        """Return selected records, their first file line and the total line count."""
        sample_cfg_format_1 = {'io': r'data_manager\data\orcaflex\common.mds'}
        sample_cfg_format_2 = {'io': r'data_manager\data\orcaflex\common.mds', 'start_line': 5, 'end_line': None}
        sample_cfg_format_2 = {'io': r'data_manager\data\orcaflex\common.mds', 'start_line': 5}  # Get till end of lines
        sample_cfg_format_3 = {'io': r'data_manager\data\orcaflex\common.mds', 'start_line': 5, 'end_line': 10}
        sample_cfg_format_3 = {'io': r'data_manager\data\orcaflex\common.mds', 'lines_from_end': 2}

        all_lines = []
        if type(cfg['io']) is list:
            from .ETL_components import ETL_components
            etl_components = ETL_components(cfg=None)
            cfg['io'] = etl_components.convert_text_list_to_combined_text(cfg['io'])
        with open(cfg['io']) as f:
            for line in f:
                all_lines.append(line)

        end_line = cfg.get('end_line', len(all_lines))
        start_line = cfg.get('start_line', 1)
        if 'lines_from_end' in cfg:
            # Offset zero selects the final line. Include both endpoints.
            offset = cfg['lines_from_end']
            if isinstance(offset, bool) or not isinstance(offset, Integral):
                raise ValueError("lines_from_end must be an integer offset")
            end_line = len(all_lines)
            start_line = end_line - int(offset)

        start_line = _position("start_line", start_line, len(all_lines))
        if end_line is None:
            end_line = start_line
        end_line = _position("end_line", end_line, len(all_lines))
        if end_line < start_line:
            raise ValueError("end_line precedes start_line")
        return all_lines[start_line - 1:end_line], start_line, len(all_lines)

    def get_file_list_from_folder(self, folder_with_file_type, with_path=True, with_extension=True):
        # folder_with_file_type example: r"<folder>\*.log"

        import glob
        import os
        file_list = []
        for file in glob.glob(folder_with_file_type):
            file_list.append(file)
        if with_path:
            if with_extension:
                return file_list
            else:
                file_list = [os.path.splitext(file)[0] for file in file_list]
                return file_list
        else:
            if with_extension:
                file_list = [os.path.basename(file) for file in file_list]
                return file_list
            else:
                file_list = [os.path.splitext(os.path.basename(file))[0] for file in file_list]
                return file_list


class GetData():

    def download_file_from_url(self, cfg):
        import os
        import time
        from pathlib import Path

        import wget
        cfg_temp = {
            'url': 'https://www.data.bsee.gov/Well/Files/APIRawData.zip',
            'download_to': os.path.abspath(Path("../data_manager/data/bsee"))
        }

        url = cfg['url']
        filename = os.path.join(cfg['download_to'] + '/' + os.path.basename(url))

        if os.path.exists(filename):
            os.remove(filename)

        start_time = time.perf_counter()
        print("Dowloading file: {}".format(filename))
        wget.download(url, out=filename)
        end_time = time.perf_counter()
        print("Downloading file: {} .... COMPLETE".format(filename))
        print("Time Taken to download: {} .... COMPLETE".format((end_time - start_time).__round__(3)))
        return {"filename": filename, "result": True}


class FromString():

    def using_regex(self, ref_text, string):
        import re
        result = re.findall(ref_text, string, re.IGNORECASE)
        if len(result) > 0:
            return result[0]

    def convert_fraction_to_float(self, frac_str):
        if not isinstance(frac_str, str) or '/' not in frac_str:
            return _number("frac_str", frac_str)
        numerator, _, denominator = frac_str.partition('/')
        parts = numerator.split()
        divisor = _number("frac_str", denominator)
        if len(parts) not in (1, 2) or divisor <= 0:
            raise ValueError("frac_str requires a numerator and a positive denominator")
        fraction = _number("frac_str", parts[-1]) / divisor
        if len(parts) == 2:
            if fraction < 0:
                raise ValueError("frac_str must put the sign on the whole part")
            whole = _number("frac_str", parts[0])
            # The sign covers the entire mixed number, even for -0 1/2.
            fraction = whole + math.copysign(fraction, whole)
        return _number("frac_str", fraction)

    def remove_strings(self, text, string_array):
        for string_index in range(0, len(string_array)):
            string_to_be_removed = string_array[string_index]
            if text is not None:
                text = self.remove_string(text, string_to_be_removed)
        return text

    def remove_string(self, text, string_to_be_removed):
        new_string = text.replace(string_to_be_removed, "")
        return new_string

    def get_value_by_delimiter(self, cfg):
        cfg_sample_1 = {'text': '          97        2001', 'delimiter': ' ', 'column': 2, 'data_type': 'float'}
        cfg_sample_2 = {'text': '0.017300(Hz)', 'delimiter': '(', 'column': 1, 'data_type': 'float'}

        fields = cfg['text'].split(None if cfg['delimiter'] == ' ' else cfg['delimiter'])
        column = _position('column', cfg['column'], len(fields))
        result = fields[column - 1]
        return _number("column", result) if cfg['data_type'] == 'float' else result

    def remove_next_line_values(self, text):
        return (text.replace('\n', ''))


class SaveData():

    def saveDataJson(self, data, fileName):
        import json
        with open(fileName + '.json', 'w') as f:
            json.dump(data, f)

    def saveDataYaml(self, data, fileName, default_flow_style=False):
        import yaml

        from digitalmodel.common.yaml_dump import NoAliasSafeDumper
        if default_flow_style == None:
            with open(fileName + '.yml', 'w') as f:
                yaml.dump(data, f)
        elif default_flow_style == 'NonAlias':
            with open(fileName + '.yml', 'w') as f:
                yaml.dump(data, f, Dumper=NoAliasSafeDumper)
        elif default_flow_style == 'ruamel':
            with open(fileName + '.yml', 'w') as f:
                ruamel.yaml.dump(data, f)
        elif default_flow_style == 'round_trip_dump':
            with open(fileName + '.yml', 'w') as f:
                ruamel.yaml.round_trip_dump(data, f)
        else:
            with open(fileName + '.yml', 'w') as f:
                yaml.dump(data, f, default_flow_style=default_flow_style)

    def saveDataFrame(self, df, fileName):
        df.to_csv(fileName + '.csv')

    def save_ascii_file_from_array(self, array, file_name, extension=None):
        with open(file_name + extension, "w") as f:
            for line_index in range(0, len(array)):
                if type(array[line_index]) is list:
                    from .ETL_components import ETL_components
                    etl_components = ETL_components(cfg=None)
                    array[line_index] = etl_components.convert_text_list_to_combined_text(array[line_index])
                f.write(array[line_index])
                if "\n" not in array[line_index]:
                    f.write('\n')

    def DataFrame_To_xlsx_xlsxwriter(self, df, data):
        """Write ``df`` to a new workbook ``data['FileName']``, sheet ``data['SheetName']``.

        https://xlsxwriter.readthedocs.io/working_with_pandas.html
        """
        import pandas as pd

        from .DataFrame_To_xlsx import _single_sheet

        name = _single_sheet(df, data)
        writer = pd.ExcelWriter(data['FileName'], engine='xlsxwriter')
        df.to_excel(writer, sheet_name=name)
        writer.close()  # pandas 2 removed ExcelWriter.save()

    """
    References:
    https://stackoverflow.com/questions/42370977/how-to-save-a-new-sheet-in-an-existing-excel-file-using-pandas/42371251
    https://stackoverflow.com/questions/36814050/openpyxl-get-sheet-by-name
    """

    def DataFrame_To_xlsx_openpyxl(self, df, data):
        """Write ``df`` to sheet ``data['SheetName']`` of ``data['FileName']``.

        A new file is created. An existing workbook keeps its other sheets; a
        sheet of the same name is replaced (#4349).
        """
        from .DataFrame_To_xlsx import DataFrame_To_xlsx_openpyxl

        return DataFrame_To_xlsx_openpyxl(df, data)

    def DataFrameArray_To_xlsx_openpyxl(self, dfArray, data):
        from .DataFrame_To_xlsx import DataFrameArray_To_xlsx_openpyxl

        return DataFrameArray_To_xlsx_openpyxl(dfArray, data)

    def df_to_sheet_in_existing_workbook(self, data):
        # Adds a dataframe to an existing Excel
        # Uses Excel program instance Works only on windows machine as it needs Excel program.
        # As of 2020-Feb, the pacakge is very slow and is NOT recommended for use on even simple excel jobs
        import xlwings as xw
        wb = xw.Book(data['template_file_name'])
        ws = wb.sheets[data['sheetname']]
        ws.range('A1').options(index=True).value = data['df']
        wb.save(data['saved_file_name'])
        # app = xw.apps.active
        # app.quit()
        xw.apps.active.quit()

        # Not working loop using Pandas below for reference code
        # import pandas as pd
        # from openpyxl import load_workbook
        # book = load_workbook(summary_file_name)
        # writer = pd.ExcelWriter(summary_file_name, engine='openpyxl')
        # writer.book = book
        # writer.sheets = dict((ws.title, ws) for ws in book.worksheets)
        # self.well_summary_by_api_df.to_excel(writer, sheet_name=sheetname, cols=['Diff1', 'Diff2'])
        # writer.save()
        # writer = pd.ExcelWriter(summary_file_name, engine='xlsxwriter')
        # self.well_summary_by_api_df.to_excel(writer, sheet_name=sheetname, startrow=0, startcol=0, index=True, engine='openpyx1')
        # writer.save()

    def df_to_table_as_image(self, df, cfg):
        (ax, fig) = self.render_df_table(df, header_columns=0, col_width=2.0, font_size=8)
        fig.savefig(cfg['file_name'])
        self.plt.close()

    def df_to_table_as_docx(self, df, cfg):
        from docx import Document
        document = Document()
        document.add_heading("Heading")
        table = document.add_table(rows=(df.shape[0] + 1), cols=df.shape[1])  # First row are table headers!
        # Method 1
        # for i, column in enumerate(df):
        #     for row in range(df.shape[0]):
        #         table.cell(row, i).text = str(df[column][row])

        # Method 2
        for j in range(df.shape[-1]):
            table.cell(0, j).text = df.columns[j]
        for i in range(df.shape[0]):
            for j in range(df.shape[-1]):
                table.cell(i + 1, j).text = str(df.values[i, j])

        document.save(cfg['file_name'] + '.docx')

    def render_df_table(self,
                        data,
                        col_width=3.0,
                        row_height=0.625,
                        font_size=14,
                        header_color='#40466e',
                        row_colors=['#f1f1f2', 'w'],
                        edge_color='w',
                        bbox=[0, 0, 1, 1],
                        header_columns=0,
                        ax=None,
                        **kwargs):

        import matplotlib.pyplot as plt
        import numpy as np
        import six
        self.plt = plt

        if data is None or data.empty:
            raise ValueError("data must contain at least one measurement")
        if ax is None:
            size = (np.array(data.shape[::-1]) + np.array([0, 1])) * np.array([col_width, row_height])
            fig, ax = plt.subplots(figsize=size)
            ax.axis('off')

        mpl_table = ax.table(cellText=data.values, bbox=bbox, colLabels=data.columns, **kwargs)

        mpl_table.auto_set_font_size(False)
        mpl_table.set_fontsize(font_size)

        for k, cell in six.iteritems(mpl_table._cells):
            cell.set_edgecolor(edge_color)
            if k[0] == 0 or k[1] < header_columns:
                cell.set_text_props(weight='bold', color='w')
                cell.set_facecolor(header_color)
            else:
                cell.set_facecolor(row_colors[k[0] % len(row_colors)])
        return ax, fig

    def write_ascii_file_from_text(self, text, file_name):
        f = open(file_name, 'wb')
        f.write(text.encode())
        f.close()

    def WriteOrcaFlexYMLFile(self, Files, output_filename):
        import oyaml as yaml
        print('Write file: "{0}" .... '.format(output_filename))
        with open(output_filename, 'w') as f:
            for file in Files:
                if isinstance(file, str):
                    with open(file, "r") as infile:
                        f.write(infile.read())
                else:
                    yaml.dump(file, f)
        print('Write file: "{0}" .... COMPLETE'.format(output_filename))


class DefineData():

    def empty_data_frame(self, columns=None):
        import pandas as pd
        data_frame = pd.DataFrame(columns=columns)
        return data_frame

    def set_value_in_dictionary(self, data_dictionary, value, map_list=None):
        read_data = ReadData()
        # TODO Custom define maplist here
        read_data.extract_from_dictionary(data_dictionary, map_list[:-1])[map_list[-1]] = value

        return data_dictionary


class AttributeDict(dict):

    def __init__(self, *args, **kwargs):
        super(AttributeDict, self).__init__(*args, **kwargs)
        self.__dict__ = self


class objdict(dict):
    # TODO Test this attribute dictionary method
    def __getattr__(self, name):
        if name in self:
            return self[name]
        else:
            raise AttributeError("No such attribute: " + name)

    def __setattr__(self, name, value):
        self[name] = value

    def __delattr__(self, name):
        if name in self:
            del self[name]
        else:
            raise AttributeError("No such attribute: " + name)


class DateTimeUtility():

    def last_day_of_month(self, any_day):
        import datetime
        next_month = any_day.replace(day=28) + datetime.timedelta(days=4)  # this will never fail
        return next_month - datetime.timedelta(days=next_month.day)


def _table_json(df, orient):
    import json

    import numpy as np

    encoded = df.to_json(orient=orient, double_precision=15)

    def unique_keys(pairs):
        obj = dict(pairs)
        if len(obj) != len(pairs):
            raise ValueError("duplicate JSON key after converting table labels")
        return obj

    # Keep pandas date, null and label handling. Its 15-place limit rounds
    # small damage increments (e.g. 1.2e-15 to 1e-15) in every layout.
    result = json.loads(encoded, object_pairs_hook=unique_keys)
    if orient in ('columns', None):
        containers = result.values()
        values = (series for _, series in df.items())
    else:
        if orient in ('split', 'table'):
            containers = result['data']
        elif orient == 'index':
            containers = result.values()
        else:
            containers = result
        values = df.itertuples(index=False, name=None)

    for container, row in zip(containers, values):
        # Table orientation prepends the index fields to each record.
        keys = list(container)[-len(row):] if isinstance(container, dict) else range(len(row))
        for key, value in zip(keys, row):
            if (isinstance(value, (float, np.floating)) and math.isfinite(value)
                    and container[key] is not None):
                container[key] = float(value)
    return json.dumps(result)


class Transform():

    def numpy_interp(self,):
        # TODO Add for when the x and y are in ascending or descending order to handle correct interpolation
        pass

    def gis_deg_to_distance(self, df, cfg):
        cfg_sample = {'Longitude': 'BOT_LONG', 'Latitude': 'BOT_LAT', 'label': 'BOT'}
        import utm
        longitude_column = cfg['Longitude']
        latitude_column = cfg['Latitude']
        x_array = []
        y_array = []
        zone_array = []
        ut_array = []
        for df_row in range(0, len(df)):
            try:
                latitude = _number('Latitude', df[latitude_column].iloc[df_row])
                longitude = _number('Longitude', df[longitude_column].iloc[df_row])
                x, y, zone, ut = utm.from_latlon(latitude, longitude)
            except Exception:
                x, y, zone, ut = (None, None, None, None)
            x_array.append(x)
            y_array.append(y)
            zone_array.append(zone)
            ut_array.append(ut)

        df[cfg['label'] + '_x'] = x_array
        df[cfg['label'] + '_y'] = y_array
        df[cfg['label'] + '_zone'] = zone_array
        df[cfg['label'] + '_ut'] = ut_array
        return df

    def gis_distance_to_deg(self):
        # TODO
        pass

    def get_gis_converted_df_superseded(self, data_set_cfg, df):
        if data_set_cfg.__contains__('gis'):
            import pyproj
            # UTM zones are numbered 1 to 60.
            zone = _position('zone', data_set_cfg['gis']['zone'], 60)
            from digitalmodel.common.validate import in_range

            gis = data_set_cfg['gis']
            forward = gis['long_lat_to_northing_easting']
            if forward['flag'] or gis['long_lat_to_x_y']['flag']:
                xy = not forward['flag']
                columns = gis['long_lat_to_x_y'] if xy else forward
                lon = [in_range('Longitude', _number('Longitude', x), -180, 180)
                       for x in df[columns['Longitude']]]
                lat = [in_range('Latitude', _number('Latitude', y), -80, 84)
                       for y in df[columns['Latitude']]]
                # Keep one false northing per survey. Only an all-southern x/y
                # survey uses the southern grid. Both routes use the same PROJ
                # calculation even far from the configured central meridian.
                south = xy and bool(lat) and max(lat) < 0
                p = pyproj.Proj(proj='utm', zone=zone, ellps='WGS84', south=south)
                x, y = ('x', 'y') if xy else ('Easting', 'Northing')
                try:
                    df[x], df[y] = p(lon, lat, errcheck=True)
                except pyproj.exceptions.ProjError as exc:
                    raise ValueError("coordinates cannot be projected in this UTM zone") from exc
            elif gis['northing_easting_to_long_lat']['flag']:
                p = pyproj.Proj(proj='utm', zone=zone, ellps='WGS84')
                inverse = gis['northing_easting_to_long_lat']
                Easting_column = inverse.get('Easting', forward.get('Easting'))
                Northing_column = inverse.get('Northing', forward.get('Northing'))
                east = [_number('Easting', x) for x in df[Easting_column]]
                north = [_number('Northing', y) for y in df[Northing_column]]
                lon, lat = p(east, north, inverse=True)
                for y in lat:
                    in_range('Latitude', y, -80, 84)
                df['Longitude'], df['Latitude'] = lon, lat

        return df

    def dataframe_to_dataframe(self, df, cfg=None):
        df_transposed = self.transpose_df(df, cfg)
        df_transposed = self.add_column_to_df(df_transposed, cfg)

        return df_transposed

    def dataframe_to_dict(self, df, cfg={}):
        json_dict = {}
        if df is not None:
            import json
            orient = cfg.get('orient', 'records')
            if len(df.columns.unique()) == len(df.columns):
                json_string = _table_json(df, orient)
                json_dict = json.loads(json_string)

        return json_dict

    def df_JSON_strings_values_to_dict(self, df, cfg_settings):
        if df is not None:
            if cfg_settings.__contains__('json_transformation'):
                import json
                for column in cfg_settings['json_transformation']['columns']:
                    json_array = []
                    for df_row in range(0, len(df)):
                        json_array.append(json.loads(df.iloc[df_row][column]))
                    df[column] = json_array

        return df.copy()

    def dataframe_to_json(self, df, cfg={}):
        import pandas as pd
        json_string = ""
        if df is not None:
            import json
            orient = cfg.get('orient', 'records')
            index = cfg.get('index', True)
            if index:
                df.insert(0, column='   ', value=list(df.index))

            if len(df.columns.unique()) == len(df.columns):
                df = df.apply(lambda x: pd.Series(x.dropna()), axis=1)
            else:
                df = self.df_transform_repeat_columns_to_unique_columns(df)
            json_string = _table_json(df, orient)
        return json_string

    def df_transform_repeat_columns_to_unique_columns(self, df, transform_character='trailing_alphabet'):
        old_columns = list(df.columns)
        cfg = {'list': old_columns, 'transform_character': transform_character}
        new_columns = self.transform_list_to_unique_list(cfg)
        df.columns = new_columns
        return df

    def transform_list_to_unique_list(self, cfg):
        cfg_temp = {
            'list': ['001', '001', '002'],
            'transform_character': 'trailing_alphabet',
            'result': ['001', '001a', '002']
        }
        old_list = cfg['list']
        old_list.reverse()
        new_list = old_list.copy()
        transform_character = cfg['transform_character']
        for list_index in range(0, len(old_list)):
            list_element = old_list[list_index]
            repeat_element_count = new_list.count(list_element)
            if repeat_element_count == 1:
                pass
            elif repeat_element_count > 1:
                if transform_character == 'trailing_space':
                    new_list[list_index] = new_list[list_index] + ' ' * (repeat_element_count - 1)
                elif transform_character == 'leading_space':
                    new_list[list_index] = ' ' * (repeat_element_count - 1) + new_list[list_index]
                elif transform_character == 'leading_alphabet':
                    new_list[list_index] = 'a' * (repeat_element_count - 1) + new_list[list_index]
                elif transform_character == 'trailing_alphabet':
                    new_list[list_index] = new_list[list_index] + 'a' * (repeat_element_count - 1)

        new_list.reverse()
        return new_list

    def add_column_to_df(self, df, cfg):
        if df is not None:
            add_column_to_transposed_df = cfg.get('add_column_to_transposed_df', None)
            if add_column_to_transposed_df is not None:
                location = add_column_to_transposed_df['location']
                header = add_column_to_transposed_df['header']
                values = add_column_to_transposed_df['values']
                df.insert(loc=location, column=header, value=values)

        return df

    def transpose_df(self, df, cfg):
        df_transposed = df
        if df is not None:
            transposed_df_column_name = cfg.get('transposed_df_column_name', None)
            if transposed_df_column_name is not None:
                transpose_df_columns = df[transposed_df_column_name['column']].tolist()
                if transposed_df_column_name['drop']:
                    df.drop(transposed_df_column_name['column'], axis=1, inplace=True)
                df_transposed = df.T.copy()
                df_transposed.columns = transpose_df_columns
        return df_transposed

    def dataframe_to_html(self, df=None, cfg_settings={}):
        if df is None:
            raise ValueError("df must contain a table")
        index = cfg_settings.get('index', True)
        justify = cfg_settings.get('justify', 'center')
        classes = cfg_settings.get('classes',
                                   'table table-bordered table-responsive-sm table-sm table-striped table-condensed')
        max_cols = cfg_settings.get('max_cols', None)

        if (not cfg_settings.__contains__('json_transformation')) or (cfg_settings['json_transformation'] is None):
            html = df.to_html(index=index, justify=justify, classes=classes, max_cols=max_cols)
            thead = cfg_settings.get('thead', '<thead class="thead-light">')
            html = html.replace('<thead>', thead)
            return html
        else:
            import json
            for column in cfg_settings['json_transformation']['columns']:
                json_array = []
                for df_row in range(0, len(df)):
                    import pandas as pd
                    try:
                        temp_df = pd.DataFrame.from_dict(df.iloc[df_row][column], orient='columns')
                    except Exception:
                        temp_df = pd.DataFrame.from_dict(df.iloc[df_row][column], orient='index')
                    html = self.dataframe_to_html(temp_df)
                    json_array.append(html)
                df[column] = json_array

            df_dict = self.dataframe_to_dict(df)
            return df_dict

    def convert_numpy_types_to_native_python_types(self, cfg):
        if cfg['datatype'] == dict:
            for key in cfg['data'].keys():
                if type(cfg['data'][key]) not in [str, int, float]:
                    cfg['data'].update({key: cfg['data'][key].item()})
            return cfg['data']
        else:
            print("data types not supported")


class TransformData():

    def __init__(self):
        pass

    def get_transformed_data(self, cfg):
        calculate_function = getattr(self, cfg['type'])
        calculate_function(cfg)

    def linear(self, cfg):
        cfg_example1 = {'scale': 1, 'shift': 3, 'data': [1, 2, 3, 4], 'type': 'linear'}
        cfg_example2 = {'scale': 1, 'shift': 3, 'data': 1, 'type': 'linear'}

        import numpy as np
        import pandas as pd
        from digitalmodel.common.validate import finite

        def scalar(name, value):
            try:
                finite(name, value)
            except TypeError as exc:
                raise ValueError(f"{name} must be numeric") from exc
            # Use Python integer arithmetic so fixed-width counts cannot wrap.
            return value.item() if isinstance(value, (np.generic, np.ndarray)) else value

        scale = scalar('scale', cfg['scale'])
        shift = scalar('shift', cfg['shift'])

        def transform(item):
            return scalar('data', scalar('data', item) * scale + shift)

        data = cfg['data']
        if isinstance(data, list):
            cfg['data'] = [transform(item) for item in data]
        elif isinstance(data, np.ndarray):
            cfg['data'] = np.array([transform(item) for item in data.flat]).reshape(data.shape)
        elif isinstance(data, pd.Series):
            cfg['data'] = data.map(transform)
        elif isinstance(data, pd.DataFrame):
            # Each cell is one measurement; labels and index are kept.
            cfg['data'] = data.map(transform)
        else:
            cfg['data'] = transform(data)

        return cfg


if __name__ == '__main__':
    # write better tests
    import sys

    from digitalmodel.infrastructure.utils.private_paths import private_data_path

    # The workbook: first argument, else under DIGITALMODEL_PRIVATE_DATA.
    FileName = sys.argv[1] if len(sys.argv) > 1 else str(private_data_path("Test.xlsx"))
    Columns = ['Arc Length', 'S-N Curve', 'Theta', 'Overall Damage', 'Life (years)']
    CustomData = {
        "FileName": FileName,
        "SheetName": "Sheet1",
        "KeyWords": ['Arc Length'],
        "RowsToSkip": 2,
        "RowsToRead": 1000,
        "Columns": Columns
    }
    # df = xlsx_To_DataFrame(CustomData)
    # print(df)

    import pandas as pd
    save_data = SaveData()
    example_data = {
        'first_name': ['Jason', 'Molly', 'Tina', 'Jake', 'Amy'],
        'last_name': ['Miller', 'Jacobson', 'Ali', 'Milner', 'Cooze'],
        'age': [42, 52, 36, 24, 73],
        'preTestScore': [4, 24, 31, 2, 3],
        'postTestScore': [25, 94, 57, 62, 70]
    }
    df = pd.DataFrame(example_data, columns=['first_name', 'last_name', 'age', 'preTestScore', 'postTestScore'])
    cfg = {'file_name': 'test_file'}
    save_data.df_to_table_as_docx(df, cfg)


class PandasChainedAssignent:

    def __init__(self, chained=None):
        acceptable = [None, 'warn', 'raise']
        if chained not in acceptable:
            raise ValueError("chained must be in " + str(acceptable))
        self.swcw = chained

    def __enter__(self):
        import pandas as pd
        self.saved_swcw = pd.options.mode.chained_assignment
        pd.options.mode.chained_assignment = self.swcw
        return self

    def __exit__(self, *args):
        import pandas as pd
        pd.options.mode.chained_assignment = self.saved_swcw


def transform_df_datetime_to_str(df, date_format='%Y-%m-%d %H:%M:%S'):
    df = df.copy()
    if len(df) > 0:
        df_columns = list(df.columns)
        for column in df_columns:
            if isinstance(df[column].iloc[0], datetime.datetime) or isinstance(df[column].iloc[0], datetime.date):
                import pandas as pd
                df[column] = [None if pd.isna(item) else item.strftime(date_format)
                              for item in df[column].to_list()]

    return df
