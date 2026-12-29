import logging
import os
from pathlib import Path

import numpy as np
import pandas as pd
from assetutilities.common.data import ReadData, SaveData

# Third party imports
from assetutilities.common.file_management import FileManagement

# Reader imports
from digitalmodel.common.validate import finite_values
from digitalmodel.hydrodynamics.aqwa.aqwa_utilities import AqwaUtilities

fm = FileManagement()
au = AqwaUtilities()
rd = ReadData()
save_data = SaveData()


def _is_data_row(fields) -> bool:
    """Whether a split line starts with a number, as every table data row does."""
    try:
        float(fields[0])
    except (IndexError, ValueError):
        return False
    return True


class AqwaLISFiles:
    def __init__(self):
        pass

    def router(self, cfg):
        cfg = fm.router(cfg)
        csv_filename_array = []
        for result_item in cfg["result"]:
            df, input_file = self.get_data(cfg, result_item)

            df = self.get_sorted_dataframe(df, result_item)
            df = self.get_output_transformed_data(df, cfg)

            csv_filename = self.save_to_csv(df, result_item, cfg, input_file)
            csv_filename_array.append(csv_filename)
            self.injectSummaryToExcel(df, result_item, cfg)

        cfg[cfg["basename"]] = {"csv_filename": csv_filename_array}

        return cfg

    def get_data(self, cfg, cfg_lis):
        input_files = cfg["file_management"]["input_files"]["LIS"]
        filename_pattern = ""
        df_master = pd.DataFrame()
        for input_file in input_files:
            filename_pattern = Path(input_file).stem

            if cfg_lis.get("category") == "displacement_raos":
                df = self._get_displacement_raos(input_file, structure=cfg_lis.get("structure"))
                df["input_file"] = filename_pattern
                df_master = pd.concat([df_master, df], ignore_index=True)
                continue
            try:
                cfg_file = {"io": input_file, "basename": os.path.basename(input_file)}
                cfg_lis_search_cfg = cfg_lis["search_cfg"]["start"]
                cfg_keyword_lines = {
                    "io": cfg_file["io"],
                    "line": cfg_lis["search_cfg"]["start"].copy(),
                }

                start_keyword_lines = (
                    rd.from_ascii_file_get_line_number_containing_keywords(
                        cfg_keyword_lines
                    )
                )
                start_keyword_line = start_keyword_lines[
                    cfg_lis["search_cfg"]["start"]["occurrence"] - 1
                ]

                cfg_keyword_lines = {
                    "io": cfg_file["io"],
                    "line": cfg_lis["search_cfg"]["end"].copy(),
                }

                end_keyword_lines = (
                    rd.from_ascii_file_get_line_number_containing_keywords(
                        cfg_keyword_lines
                    )
                )
                end_keyword_line = end_keyword_lines[
                    cfg_lis["search_cfg"]["end"]["occurrence"] - 1
                ]

                cfg_data_format = {
                    "io": input_file,
                    "start_line": start_keyword_line,
                    "end_line": end_keyword_line,
                }

                data = rd.from_ascii_file_get_lines_as_string_arrays(cfg_data_format)
                cfg_refine = cfg_lis["search_cfg"]["data_extraction"]
                df = self.get_refine_data_using_cfg(
                    data, cfg_refine, cfg_lis_search_cfg
                )
                df["input_file"] = Path(input_file).stem
                df_master = pd.concat([df_master, df], axis=0)
            except Exception as e:
                raise ValueError(f"LIS extraction failed for {Path(input_file).name}: {e}") from e

        if df_master.empty:
            raise ValueError("LIS extraction produced no rows")
        return df_master, filename_pattern

    def _get_displacement_raos(
        self, input_file: str, structure: int | None = None,
    ) -> pd.DataFrame:
        from digitalmodel.marine_ops.marine_analysis.aqwa_enhanced_parser import AQWAEnhancedParser

        payload = AQWAEnhancedParser().parse_lis_file(input_file, structure=structure)
        rows = []
        for i, frequency in enumerate(payload["frequencies"]):
            for j, heading in enumerate(payload["headings"]):
                row = {"frequency": frequency, "direction": heading}
                for dof, data in payload["raos"].items():
                    row[dof] = data["amplitude"][i, j]
                    row[dof + "_phase"] = data["phase"][i, j]
                rows.append(row)
        if not rows:
            raise ValueError("Displacement RAO extraction produced no rows")
        return pd.DataFrame(rows)

    def get_refine_data_using_cfg(self, data, cfg_refine, cfg_lis_search_cfg):
        refine_data_line_numbers = rd.get_array_rows_containing_keywords(
            data, cfg_refine["key_words"], cfg_refine
        )
        df_data = pd.DataFrame()
        for refine_data_line in refine_data_line_numbers:
            df_refine = self.get_data_for_refine_data_line_number(
                data, refine_data_line, cfg_refine, cfg_lis_search_cfg
            )
            df_data = pd.concat([df_data, df_refine], axis=0)

        if df_data.empty:
            raise ValueError("Configured LIS extraction produced no rows")
        return df_data

    def get_data_for_refine_data_line_number(
        self, data, refine_data_line, cfg_refine, cfg_lis_search_cfg
    ):
        """Read the table rows that follow one header line.

        A blank or text line of one or two fields fewer than the header is
        skipped. Any other text line, or the page marker "1" alone on a line,
        ends the table. A numeric row whose length is not handled raises
        ValueError, so no row is lost (AQ-24).
        """
        columns = self.get_header_columns(data, refine_data_line, cfg_refine)

        def unhandled(fields):
            return ValueError(
                f"table row has {len(fields)} values for {len(columns)} columns: "
                f"{' '.join(fields)!r}"
            )

        cfg_data_trans = cfg_refine["data"]["transform"]
        data_start_line = (
            cfg_data_trans["scale"] * refine_data_line + cfg_data_trans["shift"] - 1
        )
        data_array = data[data_start_line:]
        df = pd.DataFrame(columns=columns)
        for data_line in data_array:
            data_row = data_line.split()
            if len(data_row) == len(columns):
                df.loc[len(df)] = [float(item) for item in data_row]
            elif len(data_row) == len(columns) - 1:
                if (
                    "ACC R.A.O.S-VARIATION WITH WAVE PERIOD/FREQUENCY"
                    in cfg_refine["key_words"]
                ):
                    data_row = data_row[0:2] + [df.iloc[-1, 2]] + data_row[2:]
                    df.loc[len(df)] = [float(item) for item in data_row]
                elif _is_data_row(data_row):
                    raise unhandled(data_row)
            elif len(data_row) == len(columns) - 2:
                is_rao = any("R.A.O." in keyword or "R . A . O ." in keyword
                             for keyword in cfg_lis_search_cfg["key_words"])
                if is_rao:
                    if df.empty:
                        raise ValueError("RAO continuation has no period/frequency row")
                    data_row = list(df.iloc[-1, :2]) + [float(item) for item in data_row]
                    df.loc[len(df)] = data_row
                elif _is_data_row(data_row):
                    raise unhandled(data_row)
            elif len(data_row) == 0:
                if (
                    "P O S I T I O N   R . A . O . S   A T   U S E R - R E Q U E S T E D"
                    in cfg_lis_search_cfg["key_words"]
                ):
                    pass
            elif _is_data_row(data_row) and data_row != ["1"]:
                raise unhandled(data_row)
            else:
                break

        return df

    def get_header_columns(self, data, refine_data_line, cfg_refine):
        if "columns" in cfg_refine["header"]:
            columns = cfg_refine["header"]["columns"]
        else:
            cfg_header_trans = cfg_refine["header"]["transform"]
            header = data[
                cfg_header_trans["scale"] * refine_data_line
                + cfg_header_trans["shift"]
                - 1
            ]
            columns = header.split()
        return columns

    def get_sorted_dataframe(self, df, result_item):
        sort_cfg = result_item["search_cfg"]["data_extraction"].get("sort", None)
        if sort_cfg is not None and sort_cfg["flag"]:
            df.sort_values(by=sort_cfg["columns"], inplace=True)

        return df

    def get_output_transformed_data(self, df, cfg):
        """Append enabled responses to a frame with finite real frequency and RAOs.

        Flags are Boolean. Each selected input needs one fresh output name per
        enabled response. Disabled responses require no columns.
        """
        transform = cfg.get("output_transformation")
        if transform is None:
            return df
        if not isinstance(transform["flag"], (bool, np.bool_)):
            raise ValueError("output_transformation flag must be boolean")
        if not transform["flag"]:
            return df

        enabled = {}
        for key in ("rao_velocity", "rao_acceleration"):
            output = transform["output"][key]
            if not isinstance(output["flag"], (bool, np.bool_)):
                raise ValueError(f"{key} flag must be boolean")
            if output["flag"]:
                enabled[key] = output["columns"]
        if not enabled:
            return df

        columns = transform["input"]["columns"]
        inputs = columns["transform"]
        frequency = columns["frequency"]
        if not isinstance(inputs, (list, tuple)) or not all(
            isinstance(name, str) and name.strip() for name in (frequency, *inputs)
        ):
            raise ValueError("Expected LIS frequency and response column names")
        if not df.columns.is_unique:
            raise ValueError("LIS input column names must be unique")
        reserved = set(df.columns)
        for names in enabled.values():
            if not isinstance(names, (list, tuple)) or len(names) != len(inputs):
                raise ValueError("Expected one LIS output column per input")
            for name in names:
                if not isinstance(name, str) or not name.strip() or name in reserved:
                    raise ValueError(f"Conflicting or invalid LIS output column: {name}")
                reserved.add(name)

        # Check every selected column before mutating the frame, including
        # when the last response is missing or a product overflows.
        omega = finite_values(frequency, df[frequency])
        pending = {}
        amplitudes = [finite_values(column, df[column]) for column in inputs]
        with np.errstate(over="ignore", invalid="ignore"):
            for key, names in enabled.items():
                factor = omega if key == "rao_velocity" else omega**2
                for name, amplitude in zip(names, amplitudes):
                    response = finite_values(name, amplitude * factor)
                    pending[name] = [round(float(x), 4) for x in response]
        for name, response in pending.items():
            df[name] = response
        return df

    def transform_by_data_key(self, df, ot_cfg, frequency_column, transform_data_key):
        """Apply one velocity or acceleration output with the same frame checks."""
        keys = ("rao_velocity", "rao_acceleration")
        if transform_data_key not in keys:
            raise ValueError("Expected rao_velocity or rao_acceleration")
        output = ot_cfg["output"][transform_data_key]
        if not isinstance(output["flag"], (bool, np.bool_)):
            raise ValueError(f"{transform_data_key} flag must be boolean")
        if not output["flag"]:
            return df
        transform = {
            "flag": True,
            "input": {"columns": {**ot_cfg["input"]["columns"], "frequency": frequency_column}},
            "output": {key: output if key == transform_data_key else {"flag": False}
                       for key in keys},
        }
        return self.get_output_transformed_data(df, {"output_transformation": transform})

    def save_to_csv(self, df, result_item, cfg, input_file):
        save_csv = result_item.get("save_csv", True)
        csv_filename = None
        if save_csv:
            sheetname = result_item["inject_into"]["sheetname"]
            csv_filename = os.path.join(
                cfg["Analysis"]["result_folder"], input_file + "_" + sheetname + ".csv"
            )
            df.to_csv(csv_filename, index=False, header=True)

        return csv_filename

    def injectSummaryToExcel(self, df, result_item, cfg):
        if "inject_into" in result_item and result_item["inject_into"]["flag"]:
            inject_into_file = result_item["inject_into"]["filename"]
            file_name = os.path.join(
                cfg["Analysis"]["analysis_root_folder"], inject_into_file
            )
            if not os.path.isfile(file_name):
                raise Exception(
                    f"Inject Into File {file_name} not found for writing summary data"
                )

            sheetname = result_item["inject_into"]["sheetname"]

            cfg_save_to_existing_workbook = {
                "template_file_name": file_name,
                "sheetname": sheetname,
                "saved_file_name": file_name,
                "if_sheet_exists": "replace",
                "df": df,
                "index": False,
            }
            save_data.df_to_sheet_in_existing_workbook(cfg_save_to_existing_workbook)
