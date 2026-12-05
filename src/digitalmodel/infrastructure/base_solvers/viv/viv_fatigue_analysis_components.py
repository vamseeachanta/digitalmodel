import os
import re
import statistics
import logging
import pandas as pd
import numpy as np

from assetutilities.common.data import FromString
from assetutilities.common.data import ReadData
from assetutilities.common.data import SaveData
from assetutilities.common.visualizations import Visualization


def _is_section_after_14_2(line):
    """True for a numbered heading after 14.2, e.g. "14.3 the overall ..." or "15. re,st".

    The first field after the number must be a word: a field that parses as a
    number, including nan and inf ("15.0 nan 0.2 2"), marks a table row. A line
    of exactly four fields has the table-row shape and is never a heading
    ("15.0 nanx 1 2", "14.3 e5 x y"); no v4.3e heading has four fields.
    """
    if len(line.split()) == 4:
        return False
    match = re.match(r"(\d+)\.(\d*) ([a-z]\S*)", line)
    if not match or (int(match[1]), int(match[2] or 0)) <= (14, 2):
        return False
    try:
        float(match[3])
    except ValueError:
        return True
    return False


def read_viv_cycles_per_year(report_path):
    """Qualify a single-mode response rate from a SHEAR7 report path.

    The layout follows the SHEAR7 v4.3e sample output, section 14.2, read on
    2026-12-05: https://web.mit.edu/shear7/shear7out.html. There the table is
    followed by section 14.3, then 14.4, 14.5, 15 and 16. The version 4.11b
    guide linked from https://shear7.com/support/ returned HTTP 404 on
    2026-12-05; v4.11/4.12 mode-frequency tables are not qualified.
    """
    try:
        with open(report_path) as report:
            lines = [" ".join(line.lower().split()) for line in report]
        lines.append("")  # Permit a final mode list or table at EOF.
        cutoff = "the number of modes above cutoff is:"
        counts = [line for line in lines if line.startswith(cutoff)]
        if counts != [cutoff + " 1"]:
            raise ValueError("a run-wide rate requires exactly one mode above cutoff")
        i = lines.index(counts[0])
        listed = "these modes are:"
        if not lines[i + 1].startswith(listed):
            raise ValueError("expected one listed responding mode")
        # The mode number may follow on the same line or on the next line.
        same_line = lines[i + 1][len(listed):].split()
        if same_line:
            mode_tokens, end = same_line, i + 2
        else:
            mode_tokens, end = lines[i + 2].split(), i + 3
        if len(mode_tokens) != 1 or lines[end] != "":
            raise ValueError("expected one listed responding mode")
        mode = int(mode_tokens[0])
        if mode <= 0:
            raise ValueError(f"invalid responding mode {mode}")

        # Supported legacy layout: SHEAR7 v4.3e sample output, section 14.2:
        # https://web.mit.edu/shear7/shear7out.html
        # The header and dashed rule below follow that output example.
        # Each excited mode has a stress upcrossing rate at maximum damage.
        # Use only the single mode above cutoff; ignore other excited rows.
        # v4.11/4.12 mode-frequency tables are not qualified by this parser.
        header = "mode no. location (x/l) damage rate upcrossing frequency (hz)"
        if lines.count(header) != 1:
            raise ValueError("expected one upcrossing frequency table in Hz")
        i = lines.index(header)
        if not re.fullmatch("-+", lines[i + 1]):
            raise ValueError("expected an upcrossing frequency table rule")
        rows = lines[i + 2:]
        matches = []
        for row in rows:
            if not row:
                continue
            # The table ends at EOF or at a later numbered section heading; the
            # v4.3e sample follows 14.2 with "14.3 The Overall Maximum ...".
            # Any other content, including an earlier heading number, is a row.
            if _is_section_after_14_2(row):
                break
            fields = row.split()
            if len(fields) != 4:
                raise ValueError(f"malformed upcrossing frequency row: {row!r}")
            try:
                row_mode = int(fields[0])
            except ValueError as exc:
                raise ValueError(f"malformed upcrossing frequency row: {row!r}") from exc
            if row_mode == mode:
                matches.append(fields[3])
        if len(matches) != 1:
            raise ValueError(
                f"expected one upcrossing row for responding mode {mode}, found {len(matches)}"
            )
        rate = matches[0]
        frequency = float(rate)
        # Retain the existing histogram's 365.25-day annualization convention;
        # this is a year-duration choice, not a SHEAR7 output-table value.
        # The table reports Hz (full cycles per second).
        cycles = frequency * (365.25 * 24 * 3600)
        if not np.isfinite(cycles) or cycles <= 0:
            raise ValueError(f"invalid annual cycle count for {frequency} Hz")
        return cycles
    except (OSError, IndexError, ValueError) as exc:
        raise ValueError(f"Could not qualify SHEAR7 response frequency in {report_path}: {exc}") from exc


class VIVFatigueAnalysisComponents:
    def __init__(self, cfg):
        self.cfg = cfg
        self.get_model_state_information()

    def get_model_state_information(self):
        if self.cfg["default"].__contains__("model_state_information"):
            if self.cfg["default"]["model_state_information"]["flag"]:
                if self.cfg["default"]["model_state_information"].__contains__(
                    "from_csv"
                ):
                    file_name = self.cfg["default"]["model_state_information"][
                        "from_csv"
                    ]["io"]
                    attribute = self.cfg["default"]["model_state_information"][
                        "from_csv"
                    ]["label"]
                setattr(self, attribute, pd.read_csv(file_name))

    def shear7_viv_fatigue_analysis(self):
        self.read_shear7_viv_plt_files()
        self.get_viv_modes_excited()
        self.get_total_viv_fatigue()
        self.tabulate_viv_results()
        self.plot_viv_tables()
        self.tabulate_overall_viv_results()

    def get_viv_modes_excited(self):
        read_data = ReadData()
        save_data = SaveData()

        SheetNames = []
        self.viv_modes_excited_df_array = []
        columns = ["io", "dominant_mode", "min_mode", "max_mode"]
        self.viv_modes_excited_summary = pd.DataFrame(columns=columns)
        for file_index in range(0, len(self.cfg["Shear7_sets"])):
            SheetNames.append(str(file_index))
            io = (
                self.cfg["Shear7_sets"][file_index]["io"][
                    0 : len(self.cfg["Shear7_sets"][file_index]["io"]) - 3
                ]
                + "out"
            )
            print("Reading file {}".format(io))
            try:
                lines = read_data.from_ascii_file_get_lines_as_string_arrays({"io": io})
                file_df = self._read_mode_table(read_data, io, lines)
                if not file_df.empty:
                    dominant_mode = file_df.loc[file_df["Power Ratio"] == 1, "Mode Number"].iloc[0]
                    min_mode, max_mode = self._excited_mode_bounds(lines)
                    self.viv_modes_excited_summary.loc[len(self.viv_modes_excited_summary)] = [
                        io, dominant_mode, min_mode, max_mode,
                    ]
            except (OSError, IndexError, KeyError, TypeError, ValueError) as exc:
                raise ValueError(f"Could not read SHEAR7 mode table in {io}: {exc}") from exc

            self.viv_modes_excited_df_array.append(file_df)

            cfg_temp = {
                "FileName": self.cfg["Analysis"]["result_folder"]
                + self.cfg["Analysis"]["file_name"]
                + "_"
                + "viv_modes_excited.xlsx",
                "SheetNames": SheetNames,
                "thin_border": True,
            }
            save_data.DataFrameArray_To_xlsx_openpyxl(
                self.viv_modes_excited_df_array, cfg_temp
            )
            file_name = (
                self.cfg["Analysis"]["result_folder"]
                + self.cfg["Analysis"]["file_name"]
                + "_"
                + "viv_modes_excited_summary.csv"
            )
            self.viv_modes_excited_summary.to_csv(file_name)

    @staticmethod
    def _read_mode_table(read_data, io, lines):
        footer = next((i for i, line in enumerate(lines) if "No. of potentially excited modes" in line), None)
        if footer is None:
            raise ValueError("missing mode table footer")
        header = next((i for i, line in enumerate(lines[:footer])
                       if re.match(r"\s*(?:mode|freq)\s+no\.\s+frequency\b", line, re.I)), None)
        # The ASCII reader uses one-based, inclusive line numbers.
        table_end = footer - 1
        if header is None or header + 4 > table_end:
            marker = lines[footer]
            if re.search(r"No\. of potentially excited modes\s*[:=]?\s*0\s*$", marker):
                return pd.DataFrame()
            raise ValueError("missing mode table rows")

        return read_data.from_ascii_file_get_structured_data_delimited_white_space({
            "io": io,
            "start_line": header + 4,
            "end_line": table_end,
            "DataFrame": True,
            "delimiter": "space",
            "columns": [
                "Mode Number", "Frequency", "Modal Force", "Modal Damping",
                "Modal Power", "Power Ratio", "Power Ratio to exponent",
            ],
        }).apply(pd.to_numeric)

    @staticmethod
    def _excited_mode_bounds(lines):
        bounds = {}
        for line in lines:
            for name, value in re.findall(r"\b(Nmmin|Nmmax)\s*=\s*(\d+)\b", line, re.I):
                bounds[name.lower()] = int(value)
        return bounds.get("nmmin"), bounds.get("nmmax")

    def read_shear7_viv_plt_files(self):
        read_data = ReadData()
        self.viv_plt_df_array = []
        for file_index in range(0, len(self.cfg["Shear7_sets"])):
            cfg_temp = self.cfg["Shear7_sets"][file_index]
            print("Reading file {}".format(cfg_temp["io"]))
            cfg_temp.update(
                {
                    "delimiter": "space",
                    "columns": [
                        "x/L",
                        "RMS Displacement",
                        "unknown",
                        "RMS Accleration",
                        "RMS Stress",
                        "Damage (1/year)",
                        "Cf",
                    ],
                    "DataFrame": True,
                }
            )
            if os.stat(cfg_temp["io"]).st_size == 0:
                file_df = pd.DataFrame()
            else:
                file_df = (
                    read_data.from_ascii_file_get_structured_data_delimited_white_space(
                        cfg_temp
                    )
                )
                file_df = self.add_riser_length_to_shear7_result(file_df)
            self.viv_plt_df_array.append(file_df)

    def get_total_viv_fatigue(self):
        self.total_viv_fatigue = pd.DataFrame()
        if not self.viv_plt_df_array:
            raise ValueError("Incomplete VIV aggregate: no SHEAR7 results")
        for file_index, profile in enumerate(self.viv_plt_df_array):
            source = self.cfg["Shear7_sets"][file_index]["io"]
            if profile.empty:
                raise ValueError(f"Incomplete VIV aggregate: empty SHEAR7 result in {source}")
            if file_index == 0:
                grid = profile["x/L"].to_numpy()
            if not np.array_equal(grid, profile["x/L"].to_numpy()):
                raise ValueError(f"Incompatible x/L grid in {source}")

        total = pd.DataFrame({"x/L": grid, "total_damage": 0.0})
        for file_index, profile in enumerate(self.viv_plt_df_array):
            probability = self.cfg["Shear7_sets"][file_index]["probability"] / 100
            weighted_damage = profile["Damage (1/year)"] * probability
            profile["current_profile_damage_per_year"] = weighted_damage
            total["total_damage"] += weighted_damage.to_numpy()

        self.total_viv_fatigue = self.add_riser_length_to_shear7_result(total)

    def tabulate_viv_results(self):
        save_data = SaveData()

        if self.cfg.__contains__("viv_tables"):
            self.viv_tables = []
            SheetNames = []
            columns = [
                "label",
                "file_index",
                "probability",
                "duration",
                "max_damage_rate",
                "event_damage",
                "event_damage_with_fos",
                "max_damage_per_year",
                "total_damage",
                "percent_damage",
            ]
            for table_index in range(0, len(self.cfg.viv_tables["length"])):
                SheetNames.append(self.cfg.viv_tables["length"][table_index]["label"])
                df = pd.DataFrame(columns=columns)
                section = self.cfg.viv_tables["length"][table_index]
                # Each component owns both endpoints for its independent maximum.
                total = self.total_viv_fatigue
                in_section = total["elevation_above_mudline"].between(section["start"], section["end"])
                section_damage = total["total_damage"].where(in_section)
                total_damage = section_damage.max()
                governing_node = None
                if pd.notna(total_damage) and total_damage != 0:
                    # For tied maxima use the first node in solver grid order.
                    governing_node = section_damage.argmax()
                for file_index in range(0, len(self.viv_plt_df_array)):
                    label = self.cfg["Shear7_sets"][file_index]["label"]
                    probability = (
                        self.cfg["Shear7_sets"][file_index]["probability"] / 100
                    )
                    if self.cfg["Shear7_sets"][file_index].__contains__("duration"):
                        duration = self.cfg["Shear7_sets"][file_index]["duration"]
                    else:
                        duration = 20
                    if not self.viv_plt_df_array[file_index].empty:
                        profile = self.viv_plt_df_array[file_index]
                        in_section = profile["elevation_above_mudline"].between(
                            section["start"], section["end"]
                        )
                        max_damage_rate = profile.loc[in_section, "Damage (1/year)"].max()
                        weighted_damage = profile["current_profile_damage_per_year"]
                        max_damage_per_year = weighted_damage[in_section].max()
                        percent_damage = np.nan
                        if governing_node is not None:
                            contribution = weighted_damage.iloc[governing_node]
                            percent_damage = contribution / total_damage * 100
                        event_damage = max_damage_rate * duration
                        event_damage_with_fos = (
                            event_damage
                            * self.cfg.default["Analysis"]["viv_fatigue"][
                                "factor_of_safety"
                            ]
                        )
                        row_array = [
                            label,
                            file_index,
                            probability,
                            duration,
                            max_damage_rate,
                            event_damage,
                            event_damage_with_fos,
                            max_damage_per_year,
                            total_damage,
                            percent_damage,
                        ]
                    else:
                        row_array = [
                            label,
                            file_index,
                            probability,
                            duration,
                            0,
                            0,
                            0,
                            0,
                            0,
                        ]
                    df.loc[len(df)] = row_array
                self.viv_tables.append(df)

            cfg_temp = {
                "FileName": self.cfg["Analysis"]["result_folder"]
                + self.cfg["Analysis"]["file_name"]
                + "_"
                + "viv_summary_individual.xlsx",
                "SheetNames": SheetNames,
                "thin_border": True,
            }

            save_data.DataFrameArray_To_xlsx_openpyxl(self.viv_tables, cfg_temp)

    def tabulate_overall_viv_results(self):
        save_data = SaveData()

        if self.cfg.__contains__("viv_tables"):
            self.viv_tables = []
            SheetNames = ["overall"]
            columns = ["label", "total_damage"]
            df = pd.DataFrame(columns=columns)
            for table_index in range(0, len(self.cfg.viv_tables["length"])):
                label = self.cfg.viv_tables["length"][table_index]["label"]
                if not self.total_viv_fatigue.empty:
                    section = self.cfg.viv_tables["length"][table_index]
                    total_damage = self.total_viv_fatigue.loc[
                        self.total_viv_fatigue["elevation_above_mudline"].between(
                            section["start"], section["end"]
                        ), "total_damage"
                    ].max()
                    row_array = [label, total_damage]
                else:
                    row_array = [label, 0]
                df.loc[len(df)] = row_array

            self.viv_tables.append(df)

            cfg_temp = {
                "FileName": self.cfg["Analysis"]["result_folder"]
                + self.cfg["Analysis"]["file_name"]
                + "_"
                + "viv_summary_combined.xlsx",
                "SheetNames": SheetNames,
                "thin_border": True,
            }

            save_data.DataFrameArray_To_xlsx_openpyxl(self.viv_tables, cfg_temp)
            cfg_temp = {
                "FileName": self.cfg["Analysis"]["result_folder"]
                + self.cfg["Analysis"]["file_name"]
                + "_"
                + "total_viv_fatigue.xlsx",
                "SheetNames": ["total_viv_fatigue"],
            }
            save_data.DataFrameArray_To_xlsx_openpyxl(
                [self.total_viv_fatigue], cfg_temp
            )

    def plot_viv_tables(self):
        if self.cfg.__contains__("viv_tables") and self.cfg.viv_tables.__contains__(
            "plot"
        ):
            for table_index in range(0, len(self.cfg.viv_tables["length"])):
                viz = Visualization()
                plt_settings = self.cfg.viv_tables["plot"][0]
                plt_settings.update(
                    {
                        "file_name": self.cfg["Analysis"]["result_folder"]
                        + self.cfg["Analysis"]["file_name"]
                        + "_"
                        + plt_settings["file_suffix"]
                        + "_"
                        + self.cfg.viv_tables["length"][table_index]["label"]
                        + ".png"
                    }
                )
                viz.from_df_columns(self.viv_tables[table_index], plt_settings)
                viz.add_title_and_axis_labels()
                viz.add_x_y_scale_formats()
                viz.add_reference_lines_and_spans()
                viz.add_legend()
                print(
                    "Saving {0} plot for event damage  ..".format(
                        plt_settings["file_suffix"]
                    )
                )
                viz.save_and_close()

            # % damage contribution plot
            for table_index in range(0, len(self.cfg.viv_tables["length"])):
                viz = Visualization()
                plt_settings = self.cfg.viv_tables["plot"][1]
                plt_settings.update(
                    {
                        "file_name": self.cfg["Analysis"]["result_folder"]
                        + self.cfg["Analysis"]["file_name"]
                        + "_"
                        + plt_settings["file_suffix"]
                        + "_"
                        + self.cfg.viv_tables["length"][table_index]["label"]
                        + ".png"
                    }
                )
                viz.from_df_columns(self.viv_tables[table_index], plt_settings)
                viz.add_title_and_axis_labels()
                print(
                    "Saving {0} plot for percentage damage  ..".format(
                        plt_settings["file_suffix"]
                    )
                )
                viz.save_and_close()

            # % damage contribution plot
            for table_index in range(0, len(self.cfg.viv_tables["length"])):
                viz = Visualization()
                plt_settings = self.cfg.viv_tables["plot"][1]
                plt_settings.update(
                    {
                        "file_name": self.cfg["Analysis"]["result_folder"]
                        + self.cfg["Analysis"]["file_name"]
                        + "_"
                        + plt_settings["file_suffix"]
                        + "_top_15_"
                        + self.cfg.viv_tables["length"][table_index]["label"]
                        + ".png"
                    }
                )
                df = (
                    self.viv_tables[table_index]
                    .sort_values(by=["percent_damage"], ascending=False)
                    .copy()
                )
                if len(df) > 20:
                    df["file_index"] = df["file_index"] + 1
                    df["file_index"] = df["file_index"].apply(str)
                    viz.from_df_columns(df.head(15), plt_settings)
                    viz.add_title_and_axis_labels()
                    print(
                        "Saving {0} plot for percentage damage  ..".format(
                            plt_settings["file_suffix"]
                        )
                    )
                    viz.save_and_close()

    def add_riser_length_to_shear7_result(self, df):
        x = list(df["x/L"])
        if hasattr(self, "riser_stack_up_properties"):
            logging.info(
                "Utilizing riser stack up properties for Shear7 X calculations"
            )
            xp = self.riser_stack_up_properties.shear7_bottom_x_by_L.tolist()
            fp = (
                self.riser_stack_up_properties.component_bottom_elevation_above_mudline.tolist()
            )
            result = np.interp(x, xp, fp)
        else:
            logging.info(
                "Utilizing model_state_information from configuration file for Shear7 X calculations"
            )
            model_length = self.cfg.model_state_information["from_dict"]["model_length"]
            model_start = self.cfg.model_state_information["from_dict"]["model_start"]
            result = [(item * model_length + model_start) for item in x]
        df["elevation_above_mudline"] = result

        return df

    def save_viv_fatigue_life_visualizations(self):
        viz = Visualization()
        for plot_index in range(0, len(self.cfg.viv_plots["combined"])):
            plt_settings = self.cfg.viv_plots["combined"][plot_index]
            plt_settings.update(
                {
                    "file_name": self.cfg["Analysis"]["result_folder"]
                    + self.cfg["Analysis"]["file_name"]
                    + "_"
                    + plt_settings["file_suffix"]
                    + ".png"
                }
            )
            viz.from_df_columns(self.total_viv_fatigue, plt_settings)
            viz.add_title_and_axis_labels()
            viz.add_text_fields()
            viz.save_and_close()

        for plot_index in range(0, len(self.cfg.viv_plots["individual"])):
            plt_settings = self.cfg.viv_plots["individual"][plot_index]
            plt_settings.update(
                {
                    "file_name": self.cfg["Analysis"]["result_folder"]
                    + self.cfg["Analysis"]["file_name"]
                    + "_"
                    + plt_settings["file_suffix"]
                    + ".png"
                }
            )
            if self.cfg.Shear7_sets[0].__contains__("label"):
                plt_settings.update(
                    {"array_label": [[item["label"]] for item in self.cfg.Shear7_sets]}
                )
            else:
                plt_settings.update(
                    {
                        "array_label": [
                            [str(item)] for item in range(0, len(self.cfg.Shear7_sets))
                        ]
                    }
                )
            viz.from_df_array(self.viv_plt_df_array, plt_settings)
            viz.add_title_and_axis_labels()
            if len(self.viv_plt_df_array) <= 10:
                viz.add_legend()
            viz.add_text_fields()
            viz.save_and_close()

    def get_wave_fatigue_result(self):
        self.read_orcaflex_wave_fatigue()
        self.add_riser_length_axis_to_orcaflex_result()

    def read_orcaflex_wave_fatigue(self):
        read_data = ReadData()
        cfg_temp = self.cfg["WaveFatigue_Sets"][0]
        self.total_wave_fatigue = read_data.xlsx_to_df_by_keyword_search(cfg_temp)

    def add_riser_length_axis_to_orcaflex_result(self):
        x = list(self.total_wave_fatigue["Arc Length"])
        xp = (
            self.riser_stack_up_properties.component_bottom_elevation_from_end_A.tolist()
        )
        fp = (
            self.riser_stack_up_properties.component_bottom_elevation_above_mudline.tolist()
        )
        result = np.interp(x, xp, fp)
        self.total_wave_fatigue["elevation_above_mudline"] = result

    def get_combined_fatigue(self):
        self.combined_fatigue = pd.DataFrame()
        self.combined_fatigue["elevation_above_mudline"] = self.total_viv_fatigue[
            "elevation_above_mudline"
        ]
        self.combined_fatigue["total_viv_fatigue_damage"] = self.total_viv_fatigue[
            "total_damage"
        ]
        self.combined_fatigue[
            "total_wave_fatigue_damage"
        ] = self.get_wave_fatigue_converted_to_viv_divisions()
        self.combined_fatigue["total_combined_fatigue_damage"] = (
            self.total_viv_fatigue["total_damage"]
            + self.combined_fatigue["total_wave_fatigue_damage"]
        )

    def get_viv_histograms(self):
        self.viv_histogram_df_array = []
        for file_index in range(0, len(self.viv_plt_df_array)):
            histogram_file = self.get_yearly_histogram_object_from_viv_run(file_index)
            self.viv_histogram_df_array.append(histogram_file)

    def get_viv_cummulative_histograms(self):
        self.probability_array = []
        self.simulation_duration_array = []
        self.shear7_bins = list(
            range(
                self.cfg["histogram"]["shear7"]["range"][0],
                self.cfg["histogram"]["shear7"]["range"][1],
                self.cfg["histogram"]["shear7"]["bins"],
            )
        )
        self.viv_cummulative_histograms = pd.DataFrame(
            self.shear7_bins, columns=["bins"]
        )
        for label_index in range(0, len(self.viv_histogram_df_array[0].columns) - 1):
            label = self.histogram_labels[label_index]
            self.viv_cummulative_histograms[label] = pd.Series(
                [0] * len(self.shear7_bins)
            )

        self.viv_file_label_array = []
        for file_index in range(0, len(self.cfg["Shear7_sets"])):
            file_label = "cp_{:02d}".format(file_index)
            self.viv_file_label_array.append(file_label)
            self.probability_array.append(
                self.cfg["Shear7_sets"][file_index]["probability"]
            )
            for label_index in range(
                0, len(self.viv_histogram_df_array[0].columns) - 1
            ):
                label = self.histogram_labels[label_index]
                self.viv_cummulative_histograms[label] = (
                    self.viv_cummulative_histograms[label]
                    + self.viv_histogram_df_array[file_index][label]
                    * self.probability_array[file_index]
                    / 100
                )

        self.viv_file_label_array.append("cummulative_histograms")
        self.viv_histogram_df_array.append(self.viv_cummulative_histograms.copy())

        self.qa_histograms()
        self.viv_file_label_array.append("histograms_qa")
        self.viv_histogram_df_array.append(self.sum_df)

    def qa_histograms(self):
        from digitalmodel.infrastructure.utils.ETL_components import ETL_components

        etl_components = ETL_components(cfg=None)
        self.sum_df = etl_components.get_sum_df_from_df_array(
            self.viv_histogram_df_array
        )

    def save_viv_histograms(self):
        from digitalmodel.infrastructure.utils.data import SaveData

        save_data = SaveData()
        cfg_temp = {
            "FileName": self.cfg["Analysis"]["result_folder"]
            + self.cfg["Analysis"]["file_name"]
            + "_viv_histograms.xlsx",
            "SheetNames": self.viv_file_label_array,
            "thin_border": True,
        }
        save_data.DataFrameArray_To_xlsx_openpyxl(self.viv_histogram_df_array, cfg_temp)

    def get_yearly_histogram_object_from_viv_run(self, file_index):
        if self.viv_plt_df_array[file_index].empty:
            source = self.cfg["Shear7_sets"][file_index]["io"]
            raise ValueError(f"Incomplete VIV histogram: empty SHEAR7 result in {source}")
        self.shear7_bins = list(
            range(
                self.cfg["histogram"]["shear7"]["range"][0],
                self.cfg["histogram"]["shear7"]["range"][1],
                self.cfg["histogram"]["shear7"]["bins"],
            )
        )
        histogram_file = pd.DataFrame(self.shear7_bins, columns=["bins"])
        half_cycles_per_period = {}
        self.histogram_labels = []
        for line_item_index in range(0, len(self.riser_stack_up_properties)):
            if self.riser_stack_up_properties.iloc[line_item_index]["stack_length"] > 0:
                component = self.riser_stack_up_properties.iloc[line_item_index][
                    "component"
                ]
                shear7_x_by_L = self.riser_stack_up_properties.iloc[line_item_index][
                    "shear7_x_by_L_at_max_damage"
                ]
                RadialPos = "Outer"
                component_average_elevation_above_mudline = statistics.mean(
                    [
                        self.riser_stack_up_properties.iloc[line_item_index][
                            "component_bottom_elevation_above_mudline"
                        ],
                        self.riser_stack_up_properties.iloc[line_item_index][
                            "component_top_elevation_above_mudline"
                        ],
                    ]
                )
                label = (
                    component
                    + ", "
                    + RadialPos
                    + "Dia, max_dam, @avg elev {:.1f}".format(
                        component_average_elevation_above_mudline
                    )
                )

                self.histogram_labels.append(label)
                histogram_object = (
                    self.get_histogram_object_at_shear7_x_by_L_from_viv_run(
                        file_index, shear7_x_by_L
                    )
                )
                # Each bin contains half cycles per period.
                half_cycles_per_period[label] = np.asarray(histogram_object)

        # A run with no stress range needs no response rate; zero counts stay zero.
        if any(counts.any() for counts in half_cycles_per_period.values()):
            cycles_per_year = self.get_viv_cycles_per_year(file_index)
        else:
            cycles_per_year = 0
        for label, counts in half_cycles_per_period.items():
            histogram_file[label] = counts * cycles_per_year

        return histogram_file

    def get_histogram_object_at_shear7_x_by_L_from_viv_run(
        self, file_index, shear7_x_by_L
    ):
        x = shear7_x_by_L
        if self.viv_plt_df_array[file_index].empty:
            source = self.cfg["Shear7_sets"][file_index]["io"]
            raise ValueError(f"Incomplete VIV histogram: empty SHEAR7 result in {source}")

        xp = self.viv_plt_df_array[file_index]["x/L"].tolist()
        fp = self.viv_plt_df_array[file_index]["RMS Stress"].tolist()
        rms_stress = np.interp(x, xp, fp) / 1000
        # A sinusoidal period supplies two rainflow half cycles at the peak-to-peak range.
        stress_range = 2 * np.sqrt(2) * rms_stress
        edges = [*self.shear7_bins, self.cfg["histogram"]["shear7"]["range"][1]]
        if len(edges) < 2:
            raise ValueError("A stress histogram requires at least two bin edges")
        if stress_range == 0:
            return [0] * len(self.shear7_bins)
        if not edges[0] <= stress_range <= edges[-1]:
            raise ValueError(f"Stress range {stress_range} outside histogram bins")

        counts, _ = np.histogram([stress_range, stress_range], bins=edges)
        return counts.tolist()

    def get_viv_cycles_per_year(self, file_index):
        """Full cycles in a 365.25-day year for a single responding SHEAR7 mode."""
        report_path = os.path.splitext(self.cfg["Shear7_sets"][file_index]["io"])[0] + ".out"
        return read_viv_cycles_per_year(report_path)

    def get_viv_fundamental_natural_frequency(self, file_index):
        read_data = ReadData()
        io = self.cfg["Shear7_sets"][file_index]["io"][:-3] + "out"
        try:
            cfg = self.cfg["histogram"]["shear7"]["fundamental_natural_frequency"]["from_ascii"]
            source = {**cfg, "io": io}
            line = read_data.from_ascii_file_get_line_number_containing_keywords(source)[0]
            text = read_data.from_ascii_file_get_lines_as_string_arrays(
                {**source, "start_line": line, "end_line": line}
            )[0]
            token = FromString().get_value_by_delimiter({**cfg["filter"], "text": text})
            frequency = float(str(token).split("(")[0])
            if not np.isfinite(frequency) or frequency <= 0:
                raise ValueError(f"expected a finite positive frequency, got {frequency}")
        except (OSError, IndexError, KeyError, TypeError, ValueError) as exc:
            raise ValueError(f"Could not read SHEAR7 frequency in {io}: {exc}") from exc
        return frequency

    def get_wave_cummulative_histograms(self):
        read_data = ReadData()
        cfg_temp = {"files": {"from_xlsx": [self.cfg["histogram"]["wave"]]}}
        self.wave_cummulative_histograms = read_data.from_xlsx(cfg_temp)

    def get_combined_histograms(self):
        wave = self.wave_cummulative_histograms
        viv = self.viv_cummulative_histograms
        if not np.array_equal(wave["bins"], viv["bins"]):
            raise ValueError("Wave and VIV histogram bins differ")
        unmatched = wave.columns.symmetric_difference(viv.columns)
        if len(unmatched):
            raise ValueError(f"Wave and VIV histogram components differ: {unmatched.tolist()}")
        # The cumulative sheets contain only bin starts. Use each source's declared range.
        try:
            wave_upper = self.cfg["histogram"]["wave"]["range"][1]
            viv_upper = self.cfg["histogram"]["shear7"]["range"][1]
        except (KeyError, IndexError, TypeError) as exc:
            raise ValueError("Wave and VIV histogram bins require a declared upper edge") from exc
        if wave_upper is None or viv_upper is None or wave_upper != viv_upper:
            raise ValueError(f"Wave and VIV histogram bins have incompatible upper edges: {wave_upper}, {viv_upper}")
        combined = wave.copy()
        for label in wave.columns.drop("bins"):
            combined[label] = wave[label] + viv[label].to_numpy()
        self.combined_histograms = combined

    def save_combined_histograms(self):
        from digitalmodel.infrastructure.utils.data import SaveData

        save_data = SaveData()
        df_array = [
            self.combined_histograms,
            self.wave_cummulative_histograms,
            self.viv_cummulative_histograms,
        ]
        cfg_temp = {
            "FileName": self.cfg["Analysis"]["result_folder"]
            + self.cfg["Analysis"]["file_name"]
            + "_combined_histograms.xlsx",
            "SheetNames": ["combined_fatigue", "wave_fatigue", "viv fatigue"],
            "thin_border": True,
        }
        save_data.DataFrameArray_To_xlsx_openpyxl(df_array, cfg_temp)

    def get_wave_fatigue_converted_to_viv_divisions(self):
        x = self.combined_fatigue.elevation_above_mudline.tolist()
        xp = self.total_wave_fatigue.elevation_above_mudline.tolist()
        xp.reverse()
        fp = list(self.total_wave_fatigue["Overall Damage"])
        fp.reverse()
        result = np.interp(x, xp, fp)

        return result

    def save_results_and_visualizations(self):
        self.add_fatigue_damage_results_to_df()
        self.save_fatigue_summary_result()
        self.save_visualizations()

    def save_fatigue_summary_result(self):
        save_data = SaveData()
        basefile_name = (
            self.cfg["Analysis"]["result_folder"] + self.cfg["Analysis"]["file_name"]
        )
        self.combined_fatigue.to_csv(basefile_name + "_combined_fatigue.csv")
        self.riser_stack_up_properties.to_csv(basefile_name + "_damage_results.csv")
        columns_for_tabular_results = [
            "component",
            "component_bottom_elevation_above_mudline",
            "stack_length",
            "StressOD",
            "StressID",
            "max_damage",
            "elevation_above_mudline_at_max_damage",
            "total_viv_max_damage",
            "total_wave_max_damage",
        ]
        column_headers_for_tabular_results = [
            "Component",
            "Bottom Elev above Mudline",
            "Lenth",
            "Stress OD",
            "Stress ID",
            "Max Damage",
            "Max Damage Elev",
            "VIV at Max Damage",
            "Wave at Max Damage",
        ]
        tabular_results_df = self.riser_stack_up_properties[
            self.riser_stack_up_properties["stack_length"] > 0
        ][columns_for_tabular_results].copy()
        tabular_decimal_array = pd.Series(
            [0, 2, 1, 4, 4, 5, 2, 5, 5], index=tabular_results_df.columns.values
        )
        tabular_results_df = tabular_results_df.round(tabular_decimal_array)
        for row_index in range(0, len(tabular_results_df)):
            tabular_results_df.max_damage.iloc[row_index] = np.format_float_scientific(
                tabular_results_df.max_damage.iloc[row_index], unique=False, precision=2
            )
            tabular_results_df.total_viv_max_damage.iloc[
                row_index
            ] = np.format_float_scientific(
                tabular_results_df.total_viv_max_damage.iloc[row_index],
                unique=False,
                precision=2,
            )
            tabular_results_df.total_wave_max_damage.iloc[
                row_index
            ] = np.format_float_scientific(
                tabular_results_df.total_wave_max_damage.iloc[row_index],
                unique=False,
                precision=2,
            )

        tabular_results_df.columns = column_headers_for_tabular_results

        save_data.df_to_table_as_image(
            tabular_results_df,
            cfg={"file_name": basefile_name + "_damage_result_summary"},
        )
        save_data.df_to_table_as_docx(
            tabular_results_df,
            cfg={"file_name": basefile_name + "_damage_result_summary"},
        )
        tabular_results_df.to_csv(basefile_name + "_damage_result_summary.csv")

    def add_fatigue_damage_results_to_df(self):
        for line_item_index in range(0, len(self.riser_stack_up_properties)):
            if self.riser_stack_up_properties.iloc[line_item_index]["stack_length"] > 0:
                component_start = self.riser_stack_up_properties.iloc[line_item_index][
                    "component_bottom_elevation_above_mudline"
                ]
                component_end = self.riser_stack_up_properties.iloc[line_item_index][
                    "component_top_elevation_above_mudline"
                ]
                if line_item_index - 1 >= 0:
                    if (
                        self.riser_stack_up_properties.iloc[line_item_index - 1][
                            "component"
                        ]
                        == "Upper FJ"
                    ):
                        component_end = component_end - 1.0
                if line_item_index + 1 < len(self.riser_stack_up_properties):
                    if (
                        self.riser_stack_up_properties.iloc[line_item_index + 1][
                            "component"
                        ]
                        == "Lower FJ"
                    ):
                        component_start = component_start + 1.0

                damage_along_component = self.combined_fatigue[
                    "total_combined_fatigue_damage"
                ][
                    self.combined_fatigue["elevation_above_mudline"].between(
                        component_start, component_end
                    )
                ]
                maximum_damage = damage_along_component.max()
                maximum_damage_index = damage_along_component.idxmax()

                self.riser_stack_up_properties.loc[
                    line_item_index, "max_damage"
                ] = maximum_damage
                self.riser_stack_up_properties.loc[
                    line_item_index, "total_viv_max_damage"
                ] = self.combined_fatigue.iloc[maximum_damage_index][
                    "total_viv_fatigue_damage"
                ]
                self.riser_stack_up_properties.loc[
                    line_item_index, "total_wave_max_damage"
                ] = self.combined_fatigue.iloc[maximum_damage_index][
                    "total_wave_fatigue_damage"
                ]
                elevation_above_mudline_at_max_damage = self.combined_fatigue.iloc[
                    maximum_damage_index
                ]["elevation_above_mudline"]
                self.riser_stack_up_properties.loc[
                    line_item_index, "elevation_above_mudline_at_max_damage"
                ] = elevation_above_mudline_at_max_damage
                self.riser_stack_up_properties.loc[
                    line_item_index, "shear7_x_by_L_at_max_damage"
                ] = self.get_shear7_x_by_L_from_elevation_above_mudline(
                    elevation_above_mudline_at_max_damage
                )
                self.riser_stack_up_properties.loc[
                    line_item_index, "elevation_from_end_A_at_max_damage"
                ] = self.get_elevation_from_end_A_from_elevation_above_mudline(
                    elevation_above_mudline_at_max_damage
                )
            else:
                self.riser_stack_up_properties.loc[line_item_index, "max_damage"] = None
                self.riser_stack_up_properties.loc[
                    line_item_index, "elevation_above_mudline_at_max_damage"
                ] = None
                self.riser_stack_up_properties.loc[
                    line_item_index, "shear7_x_by_L_at_max_damage"
                ] = None
                self.riser_stack_up_properties.loc[
                    line_item_index, "elevation_from_end_A_at_max_damage"
                ] = None

    def get_shear7_x_by_L_from_elevation_above_mudline(self, x):
        xp = (
            self.riser_stack_up_properties.component_bottom_elevation_above_mudline.tolist()
        )
        xp.reverse()
        fp = self.riser_stack_up_properties.shear7_bottom_x_by_L.tolist()
        fp.reverse()
        result = np.interp(x, xp, fp)

        return result

    def get_elevation_from_end_A_from_elevation_above_mudline(self, x):
        xp = (
            self.riser_stack_up_properties.component_bottom_elevation_above_mudline.tolist()
        )
        xp.reverse()
        fp = (
            self.riser_stack_up_properties.component_bottom_elevation_from_end_A.tolist()
        )
        fp.reverse()
        result = np.interp(x, xp, fp)

        return result

    def save_visualizations(self):
        viz = Visualization()
        plt_settings = self.cfg["plot_settings"][0]
        plt_settings.update(
            {
                "file_name": self.cfg["Analysis"]["result_folder"]
                + self.cfg["Analysis"]["file_name"]
                + ".png"
            }
        )
        viz.from_df_columns(self.combined_fatigue, plt_settings)
        viz.add_title_and_axis_labels()
        viz.add_legend()
        # viz.plt.grid()
        viz.save_and_close()

    def orcaflex_wave_fatigue_analysis(self):
        cfg = self.cfg

        viz_data = Visualization()
        read_data = ReadData()
        save_data = SaveData()

        if cfg["default"]["plot_fatigue_life"]:
            print("Preparing wave fatigue life plots")
            dfArray = []
            dfSummary = pd.DataFrame(
                columns=["FileName"] + cfg["FatigueLifeReadingSets"][0]["Label"]
            )
            for fileIndex in range(0, len(cfg["FatigueLifeReadingSets"])):
                customdata = {
                    "FileName": cfg["FatigueLifeReadingSets"][fileIndex]["io"],
                    "SheetName": cfg["FatigueLifeReadingSets"][fileIndex]["sheet_name"],
                    "KeyWords": cfg["FatigueLifeReadingSets"][fileIndex]["KeyWords"],
                    "RowsToSkip": cfg["FatigueLifeReadingSets"][fileIndex][
                        "RowsToSkip"
                    ],
                    "RowsToRead": cfg["FatigueLifeReadingSets"][fileIndex][
                        "RowsToRead"
                    ],
                    "Columns": cfg["FatigueLifeReadingSets"][fileIndex]["Columns"],
                    "FactorOfSafety": cfg["FatigueLifeReadingSets"][fileIndex][
                        "FactorOfSafety"
                    ],
                }

                df = read_data.superseded_xlsx_to_df_by_keyword_search(customdata)
                df["Life (years)"] = df["Life (years)"] / customdata["FactorOfSafety"]

                #  For plot
                customdata = {
                    "PltSupTitle": cfg["FatigueLifePlotSettings"]["PltSupTitle"],
                    "PltTitle": cfg["FatigueLifePlotSettings"]["PltTitle"],
                    "PltXLabel": cfg["FatigueLifePlotSettings"]["PltXLabel"],
                    "PltYLabel": cfg["FatigueLifePlotSettings"]["PltYLabel"],
                    "Label": cfg["FatigueLifePlotSettings"]["PltLabel"],
                    "Axhline": [cfg["FatigueLifePlotSettings"]["LifeLimit"]],
                    "PltColumns": ["Arc Length", "Life (years)"],
                    # 'Text': 'MAWP Reduced, Flaw dimension o: s={0} and c={1},  Min. Measured WT ={2}' .format(LMLSummaryDF.iloc[0]['s'], LMLSummaryDF.iloc[0]['c'], LMLSummaryDF.iloc[0]['tmm']),
                    "TextFields": [
                        {"x": 2000, "y": 40, "Text": "Minimum Fatigue Life"}
                    ],
                    "FileName": cfg["Analysis"]["result_folder"]
                    + os.path.basename(
                        cfg["FatigueLifeReadingSets"][fileIndex]["io"]
                    ).replace(".xlsx", ""),
                    "XLimRanges": cfg["FatigueLifePlotSettings"]["XLimRanges"],
                    "YLimRanges": cfg["FatigueLifePlotSettings"]["YLimRanges"],
                }
                viz_data.plotCustomFatigue(df, customdata)

                dfArray.append(df)

                rowDF = []
                rowDF.append(customdata["FileName"])
                UniqueSNCurves = df["S-N Curve"].unique()
                for SNCurveIndex in range(0, len(UniqueSNCurves)):
                    rowDF.append(
                        df[df["S-N Curve"] == UniqueSNCurves[SNCurveIndex]][
                            customdata["PltColumns"][1]
                        ].min()
                    )

                dfSummary.loc[len(dfSummary)] = rowDF

            #  For plot
            customdata = {
                "PltSupTitle": cfg["FatigueLifePlotSettings"]["PltSupTitle"],
                "PltTitle": cfg["FatigueLifePlotSettings"]["PltTitle"],
                "PltXLabel": cfg["FatigueLifePlotSettings"]["PltXLabel"],
                "PltYLabel": cfg["FatigueLifePlotSettings"]["PltYLabel"],
                "Label": cfg["FatigueLifePlotSettings"]["PltLabel"],
                "Axhline": [cfg["FatigueLifePlotSettings"]["LifeLimit"]],
                "PltColumns": ["Arc Length", "Life (years)"],
                # 'Text': 'MAWP Reduced, Flaw dimension o: s={0} and c={1},  Min. Measured WT ={2}' .format(LMLSummaryDF.iloc[0]['s'], LMLSummaryDF.iloc[0]['c'], LMLSummaryDF.iloc[0]['tmm']),
                "TextFields": [{"x": 500, "y": 40, "Text": "Minimum Fatigue Life"}],
                "FileName": cfg["Analysis"]["result_folder"]
                + "Life_"
                + cfg["Analysis"]["file_name"],
                "XLimRanges": cfg["FatigueLifePlotSettings"]["XLimRanges"],
                "YLimRanges": cfg["FatigueLifePlotSettings"]["YLimRanges"],
                "LineStyles": cfg["FatigueLifePlotSettings"]["LineStyles"],
                "Colors": cfg["FatigueLifePlotSettings"]["Colors"],
            }
            viz_data.plotCustomFatigueComparison(dfArray, customdata, cfg)
            save_data.saveDataFrame(
                dfSummary,
                cfg["Analysis"]["result_folder"] + cfg["Analysis"]["file_name"],
            )

        if cfg["default"]["plot_damage_distribution"]:
            damage_by_direction_array = []
            damage_by_direction_summed_df = pd.DataFrame()
            for fileIndex in range(0, len(cfg["DamageContribution"]["ReadingSets"])):
                customdata = {
                    "FileName": cfg["DamageContribution"]["ReadingSets"][fileIndex][
                        "io"
                    ],
                    "SheetName": cfg["DamageContribution"]["ReadingSets"][fileIndex][
                        "sheet_name"
                    ],
                    "KeyWords": cfg["DamageContribution"]["ReadingSets"][fileIndex][
                        "KeyWords"
                    ],
                    "RowsToSkip": cfg["DamageContribution"]["ReadingSets"][fileIndex][
                        "RowsToSkip"
                    ],
                    "RowsToRead": cfg["DamageContribution"]["ReadingSets"][fileIndex][
                        "RowsToRead"
                    ],
                    "Columns": cfg["DamageContribution"]["ReadingSets"][fileIndex][
                        "Columns"
                    ],
                }

                df = read_data.superseded_xlsx_to_df_by_keyword_search(customdata)
                print(df)
                print("Check dataframe for any format errors")
                max_series = df.loc[len(df) - 1, df.columns[3:19]]
                max_column = max_series[max_series == max_series.max()].index[0]
                sum_of_damage = df.ix[len(df) - 1, max_column]
                df_by_direction = pd.DataFrame()
                for set_index in range(
                    0,
                    len(
                        cfg["DamageContribution"]["ReadingSets"][fileIndex][
                            "direction_sets"
                        ]["sets"]
                    ),
                ):
                    start_row = cfg["DamageContribution"]["ReadingSets"][fileIndex][
                        "direction_sets"
                    ]["sets"][set_index]["start_row"]
                    end_row = cfg["DamageContribution"]["ReadingSets"][fileIndex][
                        "direction_sets"
                    ]["sets"][set_index]["end_row"]
                    column = cfg["DamageContribution"]["ReadingSets"][fileIndex][
                        "direction_sets"
                    ]["columns"][set_index]
                    df_by_direction[column] = (
                        df.ix[start_row:end_row, max_column].values
                        / sum_of_damage
                        * 100
                    )

                damage_by_direction_array.append(df_by_direction)
                damage_by_direction_sum_array_column = cfg["DamageContribution"][
                    "ReadingSets"
                ][fileIndex]["label"]
                damage_by_direction_summed_df[
                    damage_by_direction_sum_array_column
                ] = df_by_direction.sum().values
                damage_by_direction_summed_df.index = (
                    damage_by_direction_array[0].sum().index
                )
                plt_settings = cfg["DamageContribution"]["ReadingSets"][fileIndex][
                    "viz"
                ]
                plt_settings.update(
                    {
                        "file_name": cfg["Analysis"]["result_folder"]
                        + cfg["Analysis"]["file_name"]
                        + "_damage_by_direction_"
                        + "{0}".format(fileIndex)
                        + ".png"
                    }
                )
                viz_data.from_df_get_plot(df_by_direction, plt_settings)

        plt_settings = cfg["DamageContribution"]["viz"]
        plt_settings.update(
            {
                "file_name": cfg["Analysis"]["result_folder"]
                + cfg["Analysis"]["file_name"]
                + "_damage_by_direction"
                + ".png"
            }
        )
        viz_data.from_df_get_plot(damage_by_direction_summed_df, plt_settings)
