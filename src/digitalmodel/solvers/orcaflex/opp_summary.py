# Standard library imports
import copy
import math
import os
from pathlib import Path
import warnings

# Third party imports
import pandas as pd
from assetutilities.common.data import SaveData, TransformData

# Reader imports
from digitalmodel.solvers.orcaflex.opp_range_graph import OPPRangeGraph
from digitalmodel.solvers.orcaflex.opp_time_series import OPPTimeSeries
from digitalmodel.solvers.orcaflex.opp_config_expansion import (
    check_export_paths,
    check_labels,
    recorded_exports,
)
from digitalmodel.solvers.orcaflex.orcaflex_objects import OrcaFlexObjects
from digitalmodel.solvers.orcaflex.orcaflex_utilities import OrcaflexUtilities

save_data = SaveData()
ou = OrcaflexUtilities()
of_objects = OrcaFlexObjects()
opp_ts = OPPTimeSeries()
opp_rg = OPPRangeGraph()


class OPPSummary:
    def __init__(self) -> None:
        pass

    def get_summary_for_file(
        self, cfg: dict, model_dict: dict, file_name: str, not_evaluated=None
    ) -> dict:
        """Return one single-row DataFrame per summary group.

        A column that cannot be evaluated raises. When the caller passes a list
        as ``not_evaluated``, the cell stays blank instead and the group, column
        and reason are appended to that list, which the caller must report.
        """
        summary_groups = cfg["summary_settings"]["groups"]
        check_labels(summary_groups)
        summary_groups_for_file = {}
        for summary_group in summary_groups:
            summary_group_label = summary_group["Label"]

            df_columns = [
                "fe_filename",
                "fe_filename_stem",
                "run_status",
                "start_time",
                "stop_time",
                "description",
                "statistic",
            ]
            check_labels(summary_group["Columns"], df_columns)
            run_status = model_dict["run_status"]
            start_time = model_dict["start_time"]
            stop_time = model_dict["current_time"]
            file_name_for_output = str(Path(file_name).resolve()).replace("\\", "/")
            file_name_stem = Path(file_name).stem

            result_array = [
                file_name_for_output,
                file_name_stem,
                run_status,
                start_time,
                stop_time,
                None,
                None,
            ]
            df = pd.DataFrame([result_array], columns=df_columns)

            for summary_cfg in summary_group["Columns"]:
                try:
                    summary = self.get_summary_from_orcaflex_run(
                        model_dict, summary_cfg
                    )
                except Exception as exc:
                    if not_evaluated is None:
                        raise
                    label = summary_cfg.get("Label")
                    not_evaluated.append(
                        {
                            "group": summary_group_label,
                            "column": label,
                            "reason": f"{type(exc).__name__}: {exc}",
                        }
                    )
                    summary = {"variables": [label], "values": [None]}
                df[summary["variables"]] = summary["values"]

            summary_groups_for_file.update({summary_group_label: df})

        return summary_groups_for_file

    def get_summary_from_orcaflex_run(self, model_dict, summary_cfg):
        variables = []
        values = []
        value = self.process_summary_by_model_and_cfg_item(model_dict, summary_cfg)

        variables.append(summary_cfg["Label"])
        values.append(value)
        summary = {"variables": variables, "values": values}

        return summary

    def add_file_result_to_all_results(
        self, summary: dict, summary_groups_for_file: dict
    ) -> None:
        if not summary:
            summary = copy.deepcopy(summary_groups_for_file)
        else:
            for key in summary_groups_for_file.keys():
                # Handle concatenation to avoid FutureWarning about empty/all-NA columns
                df1 = summary[key]
                df2 = summary_groups_for_file[key]
                
                # Check if either DataFrame is empty
                if df1.empty and df2.empty:
                    summary[key] = df1  # Keep empty structure
                elif df1.empty:
                    summary[key] = df2.copy()
                elif df2.empty:
                    summary[key] = df1  # Keep existing summary
                else:
                    # Both DataFrames have data - concatenate them
                    # Suppress FutureWarning about empty or all-NA columns
                    with warnings.catch_warnings():
                        warnings.filterwarnings(
                            "ignore", 
                            category=FutureWarning,
                            message=".*DataFrame concatenation with empty or all-NA.*"
                        )
                        summary[key] = pd.concat(
                            [df1, df2], 
                            ignore_index=True, 
                            sort=False
                        )

        return summary

    def save_summary(self, summary, cfg):
        """Write one CSV per group and record the files in ``cfg``.

        The record is ``cfg[basename]["summary"]["groups"]``. It used to be put
        in a copy that every caller discarded (#4951).
        """
        if not summary:
            return cfg

        csv_decimal = 6
        if "csv_decimal" in cfg.orcaflex["postprocess"]["summary"]:
            csv_decimal = cfg.orcaflex["postprocess"]["summary"]["csv_decimal"]

        paths = {
            key: os.path.join(
                cfg["Analysis"]["result_folder"],
                cfg["Analysis"]["file_name"] + "_" + key + ".csv",
            )
            for key in summary
        }
        check_export_paths(
            recorded_exports(cfg, skip="summary")
            + [("summary", path) for path in paths.values()]
        )
        summary_array = []
        for key in summary.keys():
            df = summary[key]
            file_name = paths[key]

            statistics_cfg = cfg["orcaflex"]["postprocess"]["summary"].get("statistics", {})
            if any(statistics_cfg.get(key) for key in ("Minimum", "Maximum", "Mean", "StdDev")):
                df = ou.add_basic_statistics_to_df(df)

            df.round(csv_decimal).to_csv(file_name, index=False)

            summary_array.append({"data": file_name, "label": key})

        cfg.setdefault(cfg["meta"]["basename"], {})["summary"] = {
            "groups": summary_array
        }
        return cfg

    def process_summary_by_model_and_cfg_item(self, model_dict, cfg_item):
        RangeDF = pd.DataFrame()
        self._check_column(cfg_item)

        (
            OrcFXAPIObject,
            TimePeriod,
            arclengthRange,
            objectExtra,
            VariableName,
            Statistic_Type,
        ) = of_objects.get_orcaflex_objects(model_dict, cfg_item)
        if OrcFXAPIObject is None:
            raise KeyError(f"object {cfg_item['ObjectName']!r} is not in the model")

        if cfg_item["Command"] == "Range Graph":
            output = opp_rg.get_RangeGraph(
                OrcFXAPIObject, TimePeriod, VariableName, arclengthRange, objectExtra
            )

            AdditionalDataName = "X"
            RangeDF[AdditionalDataName] = output.X

            output_value = self.get_additional_data(
                cfg_item, RangeDF, VariableName, output, Statistic_Type
            )
        elif cfg_item["Command"] == "TimeHistory":
            output = opp_ts.get_TimeHistory(
                model_dict, OrcFXAPIObject, TimePeriod, objectExtra, VariableName
            )

            output_value = self.get_additional_data(
                cfg_item, RangeDF, VariableName, output, Statistic_Type
            )

        elif cfg_item["Command"] in ["Static Result", "StaticResult"]:
            output_value = self.get_StaticResult(
                model_dict, OrcFXAPIObject, VariableName, objectExtra
            )
        elif cfg_item["Command"] in ["GetData", "Get Data"]:
            OrcFXAPIObject, VariableName = of_objects.get_input_data_variable_name(
                cfg_item, OrcFXAPIObject, VariableName
            )
            output_value = self.get_input_data(OrcFXAPIObject, VariableName)

        return output_value

    COMMANDS = (
        "Range Graph", "TimeHistory", "Static Result", "StaticResult", "GetData", "Get Data"
    )
    STATISTICS = ("Max", "Min", "Mean")

    @classmethod
    def _check_column(cls, cfg_item):
        """Refuse a column that cannot give a value, before reading results (#4951)."""
        command = cfg_item.get("Command")
        if command not in cls.COMMANDS:
            raise ValueError(
                f"unknown Command {command!r}; supported: {', '.join(cls.COMMANDS)}"
            )
        if command not in ("Range Graph", "TimeHistory"):
            return
        statistic = cfg_item.get("Statistic_Type")
        if statistic not in cls.STATISTICS:
            raise ValueError(
                f"unknown Statistic_Type {statistic!r}; "
                f"supported: {', '.join(cls.STATISTICS)}"
            )
        if (
            command == "Range Graph"
            and cfg_item.get("Variable") == "API STD 2RD Method 1"
            and statistic == "Mean"
        ):
            # This interface only supports Method 1 extrema, as in opp_range_graph.
            raise ValueError(
                "'Mean' of 'API STD 2RD Method 1' is not established; "
                "only Max and Min are supported"
            )

    def get_summary_df_columns(self, summary_group_cfg):
        if self.load_matrix is None:
            load_matrix_columns = []
        else:
            load_matrix_columns = self.load_matrix.columns.to_list()

        columns = ["FileName", "Description"]
        summary_columns = self.get_summary_value_columns(summary_group_cfg)
        df_columns = load_matrix_columns + columns + summary_columns

        return df_columns

    def get_summary_value_columns(self, summary_group_cfg):
        summary_columns = []
        for item in summary_group_cfg["Columns"]:
            if type(item["Label"]) == list:
                summary_columns = summary_columns + item["Label"]
            else:
                summary_columns.append(item["Label"])
        return summary_columns

    def transform_output(self, cfg):
        """Apply the configured transform to ``cfg["data"]`` in place."""
        TransformData().get_transformed_data(cfg)
        return cfg

    def get_additional_data(self, cfg, RangeDF, VariableName, output, Statistic_Type):
        """Max, Min or Mean of a range graph or time history.

        #4966: pandas skipped NaN in a range graph, so a NaN node was left out
        of the extreme without notice, and an unknown statistic gave None. A
        non-finite or empty result and an unknown statistic now raise.
        """
        if Statistic_Type not in self.STATISTICS:
            raise ValueError(
                f"unknown Statistic_Type {Statistic_Type!r}; "
                f"supported: {', '.join(self.STATISTICS)}"
            )

        if cfg["Command"] == "Range Graph":
            values = [float(x) for x in getattr(output, Statistic_Type)]
            if VariableName == "API STD 2RD Method 1":
                if Statistic_Type == "Mean":
                    raise ValueError(
                        "'Mean' of 'API STD 2RD Method 1' is not established; "
                        "only Max and Min are supported"
                    )
                self._check_finite(values, VariableName)
                # OrcaFlex 10.2a and later already return utilisation.
                if any(x < 0 for x in values):
                    raise ValueError("negative Method 1 utilisation")
            if VariableName != "X":
                RangeDF[VariableName] = values
        else:
            values = [float(x) for x in output]
        self._check_finite(values, VariableName)

        if Statistic_Type == "Max":
            output_value = max(values)
        elif Statistic_Type == "Min":
            output_value = min(values)
        else:
            output_value = math.fsum(values) / len(values)

        if cfg.__contains__("transform"):
            # A copy: the configuration is shared by all files.
            trans_cfg = copy.deepcopy(cfg["transform"])
            trans_cfg["data"] = output_value
            transformed_cfg = self.transform_output(trans_cfg)
            output_value = transformed_cfg["data"]

        return output_value

    @staticmethod
    def _check_finite(values, VariableName):
        if len(values) == 0:
            raise ValueError(f"{VariableName!r} returned no values")
        bad = [i for i, x in enumerate(values) if not math.isfinite(x)]
        if bad:
            raise ValueError(
                f"{VariableName!r} has {len(bad)} non-finite value(s), first at "
                f"index {bad[0]}; the statistic is not established"
            )

    def get_StaticResult(
        self, model_dict, OrcFXAPIObject, VariableName, objectExtra=None
    ):
        """Return the static result. A missing object or a failed read raises (#4951)."""
        if OrcFXAPIObject is None:
            raise KeyError(f"object for static result {VariableName!r} is not in the model")
        return OrcFXAPIObject.StaticResult(VariableName, objectExtra)

    def get_input_data(self, OrcFXAPIObject, VariableName):
        if "RefCurrent" in VariableName[0]:
            output_value = getattr(OrcFXAPIObject, VariableName[0])
        else:
            output_value = OrcFXAPIObject.GetData(VariableName[0], VariableName[1])

        return output_value
