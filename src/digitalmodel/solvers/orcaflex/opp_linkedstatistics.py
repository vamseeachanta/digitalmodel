# Standard library imports
import copy
import os
from typing import Any, Dict

# Third party imports
import pandas as pd
from digitalmodel.solvers.orcaflex.opp_config_expansion import (
    check_export_paths,
    check_labels,
    recorded_exports,
)
from digitalmodel.solvers.orcaflex.orcaflex_objects import OrcaFlexObjects
from digitalmodel.solvers.orcaflex.orcaflex_utilities import OrcaflexUtilities

of_objects = OrcaFlexObjects()
ou = OrcaflexUtilities()


class OPPLinkedStatistics:
    def __init__(self) -> None:
        pass

    def get_linked_statistics(
        self, cfg: Dict[str, Any], model_dict, file_name
    ) -> Dict[str, Any]:
        ls_groups = cfg["linked_statistics_settings"]["groups"]

        check_labels(ls_groups)
        linked_statistics_for_file = {}
        df_columns_basic = ["fe_filename", "Label", "run_status", "statistic"]
        for ls_group in ls_groups:
            ls_group_label = ls_group["Label"]
            run_status = None
            statistic = None
            df = pd.DataFrame()
            for ls_cfg in ls_group["Columns"]:
                ls_label = ls_cfg["Label"]
                result_array = [file_name, ls_label, run_status, statistic]
                linked_statistics = self.get_linked_statistics_from_orcaflex_run(
                    model_dict, ls_cfg
                )
                df_columns = df_columns_basic + linked_statistics["variables"]
                result_array = result_array + linked_statistics["values"]
                result_df = pd.DataFrame([result_array], columns=df_columns)
                df = pd.concat([df, result_df], ignore_index=True)

            linked_statistics_for_file.update({ls_group_label: df.copy()})

        return linked_statistics_for_file

    def get_linked_statistics_from_orcaflex_run(self, model_dict, ls_cfg) -> Dict[str, Any]:

        (
            OrcFXAPIObject,
            TimePeriod,
            arclengthRange,
            objectExtra,
            VariableName,
            Statistic_Type,
        ) = of_objects.get_orcaflex_objects(model_dict, ls_cfg)

        # #4966: one variable gave an empty row and a missing object an
        # AttributeError on None; both now name the column that failed.
        if OrcFXAPIObject is None:
            raise KeyError(f"object {ls_cfg.get('ObjectName')!r} is not in the model")
        if isinstance(VariableName, str) or len(VariableName or []) < 2:
            raise ValueError(
                f"linked statistics {ls_cfg.get('Label')!r} need a list of at least "
                f"two variables (the first one and those linked to it); got {VariableName!r}"
            )

        stats = OrcFXAPIObject.LinkedStatistics(VariableName, TimePeriod, objectExtra)

        max_variables = []
        max_values = []
        min_variables = []
        min_values = []

        for idx in range(0, len(VariableName) - 1):
            query = stats.Query(VariableName[0], VariableName[idx + 1])

            if idx == 0:
                max_variables.append("ValueAtMax" + "_" + VariableName[0])
                max_variables.append("TimeOfMax" + "_" + VariableName[0])

                max_values.append(query.ValueAtMax)
                max_values.append(query.TimeOfMax)

            max_variables.append("LinkedValueAtMax" + "_" + VariableName[idx + 1])
            max_values.append(query.LinkedValueAtMax)

            if idx == 0:
                min_variables.append("ValueAtMin" + "_" + VariableName[0])
                min_variables.append("TimeOfMin" + "_" + VariableName[0])
                min_values.append(query.ValueAtMin)
                min_values.append(query.TimeOfMin)

            min_variables.append("LinkedValueAtMin" + "_" + VariableName[idx + 1])
            min_values.append(query.LinkedValueAtMin)

        variables = max_variables + min_variables
        values = max_values + min_values

        linked_statistics = {"variables": variables, "values": values}

        return linked_statistics

    def add_file_result_to_all_results(
        self, linked_statistics, linked_statistics_for_file
    ):
        if not linked_statistics:
            linked_statistics = copy.deepcopy(linked_statistics_for_file)
        else:
            for key in linked_statistics_for_file.keys():
                linked_statistics[key] = pd.concat(
                    [linked_statistics[key], linked_statistics_for_file[key]],
                    ignore_index=True,
                )
        return linked_statistics

    def save_linked_statistics(self, linked_statistics, cfg):
        if not linked_statistics:
            return

        csv_decimal = 6
        if "csv_decimal" in cfg.orcaflex["postprocess"]["linked_statistics"]:
            csv_decimal = cfg.orcaflex["postprocess"]["linked_statistics"][
                "csv_decimal"
            ]

        paths = {
            key: os.path.join(
                cfg["Analysis"]["result_folder"],
                cfg["Analysis"]["file_name_for_overwrite"] + "_linked_" + key + ".csv",
            )
            for key in linked_statistics
        }
        check_export_paths(
            recorded_exports(cfg, skip="linked_statistics")
            + [("linked_statistics", path) for path in paths.values()]
        )
        linked_statistics_array = []
        for key in linked_statistics.keys():
            file_name_with_path = paths[key]
            df = linked_statistics[key]

            df = ou.add_basic_statistics_to_df(df)
            df.round(csv_decimal).to_csv(file_name_with_path, index=False)

            linked_statistics_array.append({"data": file_name_with_path})

        # #4951: added to the block, which also holds the other records.
        # #4966: the block is named by meta.basename, as for the summary; a
        # top-level "basename" is not in the module configuration.
        cfg.setdefault(cfg["meta"]["basename"], {})["linked_statistics"] = {
            "groups": linked_statistics_array
        }
