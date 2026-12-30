# Standard library imports
import copy
import logging

# Third party imports
import numpy as np
import pandas as pd

from digitalmodel.common.validate import finite, finite_values, in_range, positive

# Reader imports
from digitalmodel.infrastructure.utils.ETL_components import ETL_components
from digitalmodel.solvers.orcaflex.opp_config_expansion import (
    check_export_paths,
    check_labels,
    time_series_paths,
)
from digitalmodel.solvers.orcaflex.orcaflex_objects import OrcaFlexObjects
from digitalmodel.solvers.orcaflex.rainflow_bins import (
    rainflow_bin_edges,
    rainflow_bin_starts,
    rainflow_histogram,
    rainflow_settings,
)

# #3838: routed through the facade instead of `import OrcFxAPI`, so the binding
# is not loaded before a version can be selected.
from digitalmodel.solvers.orcaflex.orcaflex_api import available, lazy_api

OrcFxAPI = lazy_api() if available() else None
if OrcFxAPI is None:
    logging.debug("OrcFxAPI not available")


of_objects = OrcaFlexObjects()


class OPPTimeSeries:
    def __init__(self) -> None:
        pass

    def get_time_series_data(self, cfg, model_dict, file_name):
        """Write one CSV per group for this file and return the record of them.

        The workflow supplies a simulation path, unique nonblank text labels
        and an integral CSV precision. A period is a solver name, a finite
        time or a pair of times. Open bounds use finite model times.
        Histories and timestamps must be aligned, nonempty
        one-dimensional arrays of finite real values.

        The record is also appended to ``cfg[basename]["time_series"]``. A
        destination already recorded by a summary, linked-statistics or
        earlier time-series export raises ``ValueError`` before any write.
        All column labels are checked first. Each successful write is recorded
        immediately, even if a later group fails to save. An unreadable column
        stays blank in the CSV and is listed with its reason under
        ``not_evaluated``, which the caller must treat as a file failure (#4951).
        """
        ts_groups = cfg["time_series_settings"]["groups"]
        basename = cfg["meta"]["basename"]
        paths = time_series_paths(cfg, file_name)
        check_export_paths(cfg, [("time_series", path) for path in paths])
        settings = cfg["orcaflex"]["postprocess"]["time_series"]
        csv_decimal = finite("csv_decimal", settings.get("csv_decimal", 6))
        if not csv_decimal.is_integer():
            raise ValueError("csv_decimal must be an integer")
        for ts_group in ts_groups:
            check_labels(ts_group["Columns"], {"time"})

        written = []
        record = {"time_series": {"groups": written}, "file_name": file_name}
        cfg.setdefault(basename, {}).setdefault("time_series", []).append(record)
        for ts_group, output_file_name in zip(ts_groups, paths, strict=True):
            group_label = ts_group["Label"]
            df = pd.DataFrame()
            failed_labels = []
            for column_cfg in ts_group["Columns"]:
                # Work on a copy: the configuration is shared by all files, and
                # an open end time must resolve to each file's own stop time.
                ts_cfg = copy.deepcopy(column_cfg)
                period = ts_cfg.get("SimulationPeriod")
                if isinstance(period, (list, tuple)) and len(period) == 2:
                    start, stop = period
                    if start is None:
                        start = finite("start_time", model_dict["start_time"])
                    if stop is None:
                        stop = finite("stop_time", model_dict["stop_time"])
                    period = [start, stop]
                ts_label = ts_cfg["Label"]
                try:
                    if isinstance(period, (list, tuple)):
                        ts_cfg["SimulationPeriod"] = finite_values("SimulationPeriod", period).tolist()
                    elif "SimulationPeriod" in ts_cfg and not isinstance(period, str):
                        ts_cfg["SimulationPeriod"] = finite("SimulationPeriod", period)
                    time_series, times = self.get_time_series_from_orcaflex_run(
                        model_dict, ts_cfg
                    )
                    times = finite_values("time", times)
                    time_series = finite_values(ts_label, time_series)
                    if times.ndim != 1 or not times.size or time_series.shape != times.shape:
                        raise ValueError("expected one value per timestamp and a nonempty history")
                    if "time" in df and not np.array_equal(df["time"], times):
                        raise ValueError("time series timestamps differ within the group")
                    if "time" not in df:
                        df["time"] = times
                    df[ts_label] = time_series
                except Exception as exc:
                    logging.error(
                        f"Error getting time series data for {ts_label} in group {group_label}: {exc}"
                    )
                    failed_labels.append(ts_label)
                    record.setdefault("not_evaluated", []).append(
                        {"group": group_label, "column": ts_label, "reason": str(exc)}
                    )
            if "time" not in df.columns:
                continue  # No valid history to export. Failures stay in the record.
            for ts_label in failed_labels:
                df[ts_label] = np.nan
            df.round(int(csv_decimal)).to_csv(output_file_name, index=False)
            written.append({"label": group_label, "data": output_file_name})
        return record

    def get_time_series_from_orcaflex_run(self, model_dict, cfg_time_series):
        """Gets time series data from an OrcaFlex run

        Args:
            model: OrcaFlex model object
            cfg_time_series: Configuration dictionary containing time series settings

        Returns:
            Time series data from the OrcaFlex analysis
        """

        (
            OrcFXAPIObject,
            TimePeriod,
            arclengthRange,
            objectExtra,
            VariableName,
            Statistic_Type,
        ) = of_objects.get_orcaflex_objects(model_dict, cfg_time_series)
        model = model_dict["model"]

        if OrcFXAPIObject is None:
            raise KeyError(
                f"object {cfg_time_series.get('ObjectName')!r} is not in the model"
            )
        times = model.SampleTimes(TimePeriod)
        time_series = OrcFXAPIObject.TimeHistory(
            VariableName, TimePeriod, objectExtra=objectExtra
        )

        return time_series, times

    def get_TimeHistory(
        self, model_dict, OrcFXAPIObject, TimePeriod, objectExtra, VariableName
    ):
        """Return the time history. A missing object or a failed read raises (#4951)."""
        if OrcFXAPIObject is None:
            raise KeyError(f"object for time history {VariableName!r} is not in the model")
        if objectExtra is None:
            return OrcFXAPIObject.TimeHistory(VariableName, TimePeriod)
        return OrcFXAPIObject.TimeHistory(VariableName, TimePeriod, objectExtra)

    def prepare_histogram_bins_for_output(self):
        rain_flow_settings = rainflow_settings(self.cfg)
        bins = list(rainflow_bin_edges(rain_flow_settings))
        no_of_bins = len(bins) - 1
        self.detailed_histograms_array = []
        no_of_files = len(self.simulation_filenames)
        for time_series_index in range(0, len(self.cfg.time_series)):
            time_series_cfg = self.cfg.time_series[time_series_index]
            SummaryDF = None
            AddSummaryColumnsArray = []
            if (
                (len(self.cfg.Summary) > 0)
                and time_series_cfg.__contains__("AddSummaryToHistograms")
                and time_series_cfg["AddSummaryToHistograms"]
            ):
                SummaryDF = self.SummaryDFAllFiles[time_series_index]
                Summary_cfg = self.cfg.Summary[time_series_index]
                AddSummaryColumnsArray = [
                    item["Label"] for item in Summary_cfg["Columns"]
                ]
            columns = self.get_detailed_histogram_df_columns(
                rain_flow_settings, AddSummaryColumnsArray
            )
            detailed_histograms = pd.DataFrame(columns=columns)
            for file_index in range(0, no_of_files):
                histogram = self.HistogramAllFiles[file_index][time_series_index]
                SimulationDuration = self.get_SimulationDuration(file_index)
                seastate_probability = self.get_seastate_probability(file_index)
                if (len(histogram) > 0) and (seastate_probability > 0):
                    loading_condition_array = self.get_loading_condition_array(
                        file_index
                    )
                    AddSummary_array = self.get_AddSummary_array(
                        SummaryDF, file_index, AddSummaryColumnsArray
                    )
                    for bin_index in range(0, no_of_bins):
                        bin_range_array = [bins[bin_index], bins[bin_index + 1]]
                        histogram_cycles = histogram[bin_index]
                        histogram_cycles_per_year = (
                            histogram_cycles * (365.25 * 24 * 3600) / SimulationDuration
                        )
                        histogram_cycles_per_year_with_probability = (
                            histogram_cycles_per_year * seastate_probability
                        )
                        histogram_cycle_array = [
                            histogram_cycles,
                            histogram_cycles_per_year,
                            histogram_cycles_per_year_with_probability,
                        ]
                        histogram_bin_array = bin_range_array + histogram_cycle_array
                        df_row = (
                            loading_condition_array
                            + histogram_bin_array
                            + AddSummary_array
                        )
                        detailed_histograms.loc[len(detailed_histograms)] = df_row
            Label = time_series_cfg["Label"]

            self.detailed_histograms_array.append(
                {"label": Label, "data": detailed_histograms}
            )

    def generate_cummulative_histograms(self):

        self.all_histogram_file_dfs = []
        self.probability_array = []
        self.simulation_duration_array = []
        self.file_label_array = []
        # Bin starts of the per-run histogram edges: "bins" is a count (#4349).
        bins = rainflow_bin_starts(rainflow_settings(self.cfg))
        cummulative_histogram_df = pd.DataFrame(bins, columns=["bins"])
        for time_series_index in range(0, len(self.HistogramAllFiles[0])):
            label = self.histogram_labels[time_series_index]
            cummulative_histogram_df[label] = pd.Series([0] * len(bins))

        for file_index in range(0, len(self.cfg["Analysis"]["input_files"]["no_ext"])):
            file_label = self.simulation_Labels[file_index]["Label"]
            self.file_label_array.append(file_label)
            exposure = self.cfg["Files"][file_index]
            self.probability_array.append(in_range("probability", exposure["probability"], 0, 100))
            self.simulation_duration_array.append(
                positive("simulation_duration", exposure["simulation_duration"])
            )
            histogram_file_df = pd.DataFrame(bins, columns=["bins"])
            for time_series_index in range(0, len(self.HistogramAllFiles[0])):
                label = self.histogram_labels[time_series_index]
                histogram_file_df[label] = pd.Series(
                    self.HistogramAllFiles[file_index][time_series_index]
                    * (365.25 * 24 * 3600)
                    / self.simulation_duration_array[file_index],
                    index=histogram_file_df.index,
                )
                cummulative_histogram_df[label] = (
                    cummulative_histogram_df[label]
                    + histogram_file_df[label]
                    * self.probability_array[file_index]
                    / 100
                )
            self.all_histogram_file_dfs.append(histogram_file_df.copy())

        self.file_label_array.append("cummulative_histograms")
        self.all_histogram_file_dfs.append(cummulative_histogram_df.copy())

        self.qa_histograms()
        self.file_label_array.append("histograms_qa")
        self.all_histogram_file_dfs.append(self.sum_df)

    def qa_histograms(self):
        etl_components = ETL_components(cfg=None)
        self.sum_df = etl_components.get_sum_df_from_df_array(
            self.all_histogram_file_dfs
        )

    def post_process_histograms(self, model, FileObjectName):
        histogram_array = []
        self.histogram_labels = []

        for time_series_index in range(0, len(self.cfg["time_series"])):
            cfg_temp = self.cfg["time_series"][time_series_index]
            self.histogram_labels.append(cfg_temp["Label"])
            histogram_object = self.get_histogram_object_from_orcaflex_run(
                FileObjectName, cfg_temp, model
            )
            histogram_array.append(histogram_object)

        return histogram_array

    def get_histogram_object_from_orcaflex_run(
        self, FileObjectName, cfg_histogram, model
    ):

        # Read Object
        OrcFXAPIObject = model[FileObjectName]
        SimulationPeriod = cfg_histogram["SimulationPeriod"]
        TimePeriod = of_objects.get_TimePeriodObject(SimulationPeriod)
        VariableName = cfg_histogram["Variable"]
        ArcLength = cfg_histogram["ArcLength"][0]
        RadialPos_text = cfg_histogram["RadialPos"]
        if RadialPos_text == "Outer":
            RadialPos = 1
        elif RadialPos_text == "Inner":
            RadialPos = 0
        Theta = cfg_histogram["Theta"]
        objectExtra = OrcFxAPI.oeLine(
            ArcLength=ArcLength, RadialPos=RadialPos, Theta=Theta
        )
        rain_flow_half_cycles = OrcFXAPIObject.RainflowHalfCycles(
            VariableName, TimePeriod, objectExtra=objectExtra
        )
        return rainflow_histogram(rain_flow_half_cycles, rainflow_settings(self.cfg))

    def get_detailed_histogram_df_columns(
        self, rain_flow_settings, AddSummaryColumnsArray
    ):
        if self.load_matrix is None:
            load_matrix_columns = []
        else:
            load_matrix_columns = self.load_matrix.columns.to_list()
        if (
            rain_flow_settings.__contains__("BinLabels")
            and rain_flow_settings["BinLabels"] is not None
        ):
            BinLabels = rain_flow_settings["BinLabels"]
        else:
            BinLabels = ["BinStart", "BinEnd"]
        cycle_labels = [
            "Halfcycles_per_simulation",
            "Halfcycles_per_yr",
            "Halfcycles_per_yr_with_probability",
        ]
        rainflow_labels = BinLabels + cycle_labels
        columns = load_matrix_columns + rainflow_labels + AddSummaryColumnsArray
        return columns

