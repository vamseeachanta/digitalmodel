import re

import numpy as np

from digitalmodel.common import validate


def _legacy_method_one(api, variable):
    """True when a Method 1 result is a squared unity check (builds before 10.2a)."""
    if variable != "API STD 2RD Method 1":
        return False
    # Orcina release history, 10.2a, Code checks. Earlier builds returned squares.
    from digitalmodel.solvers.orcaflex.orcaflex_api import _dll_version
    version = re.fullmatch(r"(\d+)\.(\d+)[a-z]?", _dll_version(api) or "")
    if not version:
        raise ValueError("OrcaFlex version required for Method 1")
    return tuple(map(int, version.groups())) < (10, 2)


def _unity_checks(squares):
    """Square roots of legacy Method 1 samples, which are finite and >= 0."""
    return np.sqrt(validate.non_negative_values("Method 1 result", squares))


def _range_values(api, variable, graph, statistic):
    values = getattr(graph, statistic)
    if _legacy_method_one(api, variable):
        # A root of a squared mean or deviation is not the unity check's own.
        if statistic not in ("Min", "Max"):
            raise ValueError("Legacy Method 1 supports only extrema")
        return _unity_checks(values)
    return values


def _channel_labels(labels):
    """Fatigue channel labels: non-empty text, each used once.

    A label names the column a channel's cycles are added into, so two
    channels with one label would be summed into one annual total.
    """
    labels = list(labels)
    for label in labels:
        if not isinstance(label, str) or not label.strip():
            raise ValueError(f"time_series Label must be non-empty text, got {label!r}")
        if label == "bins":
            # The histogram tables keep the bin starts in a column named "bins".
            raise ValueError("time_series Label 'bins' is reserved for the bin starts")
    repeated = sorted({label for label in labels if labels.count(label) > 1})
    if repeated:
        raise ValueError(f"time_series Label used by more than one channel: {repeated}")
    return labels


def _time_history_values(api, variable, samples):
    # Each legacy sample is converted before any statistic is taken.
    return _unity_checks(samples) if _legacy_method_one(api, variable) else samples


class OrcaFlexAnalysis():

    def __init__(self, cfg):
        self.cfg = cfg
        self.cfg_array = []
        self.get_model_state_information()
        self.load_matrix = None
        self.data_quality = {}
        self.RAO_df_array = []

    def get_model_state_information(self):
        import pandas as pd
        if self.cfg['default'].__contains__('model_state_information'):
            if self.cfg['default']['model_state_information']['flag']:
                if self.cfg['default']['model_state_information'].__contains__('from_csv'):
                    file_name = self.cfg['default']['model_state_information']['from_csv']['io']
                    attribute = self.cfg['default']['model_state_information']['from_csv']['label']
                    setattr(self, attribute, pd.read_csv(file_name))

    def get_files(self):
        input_files_without_extension = []
        input_files_with_extension = []
        analysis_type = []
        self.get_simulation_filenames()
        if self.cfg['default']['Analysis']['Analyze']:
            for fileIndex in range(0, len(self.simulation_filenames)):
                self.get_files_for_analysis(analysis_type, fileIndex, input_files_with_extension,
                                            input_files_without_extension)
        elif (self.cfg['default']['Analysis']['Summary'] or self.cfg['default']['Analysis']['RangeGraph'] or
              self.cfg['default']['Analysis']['time_series']):
            for fileIndex in range(0, len(self.simulation_filenames)):
                self.get_files_for_postprocess(analysis_type, fileIndex, input_files_with_extension,
                                               input_files_without_extension)

        self.assign_and_summarize_files(analysis_type, input_files_with_extension, input_files_without_extension)

    def perform_analysis(self):
        if self.cfg['default']['Analysis']['Analyze']['file_type'] == 'yaml':
            print("Processing orcaflex yaml files")
            self.process_fea()
            self.post_process_files()
            self.save_data()
        if self.cfg['default']['Analysis']['Analyze']['file_type'] in ['script']:
            print("Processing orcaflex script files for orcaflex input files")
            self.process_scripts()
        if self.cfg['default']['Analysis']['Analyze']['file_type'] in ['batch_script']:
            print("Processing orcaflex batch script files to run analysis")
            self.process_scripts()

    def assign_and_summarize_files(self, analysis_type, input_files_with_extension, input_files_without_extension):
        number_of_files_not_found = len(self.simulation_filenames) - len(input_files_with_extension)
        if number_of_files_not_found == 0:
            print('Successfully found all input files')
        else:
            print('Number of input files missing: '.format(number_of_files_not_found))
        self.cfg['Analysis']['input_files'] = {}
        self.cfg['Analysis']['input_files']['no_ext'] = input_files_without_extension
        self.cfg['Analysis']['input_files']['with_ext'] = input_files_with_extension
        self.cfg['Analysis']['input_files']['analysis_type'] = analysis_type

    def process_fea(self):
        import logging

        import OrcFxAPI
        if self.cfg['default']['Analysis']['Analyze']['flag']:
            for fileIndex in range(0, len(self.cfg['Analysis']['input_files']['with_ext'])):
                filename_with_ext = self.cfg['Analysis']['input_files']['with_ext'][fileIndex]
                filename_without_ext = self.cfg['Analysis']['input_files']['no_ext'][fileIndex]
                model = OrcFxAPI.Model()
                model.LoadData(filename_with_ext)
                logging.info("Load input file successful")

                # #3838: an unstable run returns success from the call itself,
                # so the model state is checked before the result is saved.
                from digitalmodel.solvers.orcaflex.run_state import (
                    check_simulation,
                    check_statics,
                )
                if self.cfg['Analysis']['input_files']['analysis_type'][fileIndex] == 'simulation':
                    model.RunSimulation()
                    check_simulation(model, context=filename_with_ext)
                elif self.cfg['Analysis']['input_files']['analysis_type'][fileIndex] == 'statics':
                    model.CalculateStatics()
                    check_statics(model, context=filename_with_ext)
                logging.info("Run simulation successful")

                model.SaveSimulation(filename_without_ext + '.sim')
                logging.info("Save simulation successful")

            print("Analysis done for {0} input files".format(len(self.cfg['Analysis']['input_files']['with_ext'])))
        else:
            print("No FEA performed per user request")

    def post_process_files(self):
        self.postProcess()
        print("Successful post-process {0} sim files".format(len(self.RangeAllFiles)))
        if self.cfg.default['Analysis']['time_series']['flag']:
            self.prepare_histogram_bins_for_output()
        if self.cfg.default['Analysis']['cummulative_histograms']['flag']:
            self.generate_cummulative_histograms()
            self.save_histograms()

        self.process_summary()
        self.process_range_graphs()
        self.save_cfg_files_from_multiple_files()

    def save_data(self):
        # #4951: there is no top-level `common` package; SaveData lives in assetutilities.
        from assetutilities.common.data import SaveData
        save_data = SaveData()
        save_data.saveDataYaml(self.cfg, self.cfg['Analysis']['result_folder'] + self.cfg['Analysis']['file_name'],
                               False)

        if self.cfg.default['Analysis']['cummulative_histograms']['flag']:
            histogram_data_array = [item['data'] for item in self.detailed_histograms_array]
            label_array = [item['label'] for item in self.detailed_histograms_array]
            customdata = {
                "FileName": self.cfg['Analysis']['result_folder'] + self.cfg['Analysis']['file_name'] + '_histograms.xlsx',
                "SheetNames": label_array,
                "thin_border": True
            }
            if len(histogram_data_array) > 0:
                save_data.DataFrameArray_To_xlsx_openpyxl(histogram_data_array, customdata)

        if self.cfg.default['Analysis'].__contains__('RAOs') and self.cfg.default['Analysis']['RAOs']['flag']:
            self.save_RAOs()


    def post_process_RAOs(self, model, FileObjectName):
        cfg_raos = self.cfg['RAOs'].copy()
        for rao_set in cfg_raos['sets']:

            cfg_time_series_reference = self.get_cfg_time_series_reference(cfg_raos, rao_set)
            reference_time_series = self.get_time_series_from_orcaflex_run(model, cfg_time_series_reference)

            output_time_series_array = self.get_time_series_output(cfg_raos, rao_set, model)

            self.get_RAOs_from_time_series_data(output_time_series_array, reference_time_series, cfg_raos, rao_set)

    def get_cfg_fft(self, cfg_fft_common, cfg_fft_custom):
        cfg_fft = cfg_fft_common.copy()
        cfg_fft.update(cfg_fft_custom)

        return cfg_fft

    def get_RAOs_from_time_series_data(self, output_time_series_array, reference_time_series, cfg_raos, rao_set):
        import pandas as pd

        RAO_df_Labels = ['frequency'] + rao_set['time_series']['Output']['Variable_Label']
        RAO_df_columns = self.get_detailed_RAO_df_columns(RAO_df_Labels)
        RAO_ArcLength_df = pd.DataFrame(columns=RAO_df_columns)

        for ArcLength_index in range(0, len(output_time_series_array)):
            ArcLength_Label = rao_set['time_series']['Output']['Label'][ArcLength_index]
            RAO_df_array_Labels = [item['Label'] for item in self.RAO_df_array]
            if ArcLength_Label not in RAO_df_array_Labels:
                self.RAO_df_array.append({'Label' : ArcLength_Label,'RAO_df': RAO_ArcLength_df.copy()})

        cfg_fft_common = cfg_raos['fft'].copy()
        cfg_fft_custom = rao_set['fft'].copy()
        cfg_fft = self.get_cfg_fft(cfg_fft_common, cfg_fft_custom)

        for ArcLength_index in range(0, len(output_time_series_array)):
            ArcLength_Label = rao_set['time_series']['Output']['Label'][ArcLength_index]
            RAO_df_array_Labels = [item['Label'] for item in self.RAO_df_array]
            RAO_df_array_index = RAO_df_array_Labels.index(ArcLength_Label)
            df = self.RAO_df_array[RAO_df_array_index]['RAO_df'].copy()
            Variable_RAO_df = pd.DataFrame(columns=RAO_df_columns)
            for Variable_index in range(0, len(output_time_series_array[ArcLength_index])):
                time_series = output_time_series_array[ArcLength_index][Variable_index]
                RAO_raw, RAO_filtered = self.get_RAO(time_series, reference_time_series, cfg_fft)
                if Variable_index == 0:
                    Variable_RAO_df['frequency'] = RAO_filtered['frequency']
                    Variable_RAO_df = self.assign_file_info_to_Variable_df(Variable_RAO_df, self.fileIndex)
                RAO_df_column_label = rao_set['time_series']['Output']['Variable_Label'][Variable_index]
                Variable_RAO_df[RAO_df_column_label] = RAO_filtered['complex']

            df = pd.concat([df, Variable_RAO_df])
            self.RAO_df_array[RAO_df_array_index]['RAO_df'] = df.copy()

    def assign_file_info_to_Variable_df(self, Variable_RAO_df, fileIndex):
        df_temp = self.load_matrix.iloc[fileIndex].copy()
        keys = list(df_temp.keys())
        for key in keys:
            Variable_RAO_df[key] = df_temp[key]

        return Variable_RAO_df

    def get_RAO(self, signal, excitation, cfg_fft):
        # #4951: there is no top-level `common` package.
        from digitalmodel.signal_processing.time_series.time_series_components import (
            TimeSeriesComponents,
        )
        ts_comp = TimeSeriesComponents({'default': {'analysis': {'fft': cfg_fft}}})
        RAO_raw, RAO_filtered = ts_comp.get_RAO(signal=signal, excitation=excitation, cfg_rao=cfg_fft)

        return RAO_raw, RAO_filtered

    def get_time_series_output(self, cfg_raos, rao_set, model):
        cfg_common = cfg_raos['time_series'].copy()
        cfg_group = rao_set['time_series'].copy()
        cfg_time_series_array = self.get_cfg_time_series_custom(cfg_group, cfg_common)
        output_time_series_array = []
        for ArcLength_index in range(0, len(cfg_time_series_array)):
            output_ArcLength_time_series_array = []
            for Variable_index in range(0, len(cfg_time_series_array[ArcLength_index])):
                cfg_Variable = cfg_time_series_array[ArcLength_index][Variable_index]
                Variable_time_series = self.get_time_series_from_orcaflex_run(model, cfg_Variable)
                output_ArcLength_time_series_array.append(Variable_time_series)
            output_time_series_array.append(output_ArcLength_time_series_array)

        return output_time_series_array

    def get_cfg_time_series_reference(self, cfg_raos, rao_set):
        cfg_common = cfg_raos['time_series'].copy()
        cfg_group = rao_set['time_series'].copy()
        reference_cfg = cfg_common.copy()
        reference_cfg.update(cfg_group['Reference'])
        return reference_cfg

    def get_cfg_time_series_custom(self, cfg_group, cfg_common):
        cfg_time_series_array = []
        cfg_time_series = cfg_common.copy()
        cfg_time_series.update(cfg_group['Output'])
        for ArcLength_index in range(0, len(cfg_group['Output']['ArcLength'])):
            cfg_time_series_variable_array = []
            ArcLength = cfg_group['Output']['ArcLength'][ArcLength_index]
            cfg_time_series.update({'ArcLength': ArcLength})
            ObjectName = cfg_group['Output'].get('ObjectName', None)
            if ObjectName is not None:
                cfg_time_series.update({'ObjectName': ObjectName})

            for Variable_index in range(0, len(cfg_group['Output']['Variable'])):
                Variable = cfg_group['Output']['Variable'][Variable_index]
                cfg_time_series.update({'Variable': Variable})
                cfg_time_series_variable_array.append(cfg_time_series.copy())

            cfg_time_series_array.append(cfg_time_series_variable_array.copy())

        return cfg_time_series_array

    def process_range_graphs(self):
        from assetutilities.common.visualizations import Visualization
        if self.cfg['default']['Analysis']['RangeGraph']['flag']:
            vizualization = Visualization()
            # vizualization.orcaflex_range_plot(RangeAllFiles, self.cfg)
        else:
            print("No postprocessing plots per user request")

    def process_summary(self):
        import pandas as pd
        if self.cfg['default']['Analysis']['Summary']:
            SummaryFileNameArray = []
            for SummaryIndex in range(0, len(self.cfg['Summary'])):
                summary_group_cfg = self.cfg['Summary'][SummaryIndex]
                SummaryFileName = summary_group_cfg['SummaryFileName']
                summary_value_columns = self.get_summary_value_columns(summary_group_cfg)
                summary_column_count = len(summary_value_columns)
                SummaryFileNameArray.append(SummaryFileName)
                SummaryDF = self.SummaryDFAllFiles[SummaryIndex]
                summaryDF_temp = SummaryDF.iloc[:,
                                                (len(SummaryDF.columns) - summary_column_count):len(SummaryDF.columns)]

                loadng_condition_array = []
                if self.load_matrix is not None:
                    loadng_condition_array = [None] * len(self.load_matrix.columns)
                if self.cfg['default']['Analysis']['Summary']['AddMeanToSummary'] and len(summaryDF_temp) > 0:
                    result_array = ['Mean', 'Mean'] + summaryDF_temp.mean(axis=0).tolist()
                    SummaryDF.loc[len(SummaryDF)] = loadng_condition_array + result_array
                if self.cfg['default']['Analysis']['Summary']['AddMinimumToSummary'] and len(summaryDF_temp) > 0:
                    result_array = ['Minimum', 'Minimum'] + summaryDF_temp.min(axis=0).tolist()
                    SummaryDF.loc[len(SummaryDF)] = loadng_condition_array + result_array
                if self.cfg['default']['Analysis']['Summary']['AddMaximumToSummary'] and len(summaryDF_temp) > 0:
                    result_array = ['Maximum', 'Maximum'] + summaryDF_temp.max(axis=0).tolist()
                    SummaryDF.loc[len(SummaryDF)] = loadng_condition_array + result_array

                try:
                    decimalArray = pd.Series([0, 0, 0, 2, 0], index=SummaryDF.columns.values)
                    SummaryDF = SummaryDF.round(decimalArray)
                except Exception as e:
                    SummaryDF = SummaryDF.round(2)

            self.saveSummaryToExcel(SummaryFileNameArray)

            print("Processed {0} summary files".format(len(self.cfg['Summary'])))
        else:
            print("No analysis summary per user request")

    def saveSummaryToExcel(self, SummaryFileNameArray):
        if len(self.SummaryDFAllFiles) > 0:
            from assetutilities.common.data import SaveData
            save_data = SaveData()
            customdata = {
                "FileName": self.cfg['Analysis']['result_folder'] + self.cfg['Analysis']['file_name'] + '.xlsx',
                "SheetNames": SummaryFileNameArray,
                "thin_border": True
            }
            save_data.DataFrameArray_To_xlsx_openpyxl(self.SummaryDFAllFiles, customdata)

    def postProcess(self):
        import pandas as pd

        # Intialize output arrays
        RangeAllFiles = []
        histogram_all_files = []
        SummaryDFAllFiles = [pd.DataFrame() for item in self.cfg['Summary']]

        # Load Simulation file(s)
        for fileIndex in range(0, len(self.simulation_filenames)):
            file_name = self.simulation_filenames[fileIndex]
            model = self.get_model_from_filename(file_name=file_name)
            FileDescription = self.simulation_Labels[fileIndex]
            FileObjectName = self.simulation_ObjectNames[fileIndex]
            if model is None:
                raise RuntimeError(f"Cannot post-process incomplete campaign: {file_name}")
            self.fileIndex = fileIndex
            ranges = self.postProcessRange(model, self.cfg, FileObjectName) if self.cfg.get("RangeGraph") else []
            RangeAllFiles.append(ranges)
            if self.cfg['default']['Analysis']['time_series']['flag']:
                histogram_all_files.append(self.post_process_histograms(model, FileObjectName))

            for index, summary in enumerate(SummaryDFAllFiles):
                SummaryDFAllFiles[index] = self.postProcessSummary(
                    model, summary, index, FileDescription, FileObjectName,
                    self.get_SimulationFileName(file_name), fileIndex)

            if self.cfg['default']['Analysis'].get('RAOs', {}).get('flag'):
                self.post_process_RAOs(model, FileObjectName)

        self.HistogramAllFiles = histogram_all_files
        self.RangeAllFiles = RangeAllFiles
        self.SummaryDFAllFiles = SummaryDFAllFiles

    def get_model_from_filename(self, file_name):
        import logging
        import os

        import pandas as pd

        from digitalmodel.solvers.orcaflex import run_state
        SimulationFileName = self.get_SimulationFileName(file_name)
        model = None
        if os.path.isfile(SimulationFileName):
            try:
                model = self.loadSimulation(SimulationFileName)
            except Exception as e:
                logging.info(f"Load simulation {SimulationFileName} ... FAIL: {e}")
                return None

            # #3838: the state gate runs FIRST and outside the bookkeeping
            # try/except. It used to sit after a `from common.data import ...`
            # whose failure was swallowed by a bare `except Exception: pass`,
            # which returned the loaded model ungated. It also compared
            # `str(model.state)` against member NAMES -- and ModelState is an
            # IntEnum, so str() is the integer value and the comparison never
            # matched. Both faults let a SimulationStoppedUnstable run through.
            RunStatus = run_state.state_name(model)
            if RunStatus is not None and RunStatus not in [
                'Reset', 'InStaticState', 'SimulationStopped'
            ]:
                logging.info(
                    f"Simulation {SimulationFileName} is in state {RunStatus} "
                    "and is not usable for post-processing"
                )
                return None
            # SimulationStopped also covers a paused run; its results stop
            # short of the stated duration (Orcina Model.simulationComplete).
            if RunStatus == 'SimulationStopped' and not getattr(model, 'simulationComplete', True):
                logging.info(f"Simulation {SimulationFileName} is paused, not complete")
                return None

            try:
                from assetutilities.common.data import PandasChainedAssignent
                with PandasChainedAssignent():
                    self.load_matrix.loc[(self.load_matrix['fe_filename'] == file_name), 'RunStatus'] = RunStatus
            except Exception as e:
                logging.info(f"Recording run status for {file_name} ... FAIL: {e}")

        return model

    def get_SimulationFileName(self, file_name):
        get_filename_without_extension = self.get_filename_without_extension(file_name)
        SimulationFileName = get_filename_without_extension + '.sim'
        return SimulationFileName

    def loadSimulation(self, FileName):
        import OrcFxAPI
        model = OrcFxAPI.Model(FileName)
        return model

    def postProcessRange(self, model, cfg, FileObjectName):
        import OrcFxAPI
        import pandas as pd

        # Range Graphs for a simulation
        RangeFile = []

        for RangeGraphIndex in range(0, len(cfg['RangeGraph'])):
            RangeDF = pd.DataFrame()
            # Read Object
            OrcFXAPIObject = model[cfg['RangeGraph'][RangeGraphIndex].get('ObjectName', FileObjectName)]

            SimulationPeriod = cfg['RangeGraph'][RangeGraphIndex]['SimulationPeriod']
            TimePeriod = self.get_TimePeriodObject(SimulationPeriod)
            VariableName = cfg['RangeGraph'][RangeGraphIndex]['Variable']

            try:
                if len(cfg['RangeGraph'][RangeGraphIndex]['ArcLength']) > 1:
                    StartArcLength = cfg['RangeGraph'][RangeGraphIndex]['ArcLength'][0]
                    EndArcLength = cfg['RangeGraph'][RangeGraphIndex]['ArcLength'][1]
                    output = OrcFXAPIObject.RangeGraph(VariableName,
                                                       TimePeriod,
                                                       arclengthRange=OrcFxAPI.arSpecifiedArclengths(
                                                           StartArcLength, EndArcLength))
                else:
                    StartArcLength = cfg['RangeGraph'][RangeGraphIndex]['ArcLength'][0]
                    output = OrcFXAPIObject.RangeGraph(VariableName,
                                                       TimePeriod,
                                                       arclengthRange=OrcFxAPI.arSpecifiedArclengths(StartArcLength))
                    # arclengthRange = OrcFxAPI.arSpecifiedArclengths(0, 100)
            except:
                arclengthRange = None
                output = OrcFXAPIObject.RangeGraph(VariableName, TimePeriod, arclengthRange=arclengthRange)
            # Assign Arc Length
            AdditionalDataName = 'X'
            RangeDF[AdditionalDataName] = output.X

            statistics = cfg['RangeGraph'][RangeGraphIndex]['AdditionalData']
            for index, statistic in enumerate(statistics):
                values = _range_values(OrcFxAPI, VariableName, output, statistic)
                if index == 0:
                    RangeDF[VariableName] = values
                RangeDF[f"{VariableName} {statistic}"] = values
            RangeFile.append(RangeDF)

        if self.cfg['default']['Analysis']['RangeGraph']['flag'] and self.cfg['default']['Analysis']['RangeGraph'][
                'add_effective_tension_to_cfg']:
            self.add_result_to_cfg(RangeDF, VariableName)

        return RangeFile

    def post_process_histograms(self, model, FileObjectName):
        histogram_array = []
        self.histogram_labels = _channel_labels(item['Label'] for item in self.cfg['time_series'])

        for time_series_index in range(0, len(self.cfg['time_series'])):
            cfg_temp = self.cfg['time_series'][time_series_index]
            histogram_object = self.get_histogram_object_from_orcaflex_run(FileObjectName, cfg_temp, model)
            histogram_array.append(histogram_object)

        return histogram_array

    def get_histogram_object_from_orcaflex_run(self, FileObjectName, cfg_histogram, model):
        import numpy as np
        import OrcFxAPI

        # Read Object
        OrcFXAPIObject = model[FileObjectName]
        SimulationPeriod = cfg_histogram['SimulationPeriod']
        TimePeriod = self.get_TimePeriodObject(SimulationPeriod)
        VariableName = cfg_histogram['Variable']
        ArcLength = cfg_histogram['ArcLength'][0]
        RadialPos_text = cfg_histogram['RadialPos']
        if RadialPos_text == 'Outer':
            RadialPos = 1
        elif RadialPos_text == 'Inner':
            RadialPos = 0
        Theta = cfg_histogram['Theta']
        objectExtra = OrcFxAPI.oeLine(ArcLength=ArcLength, RadialPos=RadialPos, Theta=Theta)
        rain_flow_half_cycles = OrcFXAPIObject.RainflowHalfCycles(VariableName, TimePeriod, objectExtra=objectExtra)
        from digitalmodel.solvers.orcaflex.rainflow_bins import rainflow_histogram, rainflow_settings

        return rainflow_histogram(rain_flow_half_cycles, rainflow_settings(self.cfg))

    def get_time_series_from_orcaflex_run(self, model, cfg_time_series):
        import numpy as np
        import OrcFxAPI

        time_series = None
        ObjectName = cfg_time_series['ObjectName']
        OrcFXAPIObject = model[ObjectName]
        SimulationPeriod = cfg_time_series['SimulationPeriod']
        TimePeriod = self.get_TimePeriodObject(SimulationPeriod)
        VariableName = cfg_time_series['Variable']
        if cfg_time_series.__contains__('ArcLength'):
            ArcLength = cfg_time_series['ArcLength'][0]
            RadialPos_text = cfg_time_series['RadialPos']
            if RadialPos_text == 'Outer':
                RadialPos = 1
            elif RadialPos_text == 'Inner':
                RadialPos = 0
            Theta = cfg_time_series['Theta']
            objectExtra = OrcFxAPI.oeLine(ArcLength=ArcLength, RadialPos=RadialPos, Theta=Theta)
        else:
            Location = cfg_time_series['Location']
            objectExtra = OrcFxAPI.oeEnvironment(Location[0], Location[1], Location[2])

        time_series = OrcFXAPIObject.TimeHistory(VariableName, TimePeriod, objectExtra=objectExtra)
        return time_series

    def add_result_to_cfg(self, RangeDF, VariableName):
        import copy
        self.cfg['Analysis']['X'] = RangeDF['X'].tolist()
        self.cfg['Analysis'][VariableName] = RangeDF[VariableName].tolist()
        self.cfg_array.append(copy.deepcopy(self.cfg))

    def postProcessSummary(self, model, SummaryDF, SummaryIndex, FileDescription, FileObjectName, FileName, fileIndex):
        import numpy as np
        import OrcFxAPI
        import pandas as pd
        summary_group_cfg = self.cfg['Summary'][SummaryIndex]
        if SummaryDF.empty:
            columns = self.get_summary_df_columns(summary_group_cfg)
            pd.options.mode.chained_assignment = None
            SummaryDF = pd.DataFrame(columns=columns)
            pd.reset_option('mode.chained_assignment')

        summary_from_sim_file = []
        summary_from_sim_file.append(FileName)
        summary_from_sim_file.append(FileDescription)
        for SummaryColumnIndex in range(0, len(self.cfg['Summary'][SummaryIndex]['Columns'])):
            summary_group_item_cfg = summary_group_cfg['Columns'][SummaryColumnIndex]
            OrcFXAPIObject = model[summary_group_item_cfg.get('ObjectName', FileObjectName)]

            SimulationPeriod = summary_group_item_cfg['SimulationPeriod']
            TimePeriod = self.get_TimePeriodObject(SimulationPeriod)

            ArcLengthArray = summary_group_item_cfg['ArcLength']
            arclengthRange = self.get_ArcLengthObject(ArcLengthArray)

            VariableName = summary_group_item_cfg['Variable']

            if summary_group_item_cfg['Command'] == 'Range Graph':
                output = self.get_RangeGraph(OrcFXAPIObject, TimePeriod, VariableName, arclengthRange)

            elif summary_group_item_cfg['Command'] == 'TimeHistory':
                try:
                    output = OrcFXAPIObject.TimeHistory(VariableName, TimePeriod, arclengthRange)
                except:
                    arclengthRange = None
                    output = OrcFXAPIObject.TimeHistory(VariableName, TimePeriod)

            for AdditionalDataName in summary_group_item_cfg['AdditionalData']:
                if AdditionalDataName not in ('Max', 'Min', 'Mean', 'StdDev'):
                    raise ValueError(f"Unsupported statistic {AdditionalDataName!r}")
                if summary_group_item_cfg['Command'] == 'Range Graph':
                    values = _range_values(OrcFxAPI, VariableName, output, AdditionalDataName)
                    # For a spread across stations report the greatest deviation.
                    reduction = {'Max': np.max, 'Min': np.min, 'Mean': np.mean, 'StdDev': np.max}
                else:
                    values = _time_history_values(OrcFxAPI, VariableName, output)
                    reduction = {'Max': np.max, 'Min': np.min, 'Mean': np.mean, 'StdDev': np.std}
                # A NaN or missing station would be skipped by the campaign
                # maximum later, so an incomplete result is refused here.
                values = validate.finite_values(f"{VariableName} {AdditionalDataName}", values)
                if values.size == 0:
                    # An empty curve reduces to NaN, which the campaign maximum skips.
                    raise ValueError(f"{VariableName} {AdditionalDataName} has no values")
                output_value = reduction[AdditionalDataName](values)
                if summary_group_item_cfg.__contains__('transform'):
                    trans_cfg = summary_group_item_cfg['transform']
                    trans_cfg['data'] = output_value
                    transformed_cfg = self.transform_output(trans_cfg)
                    output_value = transformed_cfg['data']

                summary_from_sim_file.append(output_value)

        loading_condition_array = self.get_loading_condition_array(fileIndex)

        if np.nan in summary_from_sim_file:
            print("Summary Incomplete for : '{}' in simulation file: '{}'".format(summary_group_cfg['SummaryFileName'],
                                                                                  FileDescription))
            if (ArcLengthArray is None):
                print(
                    "          Arc length is {}. Define appropriate arc length value or range".format(ArcLengthArray))
            elif (len(ArcLengthArray) == 0):
                print(
                    "          Arc length is {}. Define appropriate arc length value or range".format(ArcLengthArray))
            elif len(ArcLengthArray) == 1:
                print(
                    "          Node may not be in arc length exact position for Arc length {}. Provide a range of approx. element length"
                    .format(ArcLengthArray))
            elif len(ArcLengthArray) == 2:
                print(
                    "          Node may not be in arc length range position for Arc length {}. Check range and fe element length"
                    .format(ArcLengthArray))
            print("          (or) Simulation failed for : {} before postprocess Time {}".format(
                FileDescription, SimulationPeriod))

        pd.options.mode.chained_assignment = None
        SummaryDF.loc[len(SummaryDF)] = loading_condition_array + summary_from_sim_file
        pd.reset_option('mode.chained_assignment')

        return SummaryDF

    def get_RangeGraph(self, OrcFXAPIObject, TimePeriod, VariableName, arclengthRange):
        try:
            output = OrcFXAPIObject.RangeGraph(VariableName, TimePeriod, arclengthRange=arclengthRange)
        except:
            arclengthRange = None
            output = OrcFXAPIObject.RangeGraph(VariableName, TimePeriod, arclengthRange=arclengthRange)
        return output

    def get_TimePeriodObject(self, SimulationPeriod):
        import OrcFxAPI
        if len(SimulationPeriod) == 2:
            TimePeriodObject = OrcFxAPI.SpecifiedPeriod(SimulationPeriod[0], SimulationPeriod[1])
        elif len(SimulationPeriod) == 1:
            TimePeriodObject = OrcFxAPI.SpecifiedPeriod(SimulationPeriod[0])
        else:
            TimePeriodObject = OrcFxAPI.SpecifiedPeriod()
        # Superseded Method
        # TimePeriod = exec("OrcFxAPI.{0}".format(SimulationPeriod))

        return TimePeriodObject

    def get_ArcLengthObject(self, ArcLengthArray):
        import OrcFxAPI
        if len(ArcLengthArray) == 2:
            StartArcLength = ArcLengthArray[0]
            EndArcLength = ArcLengthArray[1]
            arclengthRange = OrcFxAPI.arSpecifiedArclengths(StartArcLength, EndArcLength)
        elif len(ArcLengthArray) == 1:
            StartArcLength = ArcLengthArray[0]
            arclengthRange = OrcFxAPI.arSpecifiedArclengths(StartArcLength, StartArcLength)
        else:
            arclengthRange = None

        return arclengthRange

    def prepare_histogram_bins_for_output(self):
        import numpy as np
        import pandas as pd
        from digitalmodel.solvers.orcaflex.rainflow_bins import rainflow_bin_edges, rainflow_settings
        rain_flow_settings = rainflow_settings(self.cfg)
        bins = list(rainflow_bin_edges(rain_flow_settings))
        no_of_bins = len(bins) - 1
        self.detailed_histograms_array = []
        no_of_files = len(self.simulation_filenames)
        for time_series_index in range(0, len(self.cfg.time_series)):
            time_series_cfg = self.cfg.time_series[time_series_index]
            SummaryDF = None
            AddSummaryColumnsArray = []
            if (len(self.cfg.Summary) > 0) and time_series_cfg.__contains__(
                    'AddSummaryToHistograms') and time_series_cfg['AddSummaryToHistograms']:
                SummaryDF = self.SummaryDFAllFiles[time_series_index]
                Summary_cfg = self.cfg.Summary[time_series_index]
                AddSummaryColumnsArray = [item['Label'] for item in Summary_cfg['Columns']]
            columns = self.get_detailed_histogram_df_columns(rain_flow_settings, AddSummaryColumnsArray)
            detailed_histograms = pd.DataFrame(columns=columns)
            for file_index in range(0, no_of_files):
                histogram = self.HistogramAllFiles[file_index][time_series_index]
                SimulationDuration = self.get_SimulationDuration(file_index)
                seastate_probability = self.get_seastate_probability(file_index)
                if (len(histogram) > 0) and (seastate_probability > 0):
                    loading_condition_array = self.get_loading_condition_array(file_index)
                    AddSummary_array = self.get_AddSummary_array(SummaryDF, file_index, AddSummaryColumnsArray)
                    for bin_index in range(0, no_of_bins):
                        bin_range_array = [bins[bin_index], bins[bin_index + 1]]
                        histogram_cycles = histogram[bin_index]
                        histogram_cycles_per_year = histogram_cycles * (365.25 * 24 * 3600) / SimulationDuration
                        histogram_cycles_per_year_with_probability = histogram_cycles_per_year * seastate_probability
                        histogram_cycle_array = [
                            histogram_cycles, histogram_cycles_per_year, histogram_cycles_per_year_with_probability
                        ]
                        histogram_bin_array = bin_range_array + histogram_cycle_array
                        df_row = loading_condition_array + histogram_bin_array + AddSummary_array
                        detailed_histograms.loc[len(detailed_histograms)] = df_row
            Label = time_series_cfg['Label']

            self.detailed_histograms_array.append({'label': Label, 'data': detailed_histograms})

    def get_loading_condition_array(self, file_index):
        if self.load_matrix is None:
            loading_condition_array = []
        else:
            loading_condition_array = self.load_matrix.iloc[file_index].to_list()
        return loading_condition_array

    def get_seastate_probability(self, file_index):
        seastate_probability = self.simulation_ProbabilityRatio[file_index]
        return validate.in_range("ProbabilityRatio", seastate_probability, 0, 1)

    def get_SimulationDuration(self, file_index):
        SimulationDuration = self.simulation_SimulationDuration[file_index]
        return validate.positive("SimulationDuration", SimulationDuration)

    def get_AddSummary_array(self, SummaryDF, file_index, AddSummaryColumnsArray):
        filename = self.simulation_filenames[file_index]
        simulation_filename = self.get_filename_without_extension(filename) + '.sim'

        AddSummary_array = [None] * len(AddSummaryColumnsArray)
        if (SummaryDF is not None) and (not SummaryDF.empty):
            FileSummary_DF = SummaryDF[SummaryDF['FileName'] == simulation_filename].copy()
            if not FileSummary_DF.empty:
                AddSummary_array = list(FileSummary_DF[AddSummaryColumnsArray].values[0])

        return AddSummary_array

    def get_summary_df_columns(self, summary_group_cfg):
        if self.load_matrix is None:
            load_matrix_columns = []
        else:
            load_matrix_columns = self.load_matrix.columns.to_list()

        columns = ['FileName', 'Description']
        summary_columns = self.get_summary_value_columns(summary_group_cfg)
        df_columns = load_matrix_columns + columns + summary_columns

        return df_columns

    def get_summary_value_columns(self, summary_group_cfg):
        summary_columns = []
        for item in summary_group_cfg['Columns']:
            if type(item['Label']) == list:
                summary_columns = summary_columns + item['Label']
            else:
                summary_columns.append(item['Label'])
        return summary_columns

    def get_detailed_histogram_df_columns(self, rain_flow_settings, AddSummaryColumnsArray):
        if self.load_matrix is None:
            load_matrix_columns = []
        else:
            load_matrix_columns = self.load_matrix.columns.to_list()
        if rain_flow_settings.__contains__('BinLabels') and rain_flow_settings['BinLabels'] is not None:
            BinLabels = rain_flow_settings['BinLabels']
        else:
            BinLabels = ['BinStart', 'BinEnd']
        cycle_labels = ['Halfcycles_per_simulation', 'Halfcycles_per_yr', 'Halfcycles_per_yr_with_probability']
        rainflow_labels = BinLabels + cycle_labels
        columns = load_matrix_columns + rainflow_labels + AddSummaryColumnsArray
        return columns

    def get_detailed_RAO_df_columns(self, RAO_Columns):
        if self.load_matrix is None:
            load_matrix_columns = []
        else:
            load_matrix_columns = self.load_matrix.columns.to_list()
        columns = load_matrix_columns + RAO_Columns
        return columns

    def generate_cummulative_histograms(self):
        import pandas as pd

        self.all_histogram_file_dfs = []
        self.probability_array = []
        self.simulation_duration_array = []
        self.file_label_array = []
        from digitalmodel.solvers.orcaflex.rainflow_bins import rainflow_bin_starts, rainflow_settings

        # Bin starts of the per-run histogram edges: "bins" is a count (#4349).
        bins = rainflow_bin_starts(rainflow_settings(self.cfg))
        cummulative_histogram_df = pd.DataFrame(bins, columns=['bins'])
        _channel_labels(self.histogram_labels)
        for time_series_index in range(0, len(self.HistogramAllFiles[0])):
            label = self.histogram_labels[time_series_index]
            cummulative_histogram_df[label] = pd.Series([0] * len(bins))

        for file_index in range(len(self.HistogramAllFiles)):
            if isinstance(self.cfg['Files'], list):
                # Legacy list entries used percentages rather than ProbabilityRatio.
                entry = self.cfg['Files'][file_index]
                label = self.simulation_Labels[file_index]['Label']
                duration = entry['simulation_duration']
                probability = validate.in_range("probability", entry['probability'], 0, 100) / 100
            else:
                label = self.simulation_Labels[file_index]
                duration = self.get_SimulationDuration(file_index)
                probability = self.get_seastate_probability(file_index)
            self.file_label_array.append(label)
            self.probability_array.append(probability)
            self.simulation_duration_array.append(validate.positive("simulation_duration", duration))
            histogram_file_df = pd.DataFrame(bins, columns=['bins'])
            for time_series_index in range(0, len(self.HistogramAllFiles[0])):
                label = self.histogram_labels[time_series_index]
                histogram_file_df[label] = pd.Series(self.HistogramAllFiles[file_index][time_series_index] *
                                                     (365.25 * 24 * 3600) / self.simulation_duration_array[file_index],
                                                     index=histogram_file_df.index)
                cummulative_histogram_df[label] = cummulative_histogram_df[
                    label] + histogram_file_df[label] * self.probability_array[file_index]
            self.all_histogram_file_dfs.append(histogram_file_df.copy())

        self.file_label_array.append('cummulative_histograms')
        self.all_histogram_file_dfs.append(cummulative_histogram_df.copy())

        self.qa_histograms()
        self.file_label_array.append('histograms_qa')
        self.all_histogram_file_dfs.append(self.sum_df)

    def qa_histograms(self):
        from digitalmodel.infrastructure.utils.ETL_components import ETL_components
        etl_components = ETL_components(cfg=None)
        self.sum_df = etl_components.get_sum_df_from_df_array(self.all_histogram_file_dfs)

    def save_histograms(self):
        from assetutilities.common.data import SaveData
        save_data = SaveData()
        customdata = {
            "FileName": self.cfg['Analysis']['result_folder'] + self.cfg['Analysis']['file_name'] + '_histograms.xlsx',
            "SheetNames": self.file_label_array,
            "thin_border": True
        }
        save_data.DataFrameArray_To_xlsx_openpyxl(self.all_histogram_file_dfs, customdata)

    def LinkedStatistics(self):
        import OrcFxAPI

        # TODO LinkedStatistics using OrcaFlex. Code currently not working.
        VariableName = 'Effective Tension', 'Bend Moment'
        arclengthRange = OrcFxAPI.oeArcLength(25.0)
        SimulationPeriod = cfg["PostProcess"]['Summary'][SummaryIndex]['SimulationPeriod']
        TimePeriod = self.get_TimePeriodObject(SimulationPeriod)
        stats = OrcFXAPIObject.LinkedStatistics(VariableName, TimePeriod, arclengthRange)
        query = stats.Query('Effective Tension', 'Bend Moment')
        print(query.ValueAtMax)
        print(query.ValueAtMin)

    # Alternatively, use Range graphs for required quantities and obtain them using DFs. (easiest to customize)

    def process_scripts(self):
        import OrcFxAPI
        model = OrcFxAPI.Model()
        for file_index in range(0, len(self.cfg['Analysis']['input_files']['with_ext'])):
            file_name = self.cfg['Analysis']['input_files']['with_ext'][file_index]
            model.ProcessBatchScript(file_name)

        print("Ran script files successfully")

    def save_cfg_files_from_multiple_files(self):
        from assetutilities.common.data import SaveData
        save_data = SaveData()

        for file_index in range(0, len(self.cfg_array)):
            save_data.saveDataYaml(
                self.cfg_array[file_index],
                self.cfg['Analysis']['cfg_array_file_names']['with_path']['without_ext'][file_index], False)

    def get_files_for_postprocess(self, analysis_type, fileIndex, input_files_with_extension,
                                  input_files_without_extension):
        import os
        filename = self.simulation_filenames[fileIndex]
        filename_without_extension, extension = os.path.splitext(filename)
        if extension:
            input_files_with_extension.append(filename)
            input_files_without_extension.append(filename_without_extension)
            if self.cfg['default']['Analysis']['Analyze']['flag'] and self.cfg['default']['Analysis']['Analyze'][
                    'simulation']:
                analysis_type.append('simulation')
            elif self.cfg['default']['Analysis']['Analyze']['flag'] and \
                    self.cfg['default']['Analysis']['Analyze']['statics']:
                analysis_type.append('statics')
        elif os.path.isfile(filename_without_extension + '.sim'):
            input_files_without_extension.append(filename_without_extension)
            input_files_with_extension.append(filename_without_extension + '.yml')
            if self.cfg['default']['Analysis']['Analyze']['flag'] and self.cfg['default']['Analysis']['Analyze'][
                    'simulation']:
                analysis_type.append('simulation')
            elif self.cfg['default']['Analysis']['Analyze']['flag'] and \
                    self.cfg['default']['Analysis']['Analyze']['statics']:
                analysis_type.append('statics')
        else:
            print('File not found: {0}'.format(filename))

    def get_files_for_analysis(self, analysis_type, fileIndex, input_files_with_extension,
                               input_files_without_extension):
        import os
        filename = self.simulation_filenames[fileIndex]
        filename_without_extension, extension = os.path.splitext(filename)
        if extension:
            input_files_with_extension.append(filename)
            input_files_without_extension.append(filename_without_extension)
            if self.cfg['default']['Analysis']['Analyze']['flag'] and self.cfg['default']['Analysis']['Analyze'][
                    'simulation']:
                analysis_type.append('simulation')
            elif self.cfg['default']['Analysis']['Analyze']['flag'] and self.cfg['default']['Analysis']['Analyze'][
                    'statics']:
                analysis_type.append('statics')
        elif os.path.isfile(filename_without_extension + '.yml'):
            input_files_without_extension.append(filename_without_extension)
            input_files_with_extension.append(filename_without_extension + '.yml')
            if self.cfg['default']['Analysis']['Analyze']['flag'] and self.cfg['default']['Analysis']['Analyze'][
                    'simulation']:
                analysis_type.append('simulation')
            elif self.cfg['default']['Analysis']['Analyze']['flag'] and \
                    self.cfg['default']['Analysis']['Analyze']['statics']:
                analysis_type.append('statics')
        elif os.path.isfile(filename_without_extension + '.dat'):
            input_files_without_extension.append(filename_without_extension)
            input_files_with_extension.append(filename_without_extension + '.dat')
            if self.cfg['default']['Analysis']['Analyze']['flag'] and self.cfg['default']['Analysis']['Analyze'][
                    'simulation']:
                analysis_type.append('simulation')
            elif self.cfg['default']['Analysis']['Analyze']['flag'] and \
                    self.cfg['default']['Analysis']['Analyze']['statics']:
                analysis_type.append('statics')
        else:
            print('File not found: {0}'.format(filename))

    def get_simulation_filenames(self):
        if self.cfg['Files']['data_source'] == 'yml':
            self.simulation_filenames = [file_group['Name'] for file_group in self.cfg['Files']['data']]
            self.simulation_ObjectNames = [file_group['ObjectName'] for file_group in self.cfg['Files']['data']]
            self.simulation_SimulationDuration = [
                file_group['SimulationDuration'] for file_group in self.cfg['Files']['data']
            ]
            self.simulation_ProbabilityRatio = [
                file_group['ProbabilityRatio'] for file_group in self.cfg['Files']['data']
            ]
            self.simulation_Labels = [file_group['Label'] for file_group in self.cfg['Files']['data']]
        elif self.cfg['Files']['data_source'] == 'csv':
            import pandas as pd
            self.load_matrix = pd.read_csv(self.cfg['Files']['csv_filename'])
            self.load_matrix['RunStatus'] = None
            self.simulation_filenames = self.load_matrix['fe_filename']
            self.simulation_ObjectNames = self.load_matrix['ObjectName']
            self.simulation_SimulationDuration = self.load_matrix['SimulationDuration']
            self.simulation_ProbabilityRatio = self.load_matrix['ProbabilityRatio']

            self.simulation_Labels = self.load_matrix.index.to_list()
            self.simulation_Labels = [('LC_' + str(item)) for item in self.simulation_Labels]
        else:
            self.simulation_filenames = []

    def get_filename_without_extension(self, filename):
        """Strip only the final suffix of the file name (#2315).

        Replacing the text after the last dot also matched dots in directory
        names and repeated suffixes, so distinct inputs could share one
        simulation output path.
        """
        import os

        return os.path.splitext(filename)[0]

    def transform_output(self, cfg):
        from assetutilities.common.data import TransformData
        trans_data = TransformData()
        trans_data.get_transformed_data(cfg)

        return cfg

    def save_RAOs(self):

        df_array = [item['RAO_df'] for item in self.RAO_df_array]
        df_label_array = [item['Label'] for item in self.RAO_df_array]

        from assetutilities.common.data import SaveData
        save_data = SaveData()


        customdata = {
            "FileName": self.cfg['Analysis']['result_folder'] + self.cfg['Analysis']['file_name'] + '_RAOs.xlsx',
            "SheetNames": df_label_array,
            "thin_border": True
        }
        save_data.DataFrameArray_To_xlsx_openpyxl(df_array, customdata)
