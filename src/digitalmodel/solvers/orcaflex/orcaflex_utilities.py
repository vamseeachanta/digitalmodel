# #1631 D5a: this module used to print and carry on, so every downstream
# caller ran as if the API were present. The import stays soft -- an
# import-time raise would be swallowed by solvers/orcaflex/__init__.py into a
# None export -- but callers now refuse at CALL time via
# require_orcaflex_or_raise() below.
# #3838: routed through the facade instead of `import OrcFxAPI`. A module-scope
# import binds the DLL before OrcFxAPIConfig.setLibPath() can select a version,
# and this module is on the import path of the package __init__.
from digitalmodel.solvers.orcaflex.orcaflex_api import available as _orcaflex_available
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _lazy_orcaflex_api

ORCAFLEX_API_AVAILABLE = _orcaflex_available()
OrcFxAPI = _lazy_orcaflex_api() if ORCAFLEX_API_AVAILABLE else None
# Standard library imports
import copy
import glob
from itertools import product
from loguru import logger
import math
import os
from pathlib import Path
import pathlib
import sys
import io
import logging




# Third party imports
import colorama
import pandas as pd
from assetutilities.common.data import SaveData
from assetutilities.common.yml_utilities import ymlInput
from assetutilities.modules.data_exploration.data_exploration import DataExploration
from colorama import Fore, Style

# Reader imports
from digitalmodel.solvers.orcaflex.orcaflex_model_utilities import (
    OrcaflexModelUtilities,
)

from digitalmodel.solvers.orcaflex.core.exceptions import LicenseError
from digitalmodel.common import validate
from digitalmodel.solvers.orcaflex import run_state

save_data = SaveData()
de = DataExploration()
colorama.init(strip=True, convert=False)

if not ORCAFLEX_API_AVAILABLE:
    logger.debug("OrcFxAPI not available")
# Standard library imports
from collections import OrderedDict

# Third party imports
from assetutilities.common.file_management import FileManagement

fm = FileManagement()
omu = OrcaflexModelUtilities()


def mock_mode_requested() -> bool:
    """Whether an unlicensed run was explicitly opted into.

    Mirrors the switches core/model_interface.py already honours, so there is
    one way to ask for unlicensed operation across the package.
    """
    return any(
        os.environ.get(name, "").lower() in ("1", "true", "yes")
        for name in ("ORCAFLEX_FORCE_MOCK", "ORCAFLEX_SKIP_REAL")
    )


class OrcaflexUtilities:
    def __init__(self):
        pass

    def require_orcaflex_or_raise(self, operation: str = "post-process") -> None:
        """Refuse at call time when there is no license and no opt-in.

        #1631 D5a. This is the surface behind lr_client-4e09_ff132001b7ad, the queued
        orcaflex-strength-post run that produced no artifacts and still
        recorded returncode 0. It routes through none of the three modules the
        issue names, so fixing only those would have left it exactly as
        fail-open as before.
        """
        if self.is_orcaflex_available():
            return
        if mock_mode_requested():
            logger.warning(
                f"OrcaFlex unavailable; continuing {operation} because "
                "ORCAFLEX_FORCE_MOCK/ORCAFLEX_SKIP_REAL was set."
            )
            return
        raise LicenseError(
            f"OrcaFlex license not available, so {operation} cannot run and "
            "would otherwise report success having produced nothing. Run on a "
            "licensed OrcaFlex host, or set ORCAFLEX_FORCE_MOCK=1 to proceed "
            "explicitly without one.",
            error_code="NO_LICENSE",
        )

    def is_orcaflex_available(self):
        try:
            model = OrcFxAPI.Model()
            logger.debug("Orcaflex license is available .... PASS")
            print(
                f"{Fore.GREEN}Orcaflex license is available .... PASS{Style.RESET_ALL}"
            )
            return True
        except:
            print(
                f"{Fore.RED}Orcaflex license is NOT available .... FAIL{Style.RESET_ALL}"
            )
            print("Orcaflex license is NOT available .... FAIL")
            return False

    def save_sim_file(self, model, model_file_name):
        sim_filename = os.path.splitext(model_file_name)[0] + ".sim"
        model.SaveSimulation(sim_filename)

    def file_run_and_save(self, model, file_meta_data):
        yml_file = file_meta_data["yml"]
        sim_file = file_meta_data["sim"]
        model = OrcFxAPI.Model()
        model.LoadData(yml_file)

        model.RunSimulation()
        # #3838: RunSimulation returns success for a diverged run; the model
        # state is the only signal, and it is checked before the .sim is saved.
        run_state.check_simulation(model, context=str(yml_file))

        model.SaveSimulation(sim_file)

        status_flag = True
        return status_flag

    def update_model(self, cfg=None):
        if cfg is None or cfg["model_file"] is None:
            raise ValueError("model_file is not provided ... FAIL")

        model_file = OrderedDict(ymlInput(cfg["model_file"]))
        model_file_updated = copy.deepcopy(model_file)
        model_file_updated["Lines"]["Umbilical"]["Length[7]"] = cfg["variable_value"]

        save_data.saveDataYaml(
            model_file_updated,
            os.path.splitext(cfg["model_file"])[0],
            default_flow_style="OrderedDumper",
            sort_keys=False,
        )

    def get_sim_file_finish_status(self, model):
        settime = model.general.StageEndTime[len(model.general.StageEndTime) - 1]
        simtime = model.simulationTimeStatus.CurrentTime
        simfinish = True
        if settime > simtime:
            simfinish = False

        sim_status = {
            "finish_flag": simfinish,
            "run_time": {"set": settime, "last": simtime},
        }
        return sim_status

    def update_input_file(self, update_cfg):
        update_cfg["cfg"]
        sim_file = update_cfg["filename"]

        input_file = input_file_save_as = (
            sim_file[: len(sim_file) - 4] + update_cfg["cfg"]["save_as"]
        )
        if not os.path.isfile(input_file):
            input_file = sim_file[: len(sim_file) - 4] + ".dat"
            if not os.path.isfile(input_file):
                raise FileExistsError

        model = OrcFxAPI.Model(input_file)
        # TODO Check for implicit method or otherwise
        # old_value = model.DynamicSolutionMethod
        # new_value = 'Implicit time domain'
        # if old_value != new_value:
        #     model.DynamicSolutionMethod = new_value
        #     logger.info(
        #         f"      DynamicSolutionMethod... old: {old_value} to new: {new_value}"
        #     )

        general_properties = update_cfg["cfg"]["general"].copy()
        if general_properties["ImplicitUseVariableTimeStep"] == "No":
            old_value = model.general.ImplicitUseVariableTimeStep
            new_value = general_properties["ImplicitUseVariableTimeStep"]
            if old_value != new_value:
                model.general.ImplicitUseVariableTimeStep = new_value
                logger.info(
                    f"      ImplicitUseVariableTimeStep... changed from : '{old_value}' to '{new_value}'"
                )

            old_value = model.general.ImplicitConstantTimeStep
            new_value = general_properties["TimeStep"]
            if old_value != new_value:
                model.general.ImplicitConstantTimeStep = new_value
                logger.info(
                    f"      ImplicitConstantTimeStep... changed from : '{old_value}' to '{new_value}'"
                )

        else:
            old_value = model.general.ImplicitUseVariableTimeStep
            new_value = general_properties["ImplicitUseVariableTimeStep"]
            if old_value != new_value:
                model.general.ImplicitUseVariableTimeStep = new_value
                logger.info(
                    f"      ImplicitUseVariableTimeStep... changed from : '{old_value}' to '{new_value}'"
                )

            old_value = model.general.ImplicitVariableMaxTimeStep
            new_value = general_properties["TimeStep"]
            if old_value != new_value:
                model.general.ImplicitVariableMaxTimeStep = new_value
                logger.info(
                    f"      ImplicitVaribaleMaxTimeStep... changed from : '{old_value}' to '{new_value}'"
                )

        # tmodel.DynamicSolutionMethod = 'Explicit time domain'
        model.SaveData(input_file_save_as)

    def file_management(self, cfg):
        if cfg.file_management["flag"]:
            cfg = self.get_files(cfg)

        return cfg

    def get_files(self, cfg):

        file_management_input_directory = self.get_file_management_input_directory(cfg)

        orcaflex_extensions = ["yml", "yaml", "dat", "sim", "txt"]
        input_files = {}

        file_management_input_directory = self.get_file_management_input_directory(cfg)

        orcaflex_extensions = ["yml", "yaml", "dat", "sim", "txt"]
        input_files = {}

        for file_ext in orcaflex_extensions:
            filename_pattern = cfg["file_management"]["filename"].get("pattern", None)
            if filename_pattern is None:
                glob_search = os.path.join(
                    file_management_input_directory, f"*.{file_ext}"
                )
            else:
                glob_search = os.path.join(
                    file_management_input_directory, f"*{filename_pattern}*.{file_ext}"
                )
            raw_input_files_for_ext = glob.glob(glob_search)
            raw_input_files_for_ext = [
                Path(file).resolve() for file in raw_input_files_for_ext
            ]
            input_files.update({file_ext: raw_input_files_for_ext})
        for file_ext in orcaflex_extensions:
            filename_pattern = cfg["file_management"]["filename"].get("pattern", None)
            if filename_pattern is None:
                glob_search = os.path.join(
                    file_management_input_directory, f"*.{file_ext}"
                )
            else:
                glob_search = os.path.join(
                    file_management_input_directory, f"*{filename_pattern}*.{file_ext}"
                )
            raw_input_files_for_ext = glob.glob(glob_search)
            raw_input_files_for_ext = [
                Path(file).resolve() for file in raw_input_files_for_ext
            ]
            input_files.update({file_ext: raw_input_files_for_ext})

        cfg.file_management.update({"input_files": input_files})
        cfg.file_management.update({"input_files": input_files})

        return cfg

    def sim_file_analysis_and_update(self, cfg):
        # #4951: file lists are keyed by bare extension ("sim"), see
        # get_files_in_directory above; "*.sim" never existed.
        sim_files = cfg.file_management["input_files"]["sim"]
        sim_status_cfg = []
        update_unfinished_cfg = cfg["file_management"]["update_unfinished"].copy()
        for sim_file in sim_files:
            logger.info(f"Simulation file analysis for : {sim_file} .... START")
            model = OrcFxAPI.Model(sim_file)
            sim_status = {"file": sim_file}
            sim_status.update(self.get_sim_file_finish_status(model))

            if not sim_status["finish_flag"] and update_unfinished_cfg["flag"]:
                update_unfinished_cfg.update({"filename": sim_file})
                try:
                    self.update_input_file(update_unfinished_cfg)
                except Exception as e:
                    logger.info(e)
                    logger.info(f"Version incompatibility for file: {sim_file}.")

            sim_status_cfg.append(sim_status)
            logger.info(f"Simulation file analysis for : {sim_file} .... End")

        cfg[cfg["basename"]].update({"sim_status": sim_status_cfg})

        return cfg

    def assign_and_summarize_files(
        self,
        cfg,
        analysis_type,
        input_files_with_extension,
        input_files_without_extension,
    ):
        number_of_files_not_found = len(self.simulation_filenames) - len(
            input_files_with_extension
        )
        if number_of_files_not_found == 0:
            print("Successfully found all input files")
        else:
            print(f"Number of input files missing: {number_of_files_not_found}")
        cfg["Analysis"]["input_files"] = {}
        cfg["Analysis"]["input_files"]["no_ext"] = input_files_without_extension
        cfg["Analysis"]["input_files"]["with_ext"] = input_files_with_extension
        cfg["Analysis"]["input_files"]["analysis_type"] = analysis_type

        return cfg

    def get_simulation_filenames(self, cfg):
        if cfg["Files"]["data_source"] == "yml":
            self.simulation_filenames = [
                file_group["Name"] for file_group in cfg["Files"]["data"]
            ]
            if "ObjectName" in cfg["Files"]["data"][0]:
                self.simulation_ObjectNames = [
                    file_group["ObjectName"] for file_group in cfg["Files"]["data"]
                ]
            if "SimulationDuration" in cfg["Files"]["data"][0]:
                self.simulation_SimulationDuration = [
                    file_group["SimulationDuration"]
                    for file_group in cfg["Files"]["data"]
                ]
            if "ProbabilityRatio" in cfg["Files"]["data"][0]:
                self.simulation_ProbabilityRatio = [
                    file_group["ProbabilityRatio"]
                    for file_group in cfg["Files"]["data"]
                ]
            if "Label" in cfg["Files"]["data"][0]:
                self.simulation_Labels = [
                    file_group["Label"] for file_group in cfg["Files"]["data"]
                ]
        elif cfg["Files"]["data_source"] == "csv":
            # Third party imports
            import pandas as pd

            self.load_matrix = pd.read_csv(cfg["Files"]["csv_filename"])
            self.load_matrix["run_status"] = None
            self.load_matrix["run_status"] = None
            self.simulation_filenames = self.load_matrix["fe_filename"]
            self.simulation_ObjectNames = self.load_matrix["ObjectName"]
            self.simulation_SimulationDuration = self.load_matrix["SimulationDuration"]
            self.simulation_ProbabilityRatio = self.load_matrix["ProbabilityRatio"]

            self.simulation_Labels = self.load_matrix.index.to_list()
            self.simulation_Labels = [
                ("LC_" + str(item)) for item in self.simulation_Labels
            ]
        else:
            self.simulation_filenames = []

        return cfg

    def prepare_operating_window_definition(self, cfg):

        # for include_file in cfg['includedfile']:
        #     yaml_file.update({'includefile': include_file})
        self._write_operating_windows(cfg["inputs"], cfg)

        return cfg

    def prepare_operating_window_for_input_set(self, input_set, cfg):
        self._write_operating_windows([input_set], cfg)

    def _write_operating_windows(self, inputs, cfg):
        """Check all input sets together before writing any operating case.

        Each output_dir is relative to the analysis root. Model references
        are relative to that output directory, but the template loader reads
        template_file paths from the working directory.
        """
        from digitalmodel.common.batch_paths import check_outputs

        root = Path(cfg.get("Analysis", {}).get("analysis_root_folder", "."))
        sources, outputs, jobs = [], [], []
        for entry in inputs:
            folder = root / entry["output_dir"]
            if "BaseFile" in entry:
                sources.append(folder / entry["BaseFile"])
            for key in ("includefile", "IncludeFile"):
                if key in entry:
                    refs = entry[key]
                    for ref in refs if isinstance(refs, list) else [refs]:
                        sources.append(folder / ref)
            for load in entry["loads"].values():
                if isinstance(load, dict) and "template_file" in load:
                    sources.append(load["template_file"])
            for job in self._operating_windows(entry):
                outputs.append(folder / (job[3] + ".yml"))
                jobs.append(job)
        check_outputs(sources, outputs)
        for job in jobs:
            self.get_full_yaml_file_and_save(*job, cfg)

    def _operating_windows(self, input_set):
        """Yield Airy cases for nonnegative Hs, positive Tp and integer headings.

        Wave and current columns are nonempty finite real vectors. Active
        currents and types are paired names. Current factors keep their
        supplied precision in the filename.
        """
        wave = input_set["loads"]["wave"]
        template = omu.get_wave_template(wave.get("template_file"))
        if wave["WaveType"] != "Airy":
            return
        current = input_set["loads"]["current"]
        columns = {
            "hs": validate.non_negative_values("hs", wave.get("hs")),
            "tp": validate.finite_values("tp", wave.get("tp")),
            "WaveDirection": validate.finite_values("WaveDirection", wave.get("WaveDirection")),
        }
        if current:
            for key in ("RefCurrentDirection", "SurfaceCurrentFactor"):
                columns[key] = validate.finite_values(key, current.get(key))
        for key, values in columns.items():
            if values.ndim != 1 or not values.size:
                raise ValueError(f"{key} must be a nonempty vector")
            if key.endswith("Direction") and not all(x.is_integer() for x in values):
                raise ValueError(f"{key} must contain integer degrees")
        for period in columns["tp"]:
            validate.positive("tp", period)

        currents = []
        if current:
            for key in ("ActiveCurrent", "current_type"):
                for name in current[key]:
                    if not isinstance(name, str) or not name.strip() or "/" in name or "\\" in name:
                        raise ValueError(f"{key} must contain nonempty names without separators")
            names = zip(current["ActiveCurrent"], current["current_type"], strict=True)
            factors = zip(current["SurfaceCurrentFactor"], columns["SurfaceCurrentFactor"].tolist())
            for (active, kind), heading, (label, factor) in product(
                names, columns["RefCurrentDirection"], factors
            ):
                data = {
                    "ActiveCurrent": active,
                    "Currents": {active: {
                        "RefCurrentDirection": int(heading),
                        "CurrentFactor[1]": factor,
                    }},
                }
                currents.append((f"-AC{kind}-CD{int(heading):03d}-CF{label}", data))
        else:
            currents.append(("", {}))

        for hs, tp in product(columns["hs"].tolist(), columns["tp"].tolist()):
            params = {"hs": hs, "tp": tp}
            if wave["peakedness"]["by_region"]:
                peakedness = self.get_wave_peak_enhancement_factor_by_region(
                    {**params, "region": wave["peakedness"]["region"]}
                )
            else:
                peakedness = self.get_theoretical_wave_peak_enhancement_factor(params)
            params["peakedness"] = peakedness
            height = self.get_theoretical_hmax(params)
            period = self.get_theoretical_tassociated(params)
            for direction, (suffix, current_data) in product(columns["WaveDirection"], currents):
                data = copy.deepcopy(template)
                data["WaveTrains"][0].update(
                    WaveType="Airy", WaveDirection=int(direction),
                    WaveHeight=height, WavePeriod=period,
                )
                name = f"Hs{hs:.2f}-WD{int(direction):03d}-Tp{tp:04.1f}"
                yield input_set, data, current_data, name + suffix

    def get_full_yaml_file_and_save(
        self, input_set, wave_yaml_file, current_yaml_file, yml_file_name, cfg
    ):
        if "includefile" in input_set:
            full_yml_file = {"includefile": input_set["includefile"]}
        elif "BaseFile" in input_set:
            full_yml_file = {"BaseFile": input_set["BaseFile"]}

        general_yml = self.get_general_yml(input_set, wave_yaml_file)
        full_yml_file.update(general_yml)
        full_yml_file.update({"Environment": wave_yaml_file})
        full_yml_file["Environment"].update(current_yaml_file)

        output_dir = input_set["output_dir"]
        full_output_dir_path = os.path.join(
            cfg["Analysis"]["analysis_root_folder"], output_dir
        )
        if not os.path.isdir(full_output_dir_path):
            os.makedirs(full_output_dir_path)

        save_data.saveDataYaml(
            full_yml_file,
            os.path.join(full_output_dir_path, yml_file_name),
            default_flow_style=False,
            sort_keys=False,
        )

    def get_general_yml(self, input_set, wave_yaml_file):
        tperiod_factor = (
            input_set["general"]["initial_tperiod_factor"]
            + input_set["general"]["analysis_tperiod_factor"]
        )
        WavePeriod = wave_yaml_file["WaveTrains"][0]["WavePeriod"]
        StageDuration2 = round(tperiod_factor * WavePeriod, 0)
        general_yml = {"General": {"StageDuration[2]": StageDuration2}}
        return general_yml

    def get_random_wave_seeds(self):
        seeds = [
            123456,
            234567,
            345678,
            456789,
            567890,
            678901,
            789012,
            890123,
            901234,
            12345,
            19918,
            51352,
            64477,
            42864,
            89141,
            82983,
            34067,
            65909,
            54827,
            48305,
        ]
        return seeds

    def get_wave_peak_enhancement_factor_by_region(self, cfg_peakedness):
        cfg_tempate = {"region": "Gayana", "tp": 10}

        if cfg_peakedness["region"] != "Gayana":
            # The previous fallback returned 0, which is not a JONSWAP peak
            # enhancement factor (gamma >= 1) and fed Tz and Hmax (#4966).
            raise ValueError(
                f"No peak enhancement factor is tabulated for region "
                f"{cfg_peakedness['region']!r}"
            )
        tp = float(cfg_peakedness["tp"])
        if not math.isfinite(tp) or tp <= 0:
            raise ValueError(f"tp must be positive and finite, got {cfg_peakedness['tp']!r}")
        return 2 if tp < 10 else 8

    def get_theoretical_wave_peak_enhancement_factor(self, cfg_peakedness):
        validate.non_negative("hs", cfg_peakedness["hs"])
        if cfg_peakedness["hs"] == 0:
            return 1
        tp_over_sqrt_hs = cfg_peakedness["tp"] / cfg_peakedness["hs"] ** 0.5
        if tp_over_sqrt_hs > 5:
            peakedness = 1
        elif tp_over_sqrt_hs < 3.6:
            peakedness = 5
        else:
            peakedness = math.exp(5.75 - 1.15 * tp_over_sqrt_hs)

        peakedness = round(peakedness, 2)

        return round(peakedness, 2)

    def get_theoretical_tz(self, cfg_tz):
        cfg_tempate = {"tp": 10, "peakedness": 5}
        tz = cfg_tz["tp"] * (
            0.6673
            + 0.05037 * cfg_tz["peakedness"]
            - 0.00623 * cfg_tz["peakedness"] ** 2
            + 0.0003341 * cfg_tz["peakedness"] ** 3
        )

        return round(tz, 2)

    def get_theoretical_hmax(self, cfg_hmax):
        validate.non_negative("hs", cfg_hmax["hs"])
        tz = self.get_theoretical_tz(
            {"tp": cfg_hmax["tp"], "peakedness": cfg_hmax["peakedness"]}
        )
        N = 10800 / tz
        factor = (math.log(N) / 2) ** 0.5
        if factor > 1.86:
            factor = 1.86
        hmax = cfg_hmax["hs"] * factor

        return round(hmax, 2)

    def get_theoretical_tassociated(self, cfg_tassociated):
        cfg_tempate = {"tp": 10, "peakedness": 5}
        tz = self.get_theoretical_tz(
            {"tp": cfg_tassociated["tp"], "peakedness": cfg_tassociated["peakedness"]}
        )
        tassociated = 1.05 * tz

        return round(tassociated, 2)

    def get_load_matrix_with_filenames(self, cfg):
        load_matrix_columns = [
            "fe_filename",
            "fe_filename_stem",
            "run_status",
            "start_time",
            "stop_time",
        ]
        load_matrix_columns = [
            "fe_filename",
            "fe_filename_stem",
            "run_status",
            "start_time",
            "stop_time",
        ]
        load_matrix = pd.DataFrame(columns=load_matrix_columns)

        sim_files = cfg.file_management["input_files"]["sim"]
        sim_filenames = [str(file) for file in sim_files]
        sim_files_stem = [pathlib.Path(file).stem for file in sim_files]
        load_matrix["fe_filename"] = sim_filenames
        load_matrix["fe_filename_stem"] = sim_files_stem
        load_matrix["run_status"] = None

        sim_filenames = [str(file) for file in sim_files]
        sim_files_stem = [pathlib.Path(file).stem for file in sim_files]
        load_matrix["fe_filename"] = sim_filenames
        load_matrix["fe_filename_stem"] = sim_files_stem
        load_matrix["run_status"] = None

        return load_matrix

    def get_model_and_metadata(self, file_name):
        SimulationFileName = self.get_SimulationFileName(file_name)
        model = None
        # #3838: these were assigned only inside the try, so any load failure
        # raised UnboundLocalError while building the return dict below.
        simulation_complete = None
        run_status = None
        start_time = None
        stop_time = None
        current_time = None
        if os.path.isfile(SimulationFileName):
            try:
                model = self.loadSimulation(SimulationFileName)
                simulation_complete = model.simulationComplete
                run_status = run_state.state_name(model)
                start_time = model.simulationStartTime
                stop_time = model.simulationStopTime
                current_time = model.simulationTimeStatus.CurrentTime

            except Exception as e:
                model = None
                logger.info(f"Model: {SimulationFileName} ... Error Loading File")
                logger.info(str(e))

            # #3838: a simulation that stopped unstable loads without error and
            # reports a stop time; only the state distinguishes it from a
            # converged run. Such a model is not returned for post-processing.
            if model is not None and run_status is not None:
                if run_status not in run_state.STATICS_COMPLETE_STATES:
                    logger.info(
                        f"Model: {SimulationFileName} ... state {run_status} is "
                        "not usable for post-processing"
                    )
                    model = None

        model_dict = {
            "model": model,
            "simulation_complete": simulation_complete,
            "run_status": run_status,
            "stop_time": stop_time,
            "start_time": start_time,
            "current_time": current_time,
        }

        return model_dict

    def get_SimulationFileName(self, file_name):
        get_filename_without_extension = self.get_filename_without_extension(file_name)
        SimulationFileName = str(get_filename_without_extension) + ".sim"
        return SimulationFileName

    def get_filename_without_extension(self, filename):
        # filename_components = filename.split('.')
        # filename_without_extension = filename.replace(
        #     '.' + filename_components[-1], "")

        filename_without_extension = Path(os.path.splitext(filename)[0]).resolve()

        return filename_without_extension

    def loadSimulation(self, FileName):
        # Temporarily suppress stdout and stderr to avoid "Error code: 19" messages
        # while still logging to the log file
        old_stdout = sys.stdout
        old_stderr = sys.stderr
        sys.stdout = io.StringIO()
        sys.stderr = io.StringIO()
        
        # Also temporarily filter root logger to suppress "Error code: 19" messages
        root_logger = logging.getLogger()
        old_level = root_logger.level
        
        # Add custom filter to suppress "Error code: 19" messages
        class ErrorCode19Filter(logging.Filter):
            def filter(self, record):
                # Block messages containing "Error code: 19"
                return "Error code: 19" not in record.getMessage()
        
        error_filter = ErrorCode19Filter()
        root_logger.addFilter(error_filter)
        
        try:
            model = OrcFxAPI.Model(FileName)
            # Capture any output that was suppressed
            suppressed_stdout = sys.stdout.getvalue()
            suppressed_stderr = sys.stderr.getvalue()
            if suppressed_stdout and "Error code" in suppressed_stdout:
                # Log to file but not to console
                logger.debug(f"Suppressed stdout for {FileName}: {suppressed_stdout.strip()}")
            if suppressed_stderr and "Error code" in suppressed_stderr:
                # Log to file but not to console  
                logger.debug(f"Suppressed stderr for {FileName}: {suppressed_stderr.strip()}")
        finally:
            # Always restore stdout, stderr and logging
            sys.stdout = old_stdout
            sys.stderr = old_stderr
            root_logger.removeFilter(error_filter)
        
        return model

    def get_seastate_probability(self, file_index):
        # TODO CLean up, unused
        seastate_probability = self.simulation_ProbabilityRatio[file_index]
        return seastate_probability

    def get_SimulationDuration(self, file_index):
        # TODO CLean up, unused
        SimulationDuration = self.simulation_SimulationDuration[file_index]
        return SimulationDuration

    def get_AddSummary_array(self, SummaryDF, file_index, AddSummaryColumnsArray):
        # TODO CLean up, unused
        filename = self.simulation_filenames[file_index]
        simulation_filename = self.get_filename_without_extension(filename) + ".sim"

        AddSummary_array = [None] * len(AddSummaryColumnsArray)
        if (SummaryDF is not None) and (not SummaryDF.empty):
            FileSummary_DF = SummaryDF[
                SummaryDF["FileName"] == simulation_filename
            ].copy()
            if not FileSummary_DF.empty:
                AddSummary_array = list(
                    FileSummary_DF[AddSummaryColumnsArray].values[0]
                )

        return AddSummary_array

    def save_cfg_files_from_multiple_files(self):
        # TODO CLean up, unused
        for file_index in range(0, len(self.cfg_array)):
            save_data.saveDataYaml(
                self.cfg_array[file_index],
                self.cfg["Analysis"]["cfg_array_file_names"]["with_path"][
                    "without_ext"
                ][file_index],
                False,
            )

    def get_files_for_postprocess(
        self,
        analysis_type,
        fileIndex,
        input_files_with_extension,
        input_files_without_extension,
    ):
        # TODO CLean up, unused
        filename = self.simulation_filenames[fileIndex]
        # Suffix-aware split (#2315), as in get_filename_without_extension.
        filename_without_extension, extension = os.path.splitext(filename)
        if extension:
            input_files_with_extension.append(filename)
            input_files_without_extension.append(filename_without_extension)
            if self.cfg["orcaflex"]["analysis"]["simulation"]:
                analysis_type.append("simulation")
            if self.cfg["orcaflex"]["analysis"]["static"]:
                analysis_type.append("statics")
        elif os.path.isfile(filename_without_extension + ".sim"):
            # Postprocessing reads the simulation file that was found, not a
            # model data (.yml) file that may not exist (#2315).
            input_files_without_extension.append(filename_without_extension)
            input_files_with_extension.append(filename_without_extension + ".sim")
            if self.cfg["orcaflex"]["analysis"]["simulation"]:
                analysis_type.append("simulation")
            if self.cfg["orcaflex"]["analysis"]["static"]:
                analysis_type.append("statics")
        else:
            print("File not found: {0}".format(filename))

    def save_RAOs(self):
        # TODO CLean up, unused

        df_array = [item["RAO_df"] for item in self.RAO_df_array]
        df_label_array = [item["Label"] for item in self.RAO_df_array]

        customdata = {
            "FileName": self.cfg["Analysis"]["result_folder"]
            + self.cfg["Analysis"]["file_name"]
            + "_RAOs.xlsx",
            "SheetNames": df_label_array,
            "thin_border": True,
        }
        save_data.DataFrameArray_To_xlsx_openpyxl(df_array, customdata)

    def add_basic_statistics_to_df(self, df):
        cfg_df_basic_statistics = {"add_to_df": True}
        df = de.get_df_with_basic_statistics(cfg_df_basic_statistics, df)

        return df
