import os
import logging
import pandas as pd
import numpy as np
import scipy.interpolate
from collections import OrderedDict
from concurrent.futures import ProcessPoolExecutor, as_completed
from datetime import datetime
from typing import List, Dict, Any

try:
    import OrcFxAPI  # type: ignore
    ORCAFLEX_AVAILABLE = True
except ImportError:
    OrcFxAPI = None  # type: ignore
    ORCAFLEX_AVAILABLE = False

from digitalmodel.solvers.orcaflex.run_state import check_simulation, check_statics

from assetutilities.common.utilities import is_file_valid_func
from assetutilities.common import file_management as fm
from assetutilities.common.saveData import saveDataYaml
from assetutilities.common.ymlInput import ymlInput

# TODO Refactor
class OrcaFlexCustomAnalysis:
    def __init__(self) -> None:
        self.detailed_histograms_array = []  # Initialize for save_data method

    def _ensure_orcaflex(self) -> None:
        if not ORCAFLEX_AVAILABLE:
            raise RuntimeError("OrcaFlex license not available on this machine")

    def perform_simulations(self):
        self.process_fea()

        self.save_data()

        try:
            file_type = self.cfg["default"]["Analysis"]["Analyze"]["file_type"]
        except:
            file_type = None

        if file_type is not None and file_type in ["script", "batch_script"]:
            print("Processing orcaflex script/batch files for orcaflex input files")
            self.process_scripts()

    def get_files_for_analysis(
        self,
        analysis_type,
        fileIndex,
        input_files_with_extension,
        input_files_without_extension,
    ):
        filename = self.simulation_filenames[fileIndex]
        analysis_root_folder = self.cfg["Analysis"]["analysis_root_folder"]
        file_is_valid, filename = is_file_valid_func(filename, analysis_root_folder)
        filename_components = filename.split(".")
        filename_without_extension = filename.replace("." + filename_components[-1], "")
        if len(filename_components) > 1:
            input_files_with_extension.append(filename)
            input_files_without_extension.append(filename_without_extension)
        elif os.path.isfile(filename_without_extension + ".yml"):
            input_files_without_extension.append(filename_without_extension)
            input_files_with_extension.append(
                input_files_without_extension[fileIndex] + ".yml"
            )
        elif os.path.isfile(filename_without_extension + ".dat"):
            input_files_without_extension.append(filename_without_extension)
            input_files_with_extension.append(
                input_files_without_extension[fileIndex] + ".dat"
            )
        else:
            print("File not found: {0}".format(filename))

        if self.cfg["orcaflex"]["analysis"]["simulation"]:
            analysis_type.append("simulation")
        if self.cfg["orcaflex"]["analysis"]["static"]:
            analysis_type.append("statics")
        if self.cfg["orcaflex"]["iterate"]["flag"]:
            analysis_type.append("iterate")

    def process_fea(self):
        self._ensure_orcaflex()
        exts = list(self.cfg["file_management"]["input_files"].keys())
        
        # Debug: Check what we have
        print(f"DEBUG: Available extensions: {exts}")
        if not exts:
            print("ERROR: No input files specified in configuration")
            print(f"Input files config: {self.cfg.get('file_management', {}).get('input_files', {})}")
            return

        static_flag = self.cfg["orcaflex"]["analysis"]["static"]
        simulation_flag = self.cfg["orcaflex"]["analysis"]["simulation"]
        iterate_flag = self.cfg["orcaflex"]["analysis"]["iterate"]["flag"]
        save_sim_flag = self.cfg["orcaflex"]["analysis"]["save_sim"]
        save_dat_flag = self.cfg["orcaflex"]["analysis"]["save_dat"]
        
        # Check if parallel processing is enabled
        parallel_config = self.cfg.get("orcaflex", {}).get("parallel", {})
        use_parallel = parallel_config.get("enabled", False)
        num_threads = parallel_config.get("threads", 30)
        
        # Get all input files
        all_files = []
        for ext in exts:
            files = self.cfg["file_management"]["input_files"][ext]
            all_files.extend(files)
        
        # If parallel processing is enabled and we have multiple files
        if use_parallel and len(all_files) > 1:
            logging.info(f"Using parallel processing with {num_threads} threads for {len(all_files)} files")
            self.process_files_parallel(all_files, num_threads)
            return

        # Original sequential processing
        for fileIndex in range(
            0, len(self.cfg["file_management"]["input_files"][exts[0]])
        ):
            filename_with_ext = self.cfg["file_management"]["input_files"][exts[0]][
                fileIndex
            ]
            filename_without_extension_dict = fm.get_filename_without_extension(
                filename_with_ext
            )
            filename_without_ext = filename_without_extension_dict["with_path"]

            if iterate_flag:
                iterate_to_target_value_flag = self.cfg["orcaflex"]["analysis"][
                    "iterate"
                ]["to_target_value"]

            model = OrcFxAPI.Model()
            try:
                logging.info(
                    f"Cleaning input file for potential stale data for {filename_with_ext} .. START"
                )
                model = self.clean_model(model, filename_with_ext, filename_without_ext)
            except Exception as e:
                logging.info(
                    f"Cleaning input file for potential stale data for {filename_with_ext} .. FAIL"
                )
                logging.info(str(e))

            try:
                logging.info(f"Loading input file ... {filename_with_ext} ... START")
                model.LoadData(filename_with_ext)
                logging.info(f"Loading input file ... {filename_with_ext} COMPLETE")
            except Exception as e:
                simulation_flag = False
                iterate_flag = False
                logging.info(str(e))
                raise ImportError(f"Load data for {filename_with_ext} ... FAIL")

            if static_flag or iterate_flag:
                model, run_success_flag = self.run_static_analysis(
                    filename_with_ext, model
                )
                if run_success_flag:
                    logging.info("Run statics  ....  SUCCESS")
                else:
                    # Stop the workflow so batch callers receive a failure and
                    # no dynamics or final result files use invalid statics.
                    raise RuntimeError(f"Static analysis failed for {filename_with_ext}")

            if simulation_flag:
                model.RunSimulation()
                # #3838: RunSimulation returns success for a diverged run, so
                # the state is checked before the .sim/.dat below are written.
                check_simulation(model, context=filename_with_ext)
                logging.info("Run simulation successful")

            if save_sim_flag:
                try:
                    model.SaveSimulation(filename_without_ext + ".sim")
                    logging.info("Save simulation successful")
                except:
                    print("Save simulation.. FAILED")

            if save_dat_flag:
                try:
                    model.SaveData(filename_without_ext + ".dat")
                    logging.info("Save data file      ... SUCCESS")
                except:
                    logging.info("Save data file      ... FAILED")

            if iterate_flag and iterate_to_target_value_flag:
                iterate_cfg = self.cfg["default"]["Analysis"]["Analyze"].copy()
                iterate_cfg.update({"filename_without_ext": filename_without_ext})
                self.iterate_to_target_value(model, iterate_cfg)

        print(
            f"Analysis done for {len(self.cfg['file_management']['input_files'][exts[0]])} input files"
        )

    def clean_model(self, model, filename_with_ext, filename_without_ext):
        self._ensure_orcaflex()
        clean_model = model

        UseCalculatedPositions_cfg = self.cfg["orcaflex"]["analysis"][
            "UseCalculatedPositions_cfg"
        ].copy()
        if (
            UseCalculatedPositions_cfg["flag"]
            and UseCalculatedPositions_cfg["clean_StaleCalculatedPositions"]
        ):
            file_yml = ymlInput(filename_with_ext)
            clean_file = {"BaseFile": file_yml["BaseFile"]}
            saveDataYaml(clean_file, filename_without_ext)
            clean_model = OrcFxAPI.Model()
            clean_model.LoadData(filename_with_ext)

        return clean_model

    def run_static_analysis(self, filename_with_ext, model):
        """Return the model and success only when both statics solves complete.

        Ordinary failures are recorded with their traceback and returned as
        False for callers using this method directly. The sequential workflow
        raises on that flag. Process-control exceptions propagate unchanged.
        """
        print(f"Static analysis for {filename_with_ext} ... .... ")
        try:
            print("First analysis ......")
            model.CalculateStatics()
            # A statics solve that did not reach a static state is a failed run.
            check_statics(model, context=filename_with_ext)
            print("First analysis ... PASS")
            self.save_model_with_calculated_positions(filename_with_ext, model)
            model = self.analysis_with_calculated_positions(model)
            run_success_flag = True
        except Exception:
            run_success_flag = False
            logging.exception("Static analysis failed for %s", filename_with_ext)

        return model, run_success_flag

    def analysis_with_calculated_positions(self, model):
        """Solve using calculated positions, propagating solve or state errors."""
        model.CalculateStatics()
        check_statics(model, context="analysis with calculated positions")
        return model

    def save_model_with_calculated_positions(self, filename_with_ext, model):
        calculated_cfg = self.cfg["orcaflex"]["iterate"][
            "UseCalculatedPositions"
        ].copy()

        if calculated_cfg["SetLinesToUserSpecifiedStartingShape"]:
            model.UseCalculatedPositions(SetLinesToUserSpecifiedStartingShape=True)
        elif calculated_cfg["UseStaticLineEndOrientations"]:
            model.UseCalculatedPositions(UseStaticLineEndOrientations=True)
        else:
            model.UseCalculatedPositions()
        calculated_positions_filename = filename_with_ext
        if not self.cfg["orcaflex"]["iterate"]["overwrite_data"]:
            calculated_positions_filename = (
                os.path.splitext(filename_with_ext)[0]
                + "_calculated_all"
                + os.path.splitext(filename_with_ext)[1]
            )
        model.SaveData(calculated_positions_filename)

    def iterate_to_target_value(self, model, iterate_cfg):
        # #1629: refuse before the seed solve, so no solver time is spent and no
        # .sim file is replaced while the driven output cannot be measured.
        self._require_summary_extraction()
        iterations_df = pd.DataFrame(columns=["variable", "output"])
        model.CalculateStatics()
        # #3838: an iteration seeded from a non-converged statics solve chases a
        # meaningless output value, so the state is checked at each solve.
        check_statics(model, context="iterate_to_target_value seed")
        model.SaveSimulation(iterate_cfg["filename_without_ext"] + ".sim")

        target_value = iterate_cfg["iterate"]["column"]["target_value"]
        current_iteration = 1
        column_cfg = iterate_cfg["iterate"]["column"].copy()

        update_cfg = {
            "model_file": iterate_cfg["filename_without_ext"]
            + "."
            + iterate_cfg["file_type"]
        }
        model_file = OrderedDict(ymlInput(update_cfg["model_file"]))
        variable_current_value = model_file["Lines"]["Umbilical"]["Length[4]"]
        output_current_value = round(
            self.process_summary_by_model_and_cfg(model, column_cfg), 3
        )
        iterations_df.loc[len(iterations_df)] = [
            variable_current_value,
            output_current_value,
        ]

        while (
            abs(output_current_value - target_value) > 0.2
            and current_iteration < iterate_cfg["iterate"]["column"]["max_iterations"]
        ):

            current_iteration += 1

            variable_current_value = self.get_variable_current_value_for_iteration(
                iterations_df, variable_current_value, target_value
            )

            update_cfg.update({"variable_value": variable_current_value})

            model["Umbilical"].Length[3] = variable_current_value
            # ou.update_model(update_cfg)

            model.SaveData(update_cfg["model_file"])
            model.CalculateStatics()
            check_statics(
                model, context=f"iterate_to_target_value iteration {current_iteration}"
            )
            model.SaveSimulation(iterate_cfg["filename_without_ext"] + ".sim")
            output_current_value = round(
                self.process_summary_by_model_and_cfg(model, column_cfg), 3
            )

            iterations_df.loc[len(iterations_df)] = [
                variable_current_value,
                output_current_value,
            ]
            iterations_df.sort_values(by=["output"], inplace=True)

        print(f"Iterations done in {current_iteration} times")
        print(f"Current target value is: {output_current_value}")
        print(f"Variable current value is: {variable_current_value}")

    def get_variable_current_value_for_iteration(
        self, iterations_df, variable_current_value, target_value
    ):

        if len(iterations_df) > 1:
            xp = list(iterations_df.output)
            fp = list(iterations_df.variable)
            f = scipy.interpolate.interp1d(xp, fp, fill_value="extrapolate")
            variable_current_value = np.round(f(target_value), decimals=3)

        else:
            variable_current_value += 0.25

        return variable_current_value

    def save_data(self):
        # Only save if Analysis section exists
        if "Analysis" in self.cfg and "result_folder" in self.cfg["Analysis"]:
            saveDataYaml(
                self.cfg,
                self.cfg["Analysis"]["result_folder"] + self.cfg["Analysis"]["file_name"],
                False,
            )

        if (
            "default" in self.cfg
            and "postprocess" in self.cfg.get("default", {})
            and self.cfg["default"]["postprocess"].get("cummulative_histograms", {}).get("flag", False)
        ):
            histogram_data_array = [
                item["data"] for item in self.detailed_histograms_array
            ]
            label_array = [item["label"] for item in self.detailed_histograms_array]
            customdata = {
                "FileName": self.cfg["Analysis"]["result_folder"]
                + self.cfg["Analysis"]["file_name"]
                + "_histograms.xlsx",
                "SheetNames": label_array,
                "thin_border": True,
            }
            if len(histogram_data_array) > 0:
                # Save histograms to Excel using pandas
                with pd.ExcelWriter(customdata["FileName"]) as writer:
                    for df, sheet_name in zip(histogram_data_array, customdata["SheetNames"]):
                        df.to_excel(writer, sheet_name=sheet_name, index=False)

        if (
            "default" in self.cfg
            and "Analysis" in self.cfg.get("default", {})
            and "RAOs" in self.cfg["default"]["Analysis"]
            and self.cfg["default"]["Analysis"]["RAOs"].get("flag", False)
        ):
            self.save_RAOs()
    
    def save_RAOs(self):
        raise NotImplementedError(
            "Saving RAOs is not implemented; set default.Analysis.RAOs.flag to False"
        )
    
    def process_summary_by_model_and_cfg(self, model, column_cfg):
        self._require_summary_extraction()

    @staticmethod
    def _require_summary_extraction():
        """Refuse: no summary column is read from a model yet (#1629)."""
        raise NotImplementedError(
            "Iterating to a target value is not implemented: the summary output "
            "cannot be read from the model; turn off iterate.to_target_value"
        )
    
    def process_files_parallel(self, file_list: List[str], num_threads: int = 30):
        self._ensure_orcaflex()
        """
        Process multiple OrcaFlex files in parallel.
        Default: 30 threads for optimal performance.
        
        Args:
            file_list: List of file paths to process
            num_threads: Number of parallel threads (default: 30)
        """
        from digitalmodel.solvers.orcaflex.orcaflex_parallel_analysis import OrcaFlexParallelAnalysis
        
        logging.info(f"Starting parallel processing of {len(file_list)} files with {num_threads} threads")
        
        # Create configuration for parallel processing
        parallel_config = {
            'static': self.cfg["orcaflex"]["analysis"]["static"],
            'dynamic': self.cfg["orcaflex"]["analysis"]["simulation"],
            'save_sim': self.cfg["orcaflex"]["analysis"]["save_sim"],
            'save_dat': self.cfg["orcaflex"]["analysis"]["save_dat"],
            'output_dir': self.cfg.get("file_management", {}).get("output_directory", "./results")
        }
        
        # Initialize parallel analyzer
        analyzer = OrcaFlexParallelAnalysis(num_threads=num_threads)
        
        # Process files
        start_time = datetime.now()
        results = analyzer.process_files_parallel(file_list, parallel_config)
        end_time = datetime.now()
        
        # Log summary
        total_duration = (end_time - start_time).total_seconds()
        successful = results.get('successful', 0)
        failed = results.get('failed', 0)
        speedup = results.get('parallel_speedup', 1)
        
        logging.info(f"Parallel processing complete:")
        logging.info(f"  Total files: {len(file_list)}")
        logging.info(f"  Successful: {successful}")
        logging.info(f"  Failed: {failed}")
        logging.info(f"  Total time: {total_duration:.2f}s")
        logging.info(f"  Speedup: {speedup:.2f}x")
        
        # Store results for later use
        self.parallel_results = results
        
        # Handle failed files if any
        if failed > 0:
            logging.warning(f"{failed} files failed processing:")
            for result in results['results']:
                if result['status'] == 'failed':
                    logging.warning(f"  - {result['file_path']}: {result.get('error', 'Unknown error')}")
            raise RuntimeError(
                f"{failed} of {len(file_list)} OrcaFlex files failed; see parallel_results"
            )
        
        print(f"Analysis done for {len(file_list)} input files using {num_threads} parallel threads")

    def process_scripts(self):
        self._ensure_orcaflex()
        model = OrcFxAPI.Model()
        for file_index in range(
            0, len(self.cfg["Analysis"]["input_files"]["with_ext"])
        ):
            file_name = self.cfg["Analysis"]["input_files"]["with_ext"][file_index]
            model.ProcessBatchScript(file_name)

        print("Ran script files successfully")
