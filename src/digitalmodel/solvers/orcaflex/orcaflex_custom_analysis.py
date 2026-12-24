import math
import os
import logging
import pandas as pd
import numpy as np
import scipy.interpolate
from collections import OrderedDict
from concurrent.futures import ProcessPoolExecutor, as_completed
from datetime import datetime
from typing import List, Dict, Any

# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.solvers.orcaflex.orcaflex_api import available as _orcfxapi_available
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

from digitalmodel.solvers.orcaflex.iterate_settings import iterate_settings
from digitalmodel.solvers.orcaflex.run_state import check_simulation, check_statics

from assetutilities.common.utilities import is_file_valid_func
from assetutilities.common.saveData import saveDataYaml
from assetutilities.common.ymlInput import ymlInput

OrcFxAPI = _orcfxapi_lazy_api() if _orcfxapi_available() else None
ORCAFLEX_AVAILABLE = OrcFxAPI is not None

# TODO Refactor
class OrcaFlexCustomAnalysis:
    def _ensure_orcaflex(self) -> None:
        if not ORCAFLEX_AVAILABLE:
            raise RuntimeError("OrcaFlex license not available on this machine")

    def perform_simulations(self):
        self._refuse_cumulative_histograms()
        try:
            file_type = self.cfg["default"]["Analysis"]["Analyze"]["file_type"]
        except (KeyError, TypeError):
            file_type = None
        run_scripts = file_type in ["script", "batch_script"]

        # A run of batch scripts only has no model files to solve.
        if not run_scripts or self._model_files():
            self.process_fea()

        self.save_data()

        if run_scripts:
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
        # Suffix-aware split (#2315): string replacement of the last dotted
        # component also matched dots in directory names and earlier text.
        filename_without_extension, extension = os.path.splitext(filename)
        if extension:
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
        if iterate_settings(self.cfg)["flag"]:
            analysis_type.append("iterate")

    def _refuse_cumulative_histograms(self):
        """#4951: the flag was accepted, but this analysis never computes them."""
        postprocess = (self.cfg.get("default") or {}).get("postprocess") or {}
        if (postprocess.get("cummulative_histograms") or {}).get("flag", False):
            raise NotImplementedError(
                "default.postprocess.cummulative_histograms is not evaluated: this "
                "analysis does not compute cumulative histograms. Set its flag to False"
            )

    # Written by the model check in orcaflex_preprocess; holds results, not files.
    _NOT_FILE_LISTS = ("yml_orcaflex_check",)

    def _model_files(self) -> List[str]:
        """Every configured input file, of every file type, in configured order."""
        input_files = (self.cfg.get("file_management") or {}).get("input_files") or {}
        return [
            name
            for ext, names in input_files.items()
            if ext not in self._NOT_FILE_LISTS
            for name in names or []
        ]

    @staticmethod
    def _refuse_shared_outputs(files, stem_of):
        """Refuse inputs that would overwrite each other's .sim or .dat file."""
        seen = {}
        for name in files:
            stem = stem_of(name)
            if stem in seen:
                raise ValueError(
                    f"{seen[stem]} and {name} would write the same output files "
                    f"({stem}); run them separately"
                )
            seen[stem] = name

    def process_fea(self):
        self._ensure_orcaflex()
        all_files = self._model_files()
        if not all_files:
            raise ValueError(
                "No input files: file_management.input_files lists no model to analyse"
            )

        static_flag = self.cfg["orcaflex"]["analysis"]["static"]
        simulation_flag = self.cfg["orcaflex"]["analysis"]["simulation"]
        iterate = iterate_settings(self.cfg)
        iterate_flag = iterate["flag"]
        iterate_to_target_value_flag = iterate["to_target_value"]
        if iterate_flag and iterate_to_target_value_flag:
            # Before any solve: the driven output must be readable (#1629).
            self._validate_column_cfg(iterate.get("column"))
        save_sim_flag = self.cfg["orcaflex"]["analysis"]["save_sim"]
        save_dat_flag = self.cfg["orcaflex"]["analysis"]["save_dat"]
        
        # Check if parallel processing is enabled
        parallel_config = self.cfg.get("orcaflex", {}).get("parallel", {})
        use_parallel = parallel_config.get("enabled", False)
        num_threads = parallel_config.get("threads", 30)
        
        saves_output = save_sim_flag or save_dat_flag or iterate_flag

        if use_parallel and iterate_flag:
            # #4951: the parallel workers do not iterate, so the setting was lost.
            logging.warning("Iterating: the input files are run one after the other")
            use_parallel = False

        # If parallel processing is enabled and we have multiple files
        if use_parallel and len(all_files) > 1:
            if saves_output:
                # Workers write all files to one folder under the input's name.
                self._refuse_shared_outputs(
                    all_files, lambda name: os.path.splitext(os.path.basename(name))[0]
                )
            logging.info(f"Using parallel processing with {num_threads} threads for {len(all_files)} files")
            self.process_files_parallel(all_files, num_threads)
            return

        if saves_output:
            self._refuse_shared_outputs(
                all_files, lambda name: os.path.splitext(name)[0]
            )

        # Sequential processing, over every file type (#4951: only the first
        # type used to run)
        for filename_with_ext in all_files:
            # #4951: this called a module function that assetutilities does not
            # have (it is a method there), so every sequential run stopped here.
            filename_without_ext = os.path.splitext(filename_with_ext)[0]

            model = OrcFxAPI.Model()
            try:
                logging.info(
                    f"Cleaning input file for potential stale data for {filename_with_ext} .. START"
                )
                model = self.clean_model(model, filename_with_ext, filename_without_ext)
            except Exception as e:
                # #4951: going on would solve with the stale data that the
                # configuration asked to remove.
                raise RuntimeError(
                    f"Cleaning stale data from {filename_with_ext} failed: {e}"
                ) from e

            try:
                logging.info(f"Loading input file ... {filename_with_ext} ... START")
                model.LoadData(filename_with_ext)
                logging.info(f"Loading input file ... {filename_with_ext} COMPLETE")
            except Exception as e:
                logging.info(str(e))
                raise ImportError(f"Load data for {filename_with_ext} ... FAIL") from e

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
                except Exception as e:
                    # #4951: a run without its result file is not done.
                    raise RuntimeError(
                        f"Saving the simulation of {filename_with_ext} failed: {e}"
                    ) from e

            if save_dat_flag:
                try:
                    model.SaveData(filename_without_ext + ".dat")
                    logging.info("Save data file      ... SUCCESS")
                except Exception as e:
                    raise RuntimeError(
                        f"Saving the data file of {filename_with_ext} failed: {e}"
                    ) from e

            if iterate_flag and iterate_to_target_value_flag:
                iterate_cfg = self.cfg["default"]["Analysis"]["Analyze"].copy()
                iterate_cfg.update(
                    {"filename_without_ext": filename_without_ext, "iterate": iterate}
                )
                self.iterate_to_target_value(model, iterate_cfg)

        print(f"Analysis done for {len(all_files)} input files")

    def clean_model(self, model, filename_with_ext, filename_without_ext):
        self._ensure_orcaflex()
        clean_model = model

        UseCalculatedPositions_cfg = (
            self.cfg["orcaflex"]["analysis"].get("UseCalculatedPositions_cfg") or {}
        )
        if UseCalculatedPositions_cfg.get("flag") and UseCalculatedPositions_cfg.get(
            "clean_StaleCalculatedPositions"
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
        iterate = iterate_settings(self.cfg)
        calculated_cfg = iterate["UseCalculatedPositions"]

        if calculated_cfg["SetLinesToUserSpecifiedStartingShape"]:
            model.UseCalculatedPositions(SetLinesToUserSpecifiedStartingShape=True)
        elif calculated_cfg["UseStaticLineEndOrientations"]:
            model.UseCalculatedPositions(UseStaticLineEndOrientations=True)
        else:
            model.UseCalculatedPositions()
        calculated_positions_filename = filename_with_ext
        if not iterate["overwrite_data"]:
            calculated_positions_filename = (
                os.path.splitext(filename_with_ext)[0]
                + "_calculated_all"
                + os.path.splitext(filename_with_ext)[1]
            )
        model.SaveData(calculated_positions_filename)

    def iterate_to_target_value(self, model, iterate_cfg):
        """Adjust the umbilical length until a static result reaches its target.

        Returns a dict with the converged output, the variable value and the
        iteration count. Raises before any solve when the driven column cannot
        be read from a model (#1629), and raises when the target is not reached
        within ``max_iterations``, so a non-converged run is never reported as
        a result.
        """
        # #1629: validate before the seed solve, so no solver time is spent and
        # no .sim file is replaced while the driven output cannot be measured.
        self._validate_column_cfg(
            iterate_cfg.get("iterate", {}).get("column") if iterate_cfg else None
        )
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

        converged = abs(output_current_value - target_value) <= 0.2
        logging.info(
            f"Iterations done: {current_iteration}; output {output_current_value} "
            f"for variable {variable_current_value}; target {target_value}"
        )
        if not converged:
            raise RuntimeError(
                f"Iteration to target value {target_value} did not converge in "
                f"{current_iteration} iterations: last measured output "
                f"{output_current_value} at variable value {variable_current_value}"
            )
        return {
            "converged": True,
            "iterations": current_iteration,
            "output": output_current_value,
            "variable": variable_current_value,
            "target": target_value,
        }

    def get_variable_current_value_for_iteration(
        self, iterations_df, variable_current_value, target_value
    ):

        if len(iterations_df) > 1:
            xp = list(iterations_df.output)
            fp = list(iterations_df.variable)
            if len(set(xp)) < len(xp):
                # Two iterations with the same output give no slope to follow.
                raise RuntimeError(
                    "Iteration to target value stalled: the measured outputs "
                    f"{xp} do not determine the next variable value"
                )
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
            and "Analysis" in self.cfg.get("default", {})
            and "RAOs" in self.cfg["default"]["Analysis"]
            and self.cfg["default"]["Analysis"]["RAOs"].get("flag", False)
        ):
            self.save_RAOs()
    
    def save_RAOs(self):
        raise NotImplementedError(
            "Saving RAOs is not implemented; set default.Analysis.RAOs.flag to False"
        )
    
    _STATIC_RESULT_COMMANDS = ("Static Result", "StaticResult")
    _LINE_END_EXTRAS = {"End A": "oeEndA", "End B": "oeEndB", "Touchdown": "oeTouchdown"}

    def process_summary_by_model_and_cfg(self, model, column_cfg):
        """Read the driven column from a solved model as a finite float (#1629).

        ``column_cfg`` names ``ObjectName`` and ``Variable`` and optionally
        ``ArcLength`` ("End A", "End B", "Touchdown" or a number in model
        length units). The value is the object's ``StaticResult``. Every
        failure to obtain a finite number raises; no value is substituted.
        """
        self._validate_column_cfg(column_cfg)
        object_name = column_cfg["ObjectName"]
        variable = column_cfg["Variable"]
        try:
            model_object = model[object_name]
        except Exception as exc:
            raise KeyError(
                f"Object {object_name!r} for the iterate column is not in the model"
            ) from exc

        object_extra = self._static_object_extra(column_cfg)
        if object_extra is None:
            raw_value = model_object.StaticResult(variable)
        else:
            raw_value = model_object.StaticResult(variable, object_extra)

        try:
            value = float(raw_value)
        except (TypeError, ValueError) as exc:
            raise ValueError(
                f"StaticResult({variable!r}) of {object_name!r} returned "
                f"{raw_value!r}, not a number"
            ) from exc
        if not math.isfinite(value):
            raise ValueError(
                f"StaticResult({variable!r}) of {object_name!r} returned {value}"
            )
        return value

    @classmethod
    def _validate_column_cfg(cls, column_cfg):
        """Refuse a column that cannot be read after a statics solve (#1629)."""
        if not isinstance(column_cfg, dict):
            raise ValueError(
                "iterate.column is missing: the output to drive to the target "
                "cannot be read from the model"
            )
        command = column_cfg.get("Command", "Static Result")
        if command not in cls._STATIC_RESULT_COMMANDS:
            raise NotImplementedError(
                f"iterate.column Command {command!r} cannot be read from the model "
                "after a statics solve; only 'Static Result' is supported"
            )
        missing = [key for key in ("ObjectName", "Variable") if not column_cfg.get(key)]
        if missing:
            raise ValueError(
                f"iterate.column has no {', '.join(missing)}: the output to drive "
                "to the target cannot be read from the model"
            )
        location = column_cfg.get("ArcLength")
        if isinstance(location, str) and location not in cls._LINE_END_EXTRAS:
            raise ValueError(
                f"iterate.column ArcLength {location!r} is not 'End A', 'End B', "
                "'Touchdown' or a number"
            )
        if location is not None and not isinstance(location, str):
            try:
                float(location)
            except (TypeError, ValueError) as exc:
                raise ValueError(
                    f"iterate.column ArcLength {location!r} is not a number"
                ) from exc

    @classmethod
    def _static_object_extra(cls, column_cfg):
        location = column_cfg.get("ArcLength")
        if location is None:
            return None
        if OrcFxAPI is None:
            raise RuntimeError(
                "OrcaFlex license not available on this machine: a line location "
                "for the iterate column cannot be built"
            )
        if isinstance(location, str):
            return getattr(OrcFxAPI, cls._LINE_END_EXTRAS[location])
        return OrcFxAPI.oeArcLength(float(location))
    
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
