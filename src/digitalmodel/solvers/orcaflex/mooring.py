import ast
import math
import os
import pathlib
from concurrent.futures import ThreadPoolExecutor, as_completed
from assetutilities.common.path_resolver import PathResolver

import numpy as np
import pandas as pd

try:
    pass
except Exception:
    print("OrcaFlex license not available. Run on different computer")
from assetutilities.common.data import SaveData
from assetutilities.common.file_management import FileManagement
from assetutilities.common.utilities import is_file_valid_func
from loguru import logger

from digitalmodel.common.validate import finite_values, positive
from digitalmodel.solvers.orcaflex.all_vars import AllVars
from digitalmodel.solvers.orcaflex.mooring_analysis.natural_periods import (
    KN_TO_N,
    TONNE_TO_KG,
    natural_period,
)
from digitalmodel.solvers.orcaflex.orcaflex_objects import OrcaFlexObjects
from digitalmodel.solvers.orcaflex.orcaflex_preprocess import OrcaflexPreProcess
from digitalmodel.solvers.orcaflex.orcaflex_utilities import OrcaflexUtilities
from digitalmodel.solvers.orcaflex.visualization import MooringVisualization

orcaflex_preprocess = OrcaflexPreProcess()
orcaflex_objects = OrcaFlexObjects()
ou = OrcaflexUtilities()
fm = FileManagement()
save_data = SaveData()
all_vars = AllVars()  # noqa


class Mooring:
    def __init__(self):
        pass

    @staticmethod
    def convert_numpy_types(obj):
        """Convert numpy types to native Python types for clean YAML serialization."""
        if isinstance(obj, np.ndarray):
            return obj.tolist()
        elif isinstance(obj, (np.integer, np.floating)):
            return obj.item()
        elif isinstance(obj, (np.int64, np.int32, np.int16, np.int8)):
            return int(obj)
        elif isinstance(obj, (np.float64, np.float32, np.float16)):
            return float(obj)
        elif isinstance(obj, np.bool_):
            return bool(obj)
        else:
            return obj

    def router(self, cfg):
        groups = cfg["orcaflex_analysis"]["mooring"]["groups"]
        for group in groups:
            if cfg["orcaflex"]["analysis"]["mooring"]["calculation"] == "pretension":
                self.pretension_analysis(cfg, group)
            else:
                raise ValueError("Invalid calculation type for mooring analysis")

    def pretension_analysis(self, cfg, group):
        # utilize model to add moorings
        # utilize winch commands to add pretensions

        sim_files = cfg["file_management"]["input_files"]["sim"]
        stems = [pathlib.Path(path).stem.casefold() for path in sim_files]
        if len(set(stems)) != len(stems):
            raise ValueError("mooring output collision: duplicate simulation stems")

        def process_single_file(fileIndex):
            """Process a single file for mooring analysis"""
            file_name = sim_files[fileIndex]
            yml_file = pathlib.Path(file_name).with_suffix(".yml")
            file_meta_data = {"sim": file_name, "yml": yml_file}

            logger.info(f"Mooring analysis started for {file_name}")
            current_iteration = 0
            iteration_flag = True
            # while iteration_flag:
            sim_file = file_name
            var_data_dict = all_vars.get_var_data_by_model(cfg, sim_file)
            force_balance_analysis_dict = self.mooring_pre_tension_analysis(
                cfg, group, file_meta_data, var_data_dict
            )
            fender_force_analysis_dict = self.fender_force_analysis(
                cfg, group, file_meta_data, var_data_dict
            )
            # Run the analysis is currently manual process
            # status_flag = ou.file_run_and_save(cfg, file_meta_data)
            current_iteration = current_iteration + 1
            iteration_flag = self.get_iteration_flag(
                cfg, group, force_balance_analysis_dict, current_iteration
            )

            return {
                "file_name": file_name,
                "force_balance": force_balance_analysis_dict,
                "fender_force": fender_force_analysis_dict,
                "iteration_flag": iteration_flag,
                "current_iteration": current_iteration,
            }

        # Process files in parallel with max_workers=30
        with ThreadPoolExecutor(max_workers=30) as executor:
            # Submit all tasks
            futures = {
                executor.submit(process_single_file, fileIndex): fileIndex
                for fileIndex in range(len(sim_files))
            }

            # Collect results as they complete
            results = []
            failures = []
            for future in as_completed(futures):
                fileIndex = futures[future]
                try:
                    result = future.result()
                    results.append(result)
                    logger.info(f"Completed analysis for {result['file_name']}")
                except Exception as e:
                    logger.error(f"Error processing file index {fileIndex}: {str(e)}")
                    failures.append((sim_files[fileIndex], e))

        # Log summary
        logger.info(
            f"Completed parallel processing of {len(results)}/{len(sim_files)} files"
        )
        # #4952: a failed file previously left no trace beyond the log line.
        if failures:
            detail = "; ".join(f"{name}: {type(err).__name__}: {err}" for name, err in failures)
            raise RuntimeError(
                f"Mooring pretension analysis failed for {len(failures)} of "
                f"{len(sim_files)} files: {detail}"
            ) from failures[0][1]

        return cfg

    def mooring_pre_tension_analysis(self, cfg, group, file_meta_data, var_data_dict):
        output_dict = {}
        target_pre_tension_df = self.get_target_pretension(cfg, group)
        current_var_df = var_data_dict["StaticResult"]["Line"]

        new_arc_length = []
        target_pre_tension_df["current_tension"] = None
        target_pre_tension_df["new_line_length"] = None
        target_pre_tension_df["end_Gx_force"] = None
        target_pre_tension_df["end_Gy_force"] = None
        target_pre_tension_df["end_Gz_force"] = None
        target_pre_tension_df["tolerance_flag"] = 0  # Initialize tolerance flag column
        for index, row in target_pre_tension_df.iterrows():
            object_name = row["ObjectName"]
            mask = current_var_df["ObjectName"] == object_name
            current_var_df_filtered = current_var_df[mask]
            effective_tension = current_var_df_filtered["Effective tension"].values[0]
            arc_length = current_var_df_filtered["Arc length"].values[0]

            line_length = row["line_length"]
            target_pre_tension_df.at[index, "end_Gx_force"] = current_var_df_filtered[
                "End GX force"
            ].values[0]
            target_pre_tension_df.at[index, "end_Gy_force"] = current_var_df_filtered[
                "End GY force"
            ].values[0]
            target_pre_tension_df.at[index, "end_Gz_force"] = current_var_df_filtered.iloc[0].get(
                "End GZ force", np.nan
            )

            line_length = self.evaluate_line_length_current(arc_length, line_length)

            # Pass row data and calculated values as a cleaner interface
            new_line_length, tolerance_reached = self.evaluate_line_length_next_iteration(
                row, effective_tension, arc_length, line_length
            )

            target_pre_tension_df.at[index, "current_tension"] = effective_tension
            target_pre_tension_df.at[index, "tension_diff_percent"] = (
                (effective_tension - row["target_tension"])
                / row["target_tension"]
                * 100
            )

            target_pre_tension_df.at[index, "new_line_length"] = new_line_length
            converged_line_length_total = sum(new_line_length)
            target_pre_tension_df.at[index, "converged_line_length_total"] = (
                converged_line_length_total
            )
            target_pre_tension_df.at[index, "length_percent_change"] = (
                (converged_line_length_total - row["calculated_length"])
                / row["calculated_length"]
                * 100
            )
            # Add tolerance_flag: 1 if length tolerance was reached, 0 otherwise
            target_pre_tension_df.at[index, "tolerance_flag"] = 1 if tolerance_reached else 0

        tension_criteria_pass_flag = self.get_tension_criteria(
            cfg, group, target_pre_tension_df
        )

        self.prepare_includefile_for_all_lines(
            cfg, file_meta_data, target_pre_tension_df
        )

        decimals = 4
        target_pre_tension_df = target_pre_tension_df.apply(
            pd.to_numeric, errors="ignore"
        ).round(decimals)
        # A column, unlike DataFrame.attrs, survives the CSV written below.
        target_pre_tension_df["force_rounding_decimals"] = decimals
        
        # Calculate 3D mooring stiffness matrix
        stiffness_results = self.calculate_mooring_stiffness_3d(
            target_pre_tension_df, cfg, file_meta_data,
            mass_properties=group.get("vessel_mass_properties"),
        )
        
        output_dict = {
            "tension_criteria_pass_flag": tension_criteria_pass_flag,
            "target_pre_tension_df": target_pre_tension_df,
            "stiffness_analysis": stiffness_results,
        }

        filename_dir = cfg["Analysis"]["result_folder"]
        yml_file = file_meta_data["yml"]
        filename_stem = pathlib.Path(yml_file).stem
        
        # Add filename stem to pretension dataframe for reference
        target_pre_tension_df['filename_stem'] = filename_stem
        
        filename = filename_stem + "_pretension_analysis.csv"
        filename_path = os.path.join(filename_dir, filename)
        target_pre_tension_df.to_csv(filename_path, index=False)
        
        # Generate visualization plots if enabled
        if cfg.get("visualization", {}).get("enabled", False):
            # Use visualization output_directory from config, or plot_directory from file_management
            # Use visualization output_directory from config, or plot_directory from file_management
            plot_dir = cfg.get("visualization", {}).get("output_directory")
            if not plot_dir:
                plot_dir = cfg.get("visualization", {}).get("plot_directory")
            if not plot_dir:
                plot_dir = cfg.get("file_management", {}).get("output_directory", 
                                                              "specs/modules/orcaflex/mooring-tension-iteration/go-by/output/visual")
            
            # Resolve path using PathResolver for consistency
            plot_dir = PathResolver.resolve_path(plot_dir, cfg)
            
            # Ensure directory exists
            os.makedirs(plot_dir, exist_ok=True)
            
            # Create visualization instance
            viz = MooringVisualization(output_directory=plot_dir)
            
            # Generate plots with same stem as CSV file
            plot_name = filename_stem + "_pretension_analysis"
            
            # Create mooring force plots
            viz.plot_mooring_forces(
                pretension_df=target_pre_tension_df,
                stiffness_df=stiffness_results if isinstance(stiffness_results, pd.DataFrame) else None,
                save_name=plot_name
            )
            
            # Create stiffness visualization if stiffness results available
            logger.info(f"Checking stiffness_results: type={type(stiffness_results)}, is_dict={isinstance(stiffness_results, dict)}")
            if stiffness_results and isinstance(stiffness_results, dict):
                logger.info(f"Stiffness results keys: {stiffness_results.keys()}")
                if 'stiffness_df' in stiffness_results and 'summary' in stiffness_results:
                    try:
                        logger.info("Creating stiffness visualization...")
                        # Load the saved CSV files to ensure data types are correct
                        stiffness_analysis_csv = os.path.join(filename_dir, f"{filename_stem}_mooring_stiffness_analysis.csv")
                        stiffness_summary_csv = os.path.join(filename_dir, f"{filename_stem}_mooring_stiffness_summary.csv")
                        
                        if os.path.exists(stiffness_analysis_csv) and os.path.exists(stiffness_summary_csv):
                            stiffness_analysis_df = pd.read_csv(stiffness_analysis_csv)
                            stiffness_summary_df = pd.read_csv(stiffness_summary_csv)
                            
                            viz.plot_stiffness_characteristics(
                                stiffness_analysis_df=stiffness_analysis_df,
                                stiffness_summary_df=stiffness_summary_df,
                                save_name=plot_name + "_stiffness"
                            )
                            logger.info("Stiffness visualization completed")
                        else:
                            logger.warning("Stiffness CSV files not found for visualization")
                    except Exception as e:
                        logger.error(f"Error creating stiffness visualization: {e}")
                        logger.info("Stiffness data was saved to CSV but visualization failed")
                else:
                    logger.warning(f"Missing required keys in stiffness_results. Has: {stiffness_results.keys()}")
            
            logger.info(f"Visualization plots saved to: {plot_dir}")

        return output_dict

    @staticmethod
    def _compliance(lengths, stiffnesses):
        if not lengths or len(lengths) != len(stiffnesses):
            raise ValueError("one EA is required per line section")
        return math.fsum(positive("section length", length) / positive("section EA", ea)
                         for length, ea in zip(lengths, stiffnesses))

    def evaluate_line_length_next_iteration(
        self, row, effective_tension, arc_length, line_length
    ):
        """
        Calculate the next iteration line lengths based on tension differences.

        Args:
            row: DataFrame row containing line_EA, target_tension, etc.
            effective_tension: Current effective tension
            arc_length: Current arc length
            line_length: Current line lengths

        Returns:
            list: Updated new_line_length with calculated values
        """
        # Extract row data
        line_ea = row["line_EA"]
        target_tension = row["target_tension"]
        new_line_length = line_length.copy()

        compliance = self._compliance(line_length, line_ea)
        new_arc_length = arc_length + compliance * (effective_tension - target_tension)
        # restrict divergence of new arc length to stay within range
        calculated_length = row["calculated_length"]
        tolerance = row["tolerance"]
        acceptable_range = (
            calculated_length * (1 - tolerance / 100),
            calculated_length * (1 + tolerance / 100),
        )
        # Check and restrict new_arc_length to acceptable range
        tolerance_reached = False  # Flag to indicate if tolerance limit was reached
        if new_arc_length < acceptable_range[0]:
            new_arc_length = round(float(acceptable_range[0]), 3)
            tolerance_reached = True
            logger.warning(
                f"{row['ObjectName']}: Arc length restricted to minimum: {new_arc_length:.2f}"
            )
        elif new_arc_length > acceptable_range[1]:
            new_arc_length = round(float(acceptable_range[1]), 3)
            tolerance_reached = True
            logger.warning(
                f"{row['ObjectName']}: Arc length restricted to maximum: {new_arc_length:.2f}"
            )

        section_idx_to_be_modified = row["section_to_be_modified"]
        other_length = (
            sum(new_line_length) - new_line_length[section_idx_to_be_modified]
        )
        length_section = round(float(new_arc_length - other_length), 4)
        new_line_length[section_idx_to_be_modified] = positive("adjusted section length", length_section)
        new_line_length = self.convert_numpy_types(new_line_length)

        return new_line_length, tolerance_reached

    def evaluate_line_length_current(self, arc_length, line_length):
        """
        Fill in missing line lengths based on arc length and known segments.

        Returns:
            list: Updated line_length with calculated missing values
        """
        if line_length.count(None) > 1:
            raise ValueError("cannot infer multiple missing section lengths")
        if None in line_length:
            known = sum(positive("section length", x) for x in line_length if x is not None)
            line_length[line_length.index(None)] = positive("remaining section length", arc_length - known)

        return line_length

    def fender_force_analysis(self, cfg, group, file_meta_data, var_data_dict):
        output_dict = {}

        fender_force_df = self.evaluate_compression_current(cfg, group, var_data_dict)

        delta_compression = self.evaluate_compression_next_iteration(
            group, fender_force_df
        )

        vessel_df = var_data_dict["StaticResult"]["Vessel"][
            ["ObjectName", "X", "Y", "Z"]
        ]
        fender_contact_vessel = group["target_fender_force"]["contact_vessel"]
        vessel_df_filetered = vessel_df[
            vessel_df["ObjectName"] == fender_contact_vessel
        ].copy()
        vessel_df_filetered["Y_next_iteration"] = (
            vessel_df_filetered["Y"] - delta_compression
        )

        fender_force_df = fender_force_df.apply(pd.to_numeric, errors="ignore").round(4)
        output_dict = {
            "fender_force_df": fender_force_df,
            "delta_compression": delta_compression,
            "vessel_df_filetered": vessel_df_filetered,
        }

        fender_criteria_pass_flag = self.get_fender_criteria(cfg, group, output_dict)
        output_dict.update({"fender_criteria_pass_flag": fender_criteria_pass_flag})
        self.prepare_includefile_for_fender_compression(
            cfg, file_meta_data, output_dict
        )

        filename_dir = cfg["Analysis"]["result_folder"]
        yml_file = file_meta_data["yml"]
        filename_stem = pathlib.Path(yml_file).stem
        
        # Add filename stem to fender force dataframe for reference
        fender_force_df['filename_stem'] = filename_stem
        
        filename = filename_stem + "_fender_force_analysis.csv"
        filename_path = os.path.join(filename_dir, filename)
        fender_force_df.to_csv(filename_path, index=False)

        return output_dict

    @staticmethod
    def _check_fenders(frame):
        if "ObjectName" in frame and frame["ObjectName"].str.casefold().duplicated().any():
            raise ValueError("duplicate fender ObjectName")

    def evaluate_compression_current(self, cfg, group, var_data_dict):
        fender_force_df = self.get_target_fender_force(cfg, group)
        self._check_fenders(fender_force_df)
        columns = [
            "ObjectName",
            "Displacement",
            "x",
            "In-frame connection GY force",
            "In-frame connection Ly force",
        ]
        current_var_df = var_data_dict["StaticResult"]["Constraint"][columns]

        fender_force_df["current_fender_force"] = None
        for index, row in fender_force_df.iterrows():
            object_name = row["ObjectName"]
            mask = current_var_df["ObjectName"] == object_name
            current_var_df_filtered = current_var_df[mask]
            displacement = current_var_df_filtered["Displacement"].values[0]
            compression_x = current_var_df_filtered["x"].values[0]
            fender_force = current_var_df_filtered[
                "In-frame connection GY force"
            ].values[0]
            fender_properties = row["fender_properties"]

            fender_force_df.at[index, "current_fender_force"] = fender_force
            fender_force_df.at[index, "compression"] = compression_x
            fender_force_df.at[index, "displacement"] = displacement
            fender_force_df.at[index, "fender_properties"] = fender_properties
        return fender_force_df

    def evaluate_compression_next_iteration(self, group, fender_force_df):
        """
        Vessel shift that brings the fender resultant to its target.

        All fenders bear on one contact vessel, so a rigid vessel shift
        changes every fender compression by the same amount d. The shift
        solves

            sum_i F_i(c_i + d) = R

        where F_i is fender i's force-compression curve (force in kN,
        compression in m), c_i its current compression and R the target
        resultant (kN). For linear curves F_i = k_i c this gives
        d = (R - sum k_i c_i) / sum k_i. Any number of fenders is handled
        (#4952: the previous version read the fourth fender only).

        Returns:
            delta_compression = c_i - (c_i + d) = -d, m. The vessel Y for the
            next iteration is Y - delta_compression.
        """
        self._check_fenders(fender_force_df)
        target = self._finite_float(group["target_fender_force"]["resultant_force"], "target fender resultant")
        curves = []
        for _, row in fender_force_df.iterrows():
            curve = finite_values("fender curve", row["fender_properties"])
            if curve.ndim != 2 or curve.shape[1] != 2 or not len(curve):
                raise ValueError("fender curve requires compression and force pairs")
            compression, force = curve[curve[:, 0].argsort()].T
            if np.any(np.diff(compression) == 0):
                raise ValueError("duplicate fender compression")
            if np.any(np.diff(force) < 0):
                raise ValueError(
                    f"fender {row['ObjectName']}: force-compression curve must be "
                    "non-decreasing in compression"
                )
            curves.append((compression, force, self._finite_float(row["compression"], "compression")))

        def resultant(shift):
            return sum(
                np.interp(c + shift, comp, force) for comp, force, c in curves
            )

        # Shifts that keep every fender inside its tabulated curve.
        low = max(comp[0] - c for comp, _, c in curves)
        high = min(comp[-1] - c for comp, _, c in curves)
        if not low <= high:
            raise ValueError("fender curves have no common range for a rigid vessel shift")
        r_low, r_high = resultant(low), resultant(high)
        if not r_low <= target <= r_high:
            raise ValueError(
                f"Target fender resultant {target} kN is outside the {r_low:.4g} to "
                f"{r_high:.4g} kN reachable within the tabulated fender curves"
            )
        # The resultant is piecewise linear in the shift with breakpoints at
        # each curve point; solve exactly on the bracketing segment.
        breaks = np.unique(np.concatenate(
            [[low, high]] + [comp - c for comp, _, c in curves]
        ))
        breaks = breaks[(breaks >= low) & (breaks <= high)]
        values = np.array([resultant(x) for x in breaks])
        j = int(np.searchsorted(values, target, side="left"))
        if j == 0 or values[j] == target:
            shift = float(breaks[j])
        else:
            x0, x1, r0, r1 = breaks[j - 1], breaks[j], values[j - 1], values[j]
            shift = float(x0 + (target - r0) * (x1 - x0) / (r1 - r0))

        for index, (comp, force, c) in zip(fender_force_df.index, curves):
            new_compression = c + shift
            fender_force_df.at[index, "new_compression"] = new_compression
            # Same sign convention as the constraint GY force: compressive negative.
            fender_force_df.at[index, "new_fender_force"] = -np.interp(new_compression, comp, force)
            fender_force_df.at[index, "delta_compression"] = shift
        return -shift

    @staticmethod
    def _finite_float(value, name):
        """Float of ``value``; ValueError when it is missing or not finite (#4966)."""
        if isinstance(value, (bool, np.bool_)):
            raise ValueError(f"{name} must be numeric")
        try:
            number = float(value)
        except (TypeError, ValueError):
            raise ValueError(f"{name} is missing or not a number: {value!r}") from None
        if not math.isfinite(number):
            raise ValueError(f"{name} is not finite: {value!r}")
        return number

    def get_tension_criteria(self, cfg, group, target_pre_tension_df):
        """
        True when every line tension is within the tolerance of its target:
        |T - T_target| / T_target x 100 <= tolerance (%).

        Missing, zero, negative or non-finite targets, tensions or tolerance,
        and an empty table, raise ValueError instead of passing (#4966).
        """
        tolerance = self._finite_float(
            group["target_pretension"]["tolerance"], "pretension tolerance"
        )
        if tolerance < 0:
            raise ValueError(f"pretension tolerance must be >= 0 %, got {tolerance}")
        if len(target_pre_tension_df) == 0:
            raise ValueError("no lines to check against the target pretension")
        tension_criteria_pass_flag = True
        for index, row in target_pre_tension_df.iterrows():
            name = row.get("ObjectName", index)
            current_tension = self._finite_float(
                row["current_tension"], f"{name} current tension"
            )
            target_tension = self._finite_float(
                row["target_tension"], f"{name} target tension"
            )
            if target_tension <= 0:
                raise ValueError(f"{name} target tension must be positive, got {target_tension}")
            tension_difference = (
                abs(current_tension - target_tension) / target_tension * 100
            )
            if tension_difference > tolerance:
                tension_criteria_pass_flag = False

        return tension_criteria_pass_flag

    def get_fender_criteria(self, cfg, group, output_dict):
        """
        True when the fender resultant is within the tolerance of its target:
        | |sum F_i| - R | / R x 100 <= tolerance (%).

        A missing or non-finite fender force, a zero, negative or non-finite
        target, or no fenders raise ValueError instead of passing (#4966).
        """
        tolerance = self._finite_float(
            group["target_fender_force"]["tolerance"], "fender force tolerance"
        )
        if tolerance < 0:
            raise ValueError(f"fender force tolerance must be >= 0 %, got {tolerance}")
        fender_force_df = output_dict["fender_force_df"]
        self._check_fenders(fender_force_df)
        if len(fender_force_df) == 0:
            raise ValueError("no fenders to check against the target resultant")
        forces = [
            self._finite_float(value, f"fender force {i}")
            for i, value in enumerate(fender_force_df["current_fender_force"])
        ]
        total_fender_force_current = sum(forces)
        total_fender_force_target = self._finite_float(
            group["target_fender_force"]["resultant_force"], "target fender resultant"
        )
        if total_fender_force_target <= 0:
            raise ValueError(
                f"target fender resultant must be positive, got {total_fender_force_target}"
            )
        fender_force_difference = (
            abs(abs(total_fender_force_current) - total_fender_force_target)
            / total_fender_force_target
            * 100
        )
        return not fender_force_difference > tolerance

    def get_iteration_flag(
        self, cfg, group, force_balance_analysis_dict, current_iteration
    ):
        """
        True when another iteration is needed: the tension criterion failed
        and fewer than the maximum number of iterations have run (#4952).
        """
        max_iterations = group["target_pretension"]["iterations"]
        criterion_failed = not force_balance_analysis_dict["tension_criteria_pass_flag"]
        return bool(criterion_failed and current_iteration < max_iterations)

    def prepare_includefile_for_all_lines(
        self, cfg, file_meta_data, target_pre_tension_df
    ):
        includefile_dict = {}
        for row_idx in range(0, len(target_pre_tension_df)):
            row = target_pre_tension_df.iloc[row_idx]
            object_name = row["ObjectName"]

            array_item = []

            new_line_definition = []
            new_line_length = row["new_line_length"]

            # Handle case where new_line_length might be a numpy array
            if isinstance(new_line_length, np.ndarray):
                new_line_length = new_line_length.tolist()

            for i, length in enumerate(new_line_length):
                # Convert numpy types to native Python types for clean YAML
                if length is not None:
                    length = self.convert_numpy_types(length)
                    # Extra safety: ensure it's a Python float
                    if hasattr(length, "item"):
                        length = length.item()
                    length = round(float(length), 4)  # Round to 4 decimal places
                line_section_item = {f"Length[{i+1}]": length}
                new_line_definition.append(line_section_item)

            array_item = {object_name: new_line_definition}
            includefile_dict.update(array_item)

        # Get the directory from configuration or yml file path
        yml_file = file_meta_data["yml"]
        yml_path = pathlib.Path(yml_file)
        filename_stem = yml_path.stem
        filename = f"includefile_{filename_stem}_mooring_line_length"
        
        # Use includefile_directory from config if specified
        if cfg.get("file_management", {}).get("includefile_directory"):
            includefile_dir = pathlib.Path(cfg["file_management"]["includefile_directory"])
            # Make the path absolute if it's relative
            if not includefile_dir.is_absolute():
                # Get the analysis root folder from cfg or use current working directory
                if cfg.get("Analysis", {}).get("analysis_root_folder"):
                    base_dir = pathlib.Path(cfg["Analysis"]["analysis_root_folder"])
                else:
                    base_dir = pathlib.Path.cwd()
                includefile_dir = base_dir / includefile_dir
            filename_dir = includefile_dir.resolve()
            # Create directory if it doesn't exist
            filename_dir.mkdir(parents=True, exist_ok=True)
        else:
            # Fall back to yml file directory
            filename_dir = yml_path.parent
        
        filename_path = filename_dir / filename

        # Log the path for debugging
        logger.info(f"Writing mooring includefile to: {filename_path}")

        save_data.saveDataYaml(
            {"Lines": includefile_dict}, str(filename_path), default_flow_style=False
        )

    def prepare_includefile_for_fender_compression(
        self, cfg, file_meta_data, output_dict
    ):
        vessel_df_filtered = output_dict["vessel_df_filetered"]
        includefile_dict = {}
        for row_idx in range(0, len(vessel_df_filtered)):
            row = vessel_df_filtered.iloc[row_idx]
            object_name = row["ObjectName"]

            array_item = []

            new_vessel_y = row["Y_next_iteration"]
            new_vessel_y = round(float(new_vessel_y), 4)
            initial_y_next_iteration = {"InitialY": new_vessel_y}

            array_item = {object_name: initial_y_next_iteration}
            includefile_dict.update(array_item)

        # Get the directory from configuration or yml file path
        yml_file = file_meta_data["yml"]
        yml_path = pathlib.Path(yml_file)
        filename_stem = yml_path.stem
        filename = f"includefile_{filename_stem}_fender_compression"
        
        # Use includefile_directory from config if specified
        if cfg.get("file_management", {}).get("includefile_directory"):
            includefile_dir = pathlib.Path(cfg["file_management"]["includefile_directory"])
            # Make the path absolute if it's relative
            if not includefile_dir.is_absolute():
                # Get the analysis root folder from cfg or use current working directory
                if cfg.get("Analysis", {}).get("analysis_root_folder"):
                    base_dir = pathlib.Path(cfg["Analysis"]["analysis_root_folder"])
                else:
                    base_dir = pathlib.Path.cwd()
                includefile_dir = base_dir / includefile_dir
            filename_dir = includefile_dir.resolve()
            # Create directory if it doesn't exist
            filename_dir.mkdir(parents=True, exist_ok=True)
        else:
            # Fall back to yml file directory
            filename_dir = yml_path.parent
        
        filename_path = filename_dir / filename

        # Log the path for debugging
        logger.info(f"Writing fender includefile to: {filename_path}")

        save_data.saveDataYaml(
            {"Vessels": includefile_dict}, str(filename_path), default_flow_style=False
        )

    def get_tension(self, cfg, group):
        tension_cfg = group["tension"]
        tension_filename = tension_cfg["filename"]

        analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
        is_file_valid, tension_filename = is_file_valid_func(
            tension_filename, analysis_root_folder
        )

        tension_df = pd.read_csv(tension_filename)
        return tension_df

    def get_length(self, cfg, group):
        length_cfg = group["length"]
        length_filename = length_cfg["filename"]

        analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
        is_file_valid, length_filename = is_file_valid_func(
            length_filename, analysis_root_folder
        )

        length_df = pd.read_csv(length_filename)
        return length_df

    def get_target_pretension(self, cfg, group):
        tension_cfg = group["target_pretension"]
        tension_filename = tension_cfg["filename"]

        analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
        is_file_valid, tension_filename = is_file_valid_func(
            tension_filename, analysis_root_folder
        )

        pre_tension_df = pd.read_csv(tension_filename)
        pre_tension_df["line_length"] = [
            ast.literal_eval(item) for item in list(pre_tension_df["line_length"])
        ]
        pre_tension_df["line_EA"] = [
            ast.literal_eval(item) for item in list(pre_tension_df["line_EA"])
        ]

        return pre_tension_df

    def get_target_fender_force(self, cfg, group):
        fender_force_cfg = group["target_fender_force"]
        fender_force_filename = fender_force_cfg["filename"]

        analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
        is_file_valid, fender_force_filename = is_file_valid_func(
            fender_force_filename, analysis_root_folder
        )

        fender_force_df = pd.read_csv(fender_force_filename)

        fender_force_df["fender_properties"] = [
            ast.literal_eval(item) for item in list(fender_force_df["fender_properties"])
        ]

        return fender_force_df
    
    def calculate_mooring_stiffness_3d(
        self, target_pre_tension_df, cfg=None, file_meta_data=None, mass_properties=None
    ):
        """
        Calculate the axial contribution to the 3D mooring stiffness matrix.

        Each line contributes k n nᵀ at fixed direction n. The matrix and
        period estimates omit the geometric stiffness due to changing direction.
        Missing vertical force signs leave sign-dependent couplings unknown (NaN).
        A measured force vector inconsistent with tension is retained and flagged.
        Its direction and projected stiffness are unknown.
        
        Args:
            target_pre_tension_df: DataFrame containing mooring line data with columns:
                - ObjectName, line_EA, line_length, current_tension
                - end_Gx_force, end_Gy_force, end_Gz_force
            cfg: Optional configuration dictionary for saving outputs
            file_meta_data: Optional file metadata for naming outputs
            mass_properties: Optional vessel mass for the natural periods,
                ``{"mass": t, "added_mass": {"surge": t, "sway": t, "heave": t}}``
                (group key ``vessel_mass_properties``). Without it the periods
                are NaN: they are not established without the vessel mass and
                added mass (#4952; a 10 000 t mass with no added mass was
                assumed before).

        Units: EA in kN, lengths in m, forces in kN, stiffness in kN/m,
        mass in tonnes, periods in s. Periods use
        ``natural_periods.natural_period``, T = 2 pi sqrt((m + ma) / k).
            
        Returns:
            dict: Contains stiffness_df (line details) and summary_dict (system totals)
        """
        # Create a copy to avoid modifying original
        df = target_pre_tension_df.copy()
        
        # Parse line_EA values (handling list format like '[1170.0, 47700.0]')
        if df['line_EA'].dtype == 'object':
            # If line_EA is still a string representation, parse it
            for idx in df.index:
                if isinstance(df.at[idx, 'line_EA'], str):
                    df.at[idx, 'line_EA'] = ast.literal_eval(df.at[idx, 'line_EA'])
        
        # Parse line_length values similarly
        if df['line_length'].dtype == 'object':
            for idx in df.index:
                if isinstance(df.at[idx, 'line_length'], str):
                    df.at[idx, 'line_length'] = ast.literal_eval(df.at[idx, 'line_length'])
        
        # Calculate axial stiffness for each line
        df['k_axial'] = None
        for idx in df.index:
            line_ea = df.at[idx, 'line_EA']
            line_length = df.at[idx, 'line_length']
            
            if isinstance(line_ea, list) or isinstance(line_length, list):
                if not isinstance(line_ea, list) or not isinstance(line_length, list):
                    raise ValueError("section lengths and EA must both be lists")
                df.at[idx, 'k_axial'] = 1 / self._compliance(line_length, line_ea)
            elif line_length and line_length > 0:
                df.at[idx, 'k_axial'] = positive("line EA", line_ea) / positive("length", line_length)

        # Get force components and tension
        df['Fx'] = df['end_Gx_force']
        df['Fy'] = df['end_Gy_force'] 
        df['Fz'] = df.get('end_Gz_force', np.nan)
        df['T'] = df['current_tension']

        # T² fixes Fz². Only a zero magnitude also fixes the signed component.
        epsilon = np.finfo(float).eps
        # Storage dtype of each column before the float64 cast.
        column_dtype = {}
        for column, dtype in df[['T', 'Fx', 'Fy', 'Fz']].infer_objects().dtypes.items():
            column_dtype[column] = np.float64
            if pd.api.types.is_float_dtype(dtype):
                stored_dtype = np.dtype(getattr(dtype, 'numpy_dtype', dtype))
                column_dtype[column] = stored_dtype.type
                epsilon = max(epsilon, float(np.finfo(stored_dtype).eps))
            # Preserve storage metadata while making object and nullable numeric
            # columns use floating arithmetic, including missing tension.
            df[column] = pd.to_numeric(df[column]).to_numpy(dtype=np.float64, na_value=np.nan)
        if not np.isfinite(df[["Fx", "Fy"]].to_numpy()).all():
            raise ValueError("finite horizontal force components are required")
        horizontal_squared = df['Fx']**2 + df['Fy']**2
        # With Fz absent, the horizontal norm is a lower bound on |F|.
        force_norm = (horizontal_squared + df['Fz'].infer_objects().fillna(0.0)**2) ** 0.5
        roundoff = 4 * epsilon * (force_norm + df['T'].abs())
        precision_key = 'force_rounding_decimals'
        decimals = pd.Series(df.get(precision_key, df.attrs.get(precision_key)), index=df.index)
        decimals = pd.to_numeric(decimals, errors='coerce').astype(float)
        half_unit = (0.5 * 10.0**(-decimals)).fillna(0.0)

        # Bound the horizontal norm over both rounded component intervals.
        x = pd.to_numeric(df['Fx']).abs()
        y = pd.to_numeric(df['Fy']).abs()
        horizontal_min = np.hypot((x - half_unit).clip(lower=0), (y - half_unit).clip(lower=0))
        horizontal_max = np.hypot(x + half_unit, y + half_unit)
        tension_min = df['T'] - half_unit - roundoff
        tension_max = df['T'] + half_unit + roundoff
        # Rounding to a common precision preserves |Fx| <= T and |Fy| <= T.
        scale = 10.0**decimals
        # Remove each column's storage error (at most half the gap to the
        # adjacent value of its stored dtype) in the direction that favours
        # consistency, so float32 storage of a valid reading is not mistaken
        # for a one-unit excess.
        def storage_error(column, values, toward):
            stored = values.to_numpy(dtype=column_dtype[column], na_value=np.nan)
            # An infinite value keeps no allowance.
            stored = np.nan_to_num(stored, nan=np.nan, posinf=0.0, neginf=0.0)
            with np.errstate(over='ignore'):
                gap = np.abs(np.nextafter(stored, column_dtype[column](toward)) - stored)
            # Above the largest finite value, readings within half the last
            # finite spacing still round to it.
            below = np.abs(np.nextafter(stored, column_dtype[column](0)) - stored)
            gap = np.where(np.isinf(gap), below, gap)
            return pd.Series(gap.astype(np.float64) / 2, index=values.index)

        z = pd.to_numeric(df['Fz']).abs()
        component = np.maximum(
            np.maximum(x - storage_error('Fx', x, 0), y - storage_error('Fy', y, 0)),
            (z - storage_error('Fz', z, 0)).fillna(0.0),
        )
        tension_stored = pd.to_numeric(df['T'])
        tension_upper = tension_stored + storage_error('T', tension_stored, np.inf)
        rounded_tension = (tension_upper * scale).round()
        component_exceeds_tension = (component * scale).round().gt(rounded_tension)
        # At the finite dtype maximum the overflow midpoint is excluded: it
        # rounds to infinity, not back to the maximum finite tension.
        at_storage_max = tension_stored.eq(np.finfo(column_dtype['T']).max)
        component_exceeds_tension |= at_storage_max & component.ge(tension_upper)
        exceeds_tension = horizontal_min.gt(tension_max)
        residual = df['T']**2 - horizontal_squared
        squared_roundoff = 4 * epsilon * (df['T']**2 + horizontal_squared)
        unrounded = half_unit.eq(0)
        exceeds_tension |= unrounded & residual.lt(-squared_roundoff)
        can_be_horizontal = (horizontal_min.le(tension_max) & horizontal_max.ge(tension_min)).where(
            ~unrounded, residual.abs().le(squared_roundoff)
        )

        # Retain the three-component norm tolerance for measured vertical forces.
        tolerance = roundoff + (1 + np.sqrt(3)) * half_unit
        inconsistent = (force_norm - df['T']).abs().gt(tolerance).where(
            df['Fz'].notna(), exceeds_tension
        ) | component_exceeds_tension
        # A direction needs a positive, finite tension. Keep the row and its
        # diagnostic visible instead of silently dropping it from the totals.
        invalid_tension = ~(tension_stored.gt(0) & np.isfinite(tension_stored))
        df['invalid_tension_reason'] = ''
        df.loc[tension_stored.le(0), 'invalid_tension_reason'] = 'non-positive tension'
        df.loc[~np.isfinite(tension_stored), 'invalid_tension_reason'] = 'non-finite tension'
        for idx in df.index[invalid_tension]:
            logger.warning(
                "Invalid mooring tension: ObjectName={}, tension={}, reason={}",
                df.at[idx, 'ObjectName'], df.at[idx, 'current_tension'],
                df.at[idx, 'invalid_tension_reason'],
            )
        inconsistent |= invalid_tension
        residual = residual.mask(can_be_horizontal, 0.0).mask(inconsistent)
        df.loc[df['Fz'].isna() & residual.eq(0), 'Fz'] = 0.0
        unknown_vertical_sign = df['Fz'].isna() & residual.gt(0)
        
        # Calculate direction cosines (normalized force components)
        # Small angle assumption: line orientation doesn't change significantly
        direction_tension = df['T'].mask(invalid_tension)
        df['cos_x'] = df['Fx'] / direction_tension
        df['cos_y'] = df['Fy'] / direction_tension
        df['cos_z'] = df['Fz'] / direction_tension
        df.loc[inconsistent, ['cos_x', 'cos_y', 'cos_z']] = np.nan
        cos_z_squared = (df['cos_z']**2).where(
            df['Fz'].notna(), residual.where(residual >= 0) / direction_tension**2
        )
        
        # Both line orientations resist surge. The signed column groups lines
        # by pull direction for plotting their directional imbalance.
        df['k_x'] = df['k_axial'] * (df['cos_x'] ** 2)
        df['k_x_signed'] = df['k_axial'] * df['cos_x'] * abs(df['cos_x'])
        df['k_y'] = df['k_axial'] * (df['cos_y'] ** 2)
        df['k_z'] = df['k_axial'] * cos_z_squared
        
        # Calculate cross-coupling terms
        df['k_xy'] = df['k_axial'] * df['cos_x'] * df['cos_y']
        df['k_xz'] = df['k_axial'] * df['cos_x'] * df['cos_z']
        df['k_yz'] = df['k_axial'] * df['cos_y'] * df['cos_z']
        # A known zero horizontal projection eliminates coupling for either sign.
        df.loc[df['cos_x'].eq(0) & unknown_vertical_sign, 'k_xz'] = 0.0
        df.loc[df['cos_y'].eq(0) & unknown_vertical_sign, 'k_yz'] = 0.0
        
        # Group the axial contributions by the sign of the reference pull.
        df['k_x_positive'] = df.apply(lambda row: row['k_x'] if row['Fx'] > 0 else 0, axis=1)
        df['k_x_negative'] = df.apply(lambda row: row['k_x'] if row['Fx'] < 0 else 0, axis=1)
        
        # Preserve existing sums for other inputs, but never drop a line whose
        # measured direction failed the force balance.
        skip_missing = not inconsistent.any() and df["k_axial"].notna().all()
        K_xx_positive = df['k_x_positive'].sum(skipna=skip_missing)
        K_xx_negative = df['k_x_negative'].sum(skipna=skip_missing)
        K_xx_total = df['k_x'].sum(skipna=skip_missing)
        
        K_yy_total = df['k_y'].sum(skipna=skip_missing)
        K_zz_total = df['k_z'].sum(skipna=False)
        K_xy_total = df['k_xy'].sum(skipna=skip_missing)
        K_xz_total = df['k_xz'].sum(skipna=False)
        K_yz_total = df['k_yz'].sum(skipna=False)
        
        # Uncoupled translational periods from the single shared definition.
        if mass_properties:
            mass_t = float(mass_properties["mass"])
            added_t = mass_properties["added_mass"]

            def period(stiffness_kn_per_m, dof):
                return natural_period(
                    mass_t * TONNE_TO_KG,
                    float(added_t[dof]) * TONNE_TO_KG,
                    float(stiffness_kn_per_m) * KN_TO_N,
                )

            period_basis = (
                "uncoupled, axial stiffness only; T = 2 pi sqrt((m + ma) / k), "
                f"m = {mass_t:g} t"
            )
        else:
            def period(stiffness_kn_per_m, dof):
                return np.nan

            period_basis = (
                "not established: vessel mass and added mass not supplied "
                "(group key vessel_mass_properties)"
            )

        T_surge = period(K_xx_total, "surge")
        T_sway = period(K_yy_total, "sway")
        T_heave = period(K_zz_total, "heave")
        
        # Create summary dictionary with directional stiffness information
        summary_dict = {
            'stiffness_basis': 'axial contribution only',
            'K_xx_total': K_xx_total,
            'K_xx_positive': K_xx_positive,  # Lines pulling in +X
            'K_xx_negative': K_xx_negative,  # Lines pulling in -X
            'K_xx_net': K_xx_positive - K_xx_negative,
            'K_xx_net_basis': 'directional imbalance (+X minus -X)',
            'K_yy_total': K_yy_total,
            'K_zz_total': K_zz_total,
            'K_xy_total': K_xy_total,
            'K_xz_total': K_xz_total,
            'K_yz_total': K_yz_total,
            'T_surge': T_surge,
            'T_sway': T_sway,
            'T_heave': T_heave,
            'period_basis': period_basis,
        }
        
        # Prepare stiffness dataframe for output with directional info
        stiffness_columns = ['ObjectName', 'k_axial', 'k_x', 'k_x_signed', 'k_x_positive', 'k_x_negative',
                            'k_y', 'k_z', 'k_xy', 'k_xz', 'k_yz', 
                            'cos_x', 'cos_y', 'cos_z', 'Fx', 'Fy', 'Fz']
        stiffness_df = df[stiffness_columns].copy()
        stiffness_df['inconsistent_force_projection'] = inconsistent
        stiffness_df['invalid_tension_reason'] = df['invalid_tension_reason']
        stiffness_df['stiffness_basis'] = summary_dict['stiffness_basis']
        
        # Log results with directional information
        logger.info("3D mooring stiffness: axial contribution only")
        logger.info(f"  Surge Stiffness Analysis:")
        logger.info(f"    K_xx_total = {K_xx_total:.2f} kN/m (Total magnitude)")
        logger.info(f"    K_xx_positive (+X lines) = {K_xx_positive:.2f} kN/m")
        logger.info(f"    K_xx_negative (-X lines) = {K_xx_negative:.2f} kN/m")
        logger.info(f"  K_yy = {K_yy_total:.2f} kN/m (Sway)")
        logger.info(f"  K_zz = {K_zz_total:.2f} kN/m (Heave)")
        logger.info(f"  K_xy = {K_xy_total:.2f} kN/m (Surge-Sway coupling)")
        logger.info(f"  K_xz = {K_xz_total:.2f} kN/m (Surge-Heave coupling)")
        logger.info(f"  K_yz = {K_yz_total:.2f} kN/m (Sway-Heave coupling)")
        logger.info(f"Natural Periods: T_surge={T_surge:.1f}s, T_sway={T_sway:.1f}s, T_heave={T_heave:.1f}s")
        
        # Save to CSV if cfg and file_meta_data provided
        if cfg and file_meta_data:
            filename_dir = cfg["Analysis"]["result_folder"]
            yml_file = file_meta_data["yml"]
            filename_stem = pathlib.Path(yml_file).stem
            
            # Add filename stem to stiffness dataframe for reference
            stiffness_df['filename_stem'] = filename_stem
            
            # Save detailed stiffness analysis
            stiffness_filename = filename_stem + "_mooring_stiffness_analysis.csv"
            stiffness_path = os.path.join(filename_dir, stiffness_filename)
            stiffness_df.to_csv(stiffness_path, index=False)
            logger.info(f"Stiffness analysis saved to: {stiffness_path}")
            
            # Add filename stem to summary dict
            summary_dict['filename_stem'] = filename_stem
            
            # Save summary
            summary_filename = filename_stem + "_mooring_stiffness_summary.csv"
            summary_path = os.path.join(filename_dir, summary_filename)
            pd.DataFrame([summary_dict]).to_csv(summary_path, index=False)
            logger.info(f"Stiffness summary saved to: {summary_path}")
        
        return {
            'stiffness_df': stiffness_df,
            'summary': summary_dict
        }
