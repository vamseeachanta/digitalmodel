# Standard library imports
import copy
import logging
import traceback
import time
from concurrent.futures import ProcessPoolExecutor, as_completed
from typing import Dict, List, Tuple
from digitalmodel.solvers.orcaflex.output_control import OutputController

# Optional import - PathResolver may not be available in all environments
try:
    from assetutilities.common.path_resolver import PathResolver
except ImportError:
    PathResolver = None

from assetutilities.common.data import PandasChainedAssignent

# Third party imports
# Third party imports
from assetutilities.common.update_deep import update_deep_dictionary
# Reader imports
from digitalmodel.solvers.orcaflex.opp_linkedstatistics import OPPLinkedStatistics
from digitalmodel.solvers.orcaflex.opp_range_graph import OPPRangeGraph
from digitalmodel.solvers.orcaflex.opp_summary import OPPSummary
from digitalmodel.solvers.orcaflex.opp_config_expansion import (
    expand_high_level_postprocess,
    get_object_names_from_model,
)
from digitalmodel.solvers.orcaflex.opp_time_series import OPPTimeSeries
from digitalmodel.solvers.orcaflex.opp_visualization import OPPVisualization
from digitalmodel.solvers.orcaflex.orcaflex_objects import OrcaFlexObjects
from digitalmodel.solvers.orcaflex.orcaflex_utilities import OrcaflexUtilities
from digitalmodel.infrastructure.utils.parallel_processing import should_use_parallel
from digitalmodel.solvers.orcaflex.file_size_optimizer import FileSizeOptimizer

ou = OrcaflexUtilities()  # noqa
of_objects = OrcaFlexObjects()
opp_summary = OPPSummary()
opp_ls = OPPLinkedStatistics()
opp_ts = OPPTimeSeries()
opp_rg = OPPRangeGraph()
opp_visualization = OPPVisualization()


def _add_error(result: Dict, message: str) -> None:
    """Record a failure of this file without dropping an earlier one."""
    result['error'] = f"{result['error']}; {message}" if result.get('error') else message


def _not_evaluated_text(step: str, columns: List[Dict]) -> str:
    listed = "; ".join(
        f"{c['group']}/{c['column']}: {c['reason']}" for c in columns
    )
    return f"{step} not evaluated for {listed}"


def process_single_file(args: Tuple[str, int, dict]) -> Dict:
    """Process a single simulation file and return results."""
    file_name, file_index, cfg = args
    
    # Add filter to suppress "Error code: 19" messages in this worker
    import logging as std_logging
    class ErrorCode19Filter(std_logging.Filter):
        def filter(self, record):
            return "Error code: 19" not in record.getMessage()
    
    root_logger = std_logging.getLogger()
    error_filter = ErrorCode19Filter()
    root_logger.addFilter(error_filter)
    
    try:
        # Get model and metadata
        model_dict = ou.get_model_and_metadata(file_name=file_name)
        model = model_dict["model"]
        
        # Initialize results
        result = {
            'file_name': file_name,
            'file_index': file_index,
            'load_matrix_data': {
                'run_status': model_dict["run_status"],
                'start_time': model_dict["start_time"],
                'stop_time': model_dict["stop_time"]
            },
            'range_data': None,
            'summary': None,
            'linked_statistics': None,
            'time_series': None,
            'histogram': [[]] * len(cfg.get("time_series_settings", {}).get("groups", [])),
            'error': None
        }
        
        if model is None:
            # #4951: an unloadable or unusable simulation used to return a
            # clean result with no data, so the run counted it as processed.
            result['error'] = (
                "simulation could not be loaded or is not in a usable state "
                "(see log)"
            )
            return result
            
        # Print statement removed - now handled by OutputController
        
        # Process RangeGraph
        try:
            if cfg["orcaflex"]["postprocess"].get("RangeGraph", {}).get("flag", False):
                result['range_data'] = opp_rg.postProcessRange(
                    model, cfg, "Dummy_Object"
                )
        except Exception as e:
            logging.error(f"RangeGraph error for {file_name}: {str(e)}")
            result['range_data'] = None
            # #4951: recorded as a file failure, not only logged.
            _add_error(result, f"RangeGraph: {e}")
            
        # Process summary
        if cfg["orcaflex"]["postprocess"].get("summary", {}).get("flag", False):
            not_evaluated = []
            result['summary'] = opp_summary.get_summary_for_file(
                cfg, model_dict, file_name, not_evaluated
            )
            if not_evaluated:
                # #4951: the cell stays blank in the CSV, the file fails.
                _add_error(result, _not_evaluated_text("summary", not_evaluated))
            
        # Process linked statistics
        if cfg["orcaflex"]["postprocess"].get("linked_statistics", {}).get("flag", False):
            result['linked_statistics'] = opp_ls.get_linked_statistics(
                cfg, model_dict, file_name
            )
            
        # Process time series
        if cfg["orcaflex"]["postprocess"].get("time_series", {}).get("flag", False):
            if "time_series_settings" in cfg and cfg["time_series_settings"].get("data"):
                record = opp_ts.get_time_series_data(cfg, model_dict, file_name)
                # #4951: returned to the parent, because a worker process
                # changes only its own copy of the configuration.
                result['time_series'] = record
                if record and record.get("not_evaluated"):
                    _add_error(
                        result,
                        _not_evaluated_text("time series", record["not_evaluated"]),
                    )
                
        return result
        
    except Exception as e:
        logging.error(f"Error processing {file_name}: {str(e)}")
        return {
            'file_name': file_name,
            'file_index': file_index,
            'error': str(e),
            'traceback': traceback.format_exc()
        }


def aggregate_results(results: List[Dict], cfg: dict) -> Dict:
    """Aggregate results from all processed files."""
    aggregated = {
        'RangeAllFiles': [],
        'histogram_all_files': [],
        'linked_statistics': None,
        'summary': None,
        'time_series': [],
        'load_matrix_updates': []
    }
    
    # Sort results by file_index to maintain order
    results.sort(key=lambda x: x['file_index'])
    
    for result in results:
        # Aggregate RangeGraph data
        aggregated['RangeAllFiles'].append(result.get('range_data'))
        
        # Aggregate histograms
        aggregated['histogram_all_files'].append(result.get('histogram', [[]]))
        
        # Aggregate summaries
        if result.get('summary'):
            aggregated['summary'] = opp_summary.add_file_result_to_all_results(
                aggregated['summary'], result['summary']
            )
            
        # Aggregate linked statistics
        if result.get('linked_statistics'):
            aggregated['linked_statistics'] = opp_ls.add_file_result_to_all_results(
                aggregated['linked_statistics'], result['linked_statistics']
            )
            
        # Collect the records of the time-series files, in file order
        if result.get('time_series'):
            aggregated['time_series'].append(result['time_series'])

        # Collect load matrix updates
        if result.get('load_matrix_data'):
            aggregated['load_matrix_updates'].append({
                'file_name': result['file_name'],
                'data': result['load_matrix_data']
            })
            
    return aggregated


def failed_files(results: List[Dict]) -> List[Dict]:
    """Return ``{'file_name', 'error'}`` for every per-file result that failed."""
    return [
        {'file_name': str(r.get('file_name')), 'error': str(r['error'])}
        for r in results
        if r.get('error')
    ]


class PostProcessFilesFailed(RuntimeError):
    """One or more simulation files failed post-processing.

    Results from the files that succeeded are saved before this is raised;
    the failures are listed in ``failures`` and in
    ``cfg[cfg["meta"]["basename"]]["failed_files"]`` when that key exists.
    """

    def __init__(self, failures: List[Dict], total: int):
        self.failures = failures
        self.total = total
        listed = "; ".join(
            f"{f['file_name']}: {f['error']}" for f in failures[:5]
        )
        more = "" if len(failures) <= 5 else f"; and {len(failures) - 5} more"
        super().__init__(
            f"{len(failures)} of {total} simulation files failed "
            f"post-processing: {listed}{more}"
        )


class OrcaFlexPostProcess:
    def __init__(self, cfg=None):
        pass

    def post_process_router(self, cfg):

        postprocess_cfg = cfg["orcaflex"]["postprocess"]
        if (postprocess_cfg.get("cummulative_histograms") or {}).get("flag", False):
            # #4951: the flag used to be accepted and nothing was computed.
            raise NotImplementedError(
                "orcaflex.postprocess.cummulative_histograms is not evaluated: "
                "post-processing does not compute cumulative histograms. Set its "
                "flag to False"
            )

        # #1631 D5a: this used to print and return cfg unchanged, which the
        # engine and the licensed lane both read as a successful run that
        # simply produced nothing.
        ou.require_orcaflex_or_raise("OrcaFlex post-processing")

        cfg = self.get_cfg_with_master_data(cfg)

        post_process_data_flag = False
        if cfg["orcaflex"]["postprocess"].get("summary", {}).get("flag", False):
            post_process_data_flag = True
        if cfg["orcaflex"]["postprocess"].get("linked_statistics", {}).get("flag", False):
            post_process_data_flag = True
        if cfg["orcaflex"]["postprocess"].get("RangeGraph", {}).get("flag", False):
            post_process_data_flag = True
        if cfg["orcaflex"]["postprocess"].get("time_series", {}).get("flag", False):
            post_process_data_flag = True

        post_process_visualization_flag = False
        if cfg["orcaflex"]["postprocess"].get("visualization", {}).get("flag", False):
            post_process_visualization_flag = True

        app_basename = cfg["meta"]["basename"]
        if post_process_data_flag:
            cfg.update({app_basename: {}})
            self.post_process(cfg)

        if post_process_visualization_flag:
            opp_visualization.get_visualizations(cfg)

        if not post_process_data_flag and not post_process_visualization_flag:
            logging.info("No postprocess specified ... End Run.")

        return cfg

    def get_cfg_with_master_data(self, cfg):
        # Expand high-level summary/RangeGraph flags (the generic strength-post
        # template form) into concrete per-Line config BEFORE the master-data
        # merge runs, so a template that supplies only flags + VarNames works as
        # written (see issue #885). Detailed inputs that already carry explicit
        # summary_settings/RangeGraph blocks are left untouched.
        self.get_cfg_with_expanded_postprocess(cfg)

        self.get_cfg_with_summary_master_data(cfg)

        self.get_cfg_with_time_series_master_data(cfg)

        self.get_cfg_with_linked_statistics_master_data(cfg)

        return cfg

    def get_cfg_with_expanded_postprocess(self, cfg, object_names=None):
        """Derive summary_settings / RangeGraph from high-level flags + VarNames.

        ``object_names`` (Line names) are normally read from the loaded OrcFxAPI
        model; pass them explicitly (e.g. from a mock) to drive the expansion
        offline. The actual expansion logic is pure (see
        ``opp_config_expansion.expand_high_level_postprocess``).
        """
        needs_expansion = (
            cfg.get("orcaflex", {}).get("postprocess", {}).get("summary", {}).get("flag", False)
            or cfg.get("orcaflex", {}).get("postprocess", {}).get("RangeGraph", {}).get("flag", False)
        )
        if not needs_expansion:
            return cfg

        already_expanded = bool(cfg.get("summary_settings", {}).get("groups")) or bool(
            isinstance(cfg.get("RangeGraph"), list) and cfg.get("RangeGraph")
        )
        if already_expanded:
            return cfg

        if object_names is None:
            object_names = self._discover_line_names(cfg)

        if not object_names:
            # Offline / no license / no Lines discoverable: leave cfg as-is so
            # detailed inputs and the existing behaviour are unaffected.
            return cfg

        return expand_high_level_postprocess(cfg, object_names, object_type="Line")

    def _discover_line_names(self, cfg):
        """Load the first available .sim and return its Line names (license-dep)."""
        try:
            sim_files = cfg.file_management["input_files"]["sim"]
        except Exception:
            return []
        for file_name in sim_files or []:
            try:
                model = ou.get_model_and_metadata(file_name=file_name)["model"]
            except Exception:
                model = None
            line_names = get_object_names_from_model(model, of_objects, "Line")
            if line_names:
                return line_names
        return []

    def _update_load_matrix(self, load_matrix, updates):
        """Update load matrix with processing results."""
        with PandasChainedAssignent():
            for update in updates:
                file_name = update['file_name']
                data = update['data']
                load_matrix.loc[
                    (load_matrix["fe_filename"] == file_name), "run_status"
                ] = data['run_status']
                load_matrix.loc[
                    (load_matrix["fe_filename"] == file_name), "start_time"
                ] = data['start_time']
                load_matrix.loc[
                    (load_matrix["fe_filename"] == file_name), "stop_time"
                ] = data['stop_time']
        return load_matrix

    def _save_aggregated(self, aggregated: Dict, load_matrix, cfg: dict) -> None:
        """Save the results of all files and record the written files in ``cfg``."""
        self._update_load_matrix(load_matrix, aggregated['load_matrix_updates'])

        opp_summary.save_summary(aggregated['summary'], cfg)
        opp_ls.save_linked_statistics(aggregated['linked_statistics'], cfg)

        if aggregated['time_series']:
            # #4951: set, not appended, so parallel and sequential runs leave
            # the same record.
            basename = cfg["meta"]["basename"]
            cfg.setdefault(basename, {})["time_series"] = aggregated['time_series']

        # Store for later use
        self.RangeAllFiles = aggregated['RangeAllFiles']
        self.HistogramAllFiles = aggregated['histogram_all_files']

    def _raise_if_files_failed(self, results: List[Dict], cfg: dict) -> None:
        """Fail the run when any file failed (#4951).

        Per-file errors used to be logged while the configuration came back
        as a success, even when every file failed; the CSV was only missing
        rows. Successful files are already saved when this runs.
        """
        failures = failed_files(results)
        basename = cfg.get("meta", {}).get("basename")
        if basename and isinstance(cfg.get(basename), dict):
            cfg[basename]["failed_files"] = failures
        if failures:
            raise PostProcessFilesFailed(failures, len(results))

    def _handle_process_error(self, file_name: str, error: Exception, cfg: dict):
        """Handle and log processing errors."""
        error_msg = f"Error processing {file_name}: {str(error)}"
        logging.error(error_msg)
        
        # Optionally save error report
        if cfg.get('parallel_processing', {}).get('save_error_reports', True):
            error_file = f"{file_name}_error.log"
            try:
                with open(error_file, 'w') as f:
                    f.write(error_msg)
                    f.write(f"\n\nTraceback:\n{traceback.format_exc()}")
            except Exception as e:
                logging.error(f"Failed to write error report: {str(e)}")

    def post_process(self, cfg):
        """Process multiple simulation files with smart parallel processing."""
        
        # Initialize output controller
        output_controller = OutputController.from_config(cfg)
        start_time = time.time()
        
        load_matrix = ou.get_load_matrix_with_filenames(cfg)
        sim_files = cfg.file_management["input_files"]["sim"]
        
        # Set task type for post-processing (mixed CPU and I/O)
        if 'parallel_processing' not in cfg:
            cfg['parallel_processing'] = {}
        cfg['parallel_processing']['task_type'] = 'mixed'
        
        # AUTO-OPTIMIZATION: Use file size analysis to determine optimal worker count
        # This can be disabled by setting auto_optimize: false in config
        auto_optimize = cfg.get('parallel_processing', {}).get('auto_optimize', True)
        
        if auto_optimize and len(sim_files) > 1:
            try:
                # Initialize file size optimizer
                optimizer = FileSizeOptimizer(use_aggressive=True)
                
                # Get optimal thread count based on file sizes
                from multiprocessing import cpu_count
                optimal_workers, optimization_reason = optimizer.get_optimal_threads(
                    sim_files,
                    max_allowed=cpu_count()
                )
                
                # Apply optimization if max_workers not explicitly set
                current_setting = cfg['parallel_processing'].get('max_workers', 'auto')
                if current_setting == 'auto' or current_setting is None:
                    cfg['parallel_processing']['max_workers'] = optimal_workers
                    
                    # Show optimization message based on verbosity
                    if output_controller.level != OutputController.QUIET:
                        stats = optimizer.analyze_files(sim_files)
                        if stats['count'] > 0:
                            optimization_msg = (f"Files: {stats['count']}, "
                                              f"Median size: {stats['median_mb']:.1f}MB, "
                                              f"Optimal threads: {optimal_workers}")
                        else:
                            optimization_msg = optimization_reason
                elif isinstance(current_setting, int) and abs(current_setting - optimal_workers) > 4:
                    # User specified workers but very different from optimal
                    if output_controller.level == OutputController.VERBOSE:
                        print(f"[OPP] Performance tip: Current setting uses {current_setting} workers. "
                              f"File size analysis suggests {optimal_workers} workers would be optimal "
                              f"for these {len(sim_files)} files (median size: {optimizer.analyze_files(sim_files)['median_mb']:.1f}MB)")
                    optimization_msg = f"Using {current_setting} workers (user-specified)"
                else:
                    optimization_msg = None
            except Exception as e:
                # If optimization fails, fall back to normal behavior
                logging.warning(f"File size optimization failed: {e}. Using default settings.")
        
        # Determine if we should use parallel processing
        use_parallel, num_workers, log_msg = should_use_parallel(
            cfg=cfg,
            num_items=len(sim_files),
            module_name='OPP Post-Process'
        )
        
        # Get optimization message if not already set
        if 'optimization_msg' not in locals():
            optimization_msg = None
        
        if not use_parallel:
            # Fall back to sequential processing with output control
            output_controller.start_processing(len(sim_files), 1, optimization_msg)
            result = self._post_process_sequential_with_output(cfg, output_controller)
            output_controller.finish_processing()
            return result
        
        # Start processing with output controller
        output_controller.start_processing(len(sim_files), num_workers, optimization_msg)
        
        # Store cfg as instance variable for access in process_single_file
        self.cfg = cfg
        
        # Prepare arguments for each file
        file_args = [(file, idx, cfg) for idx, file in enumerate(sim_files)]
        
        # Process files in parallel
        results = []
        with ProcessPoolExecutor(max_workers=num_workers) as executor:
            # Submit all tasks
            future_to_file = {
                executor.submit(process_single_file, args): args[:2]
                for args in file_args
            }
            
            # Collect results with progress tracking
            for future in as_completed(future_to_file):
                file_name, file_index = future_to_file[future]
                output_controller.file_started(file_name)
                try:
                    result = future.result()
                    results.append(result)
                    if result.get('error'):
                        output_controller.file_completed(file_name, result['error'])
                        self._handle_process_error(file_name, Exception(result['error']), cfg)
                    else:
                        output_controller.file_completed(file_name)
                except Exception as e:
                    output_controller.file_completed(file_name, str(e))
                    logging.error(f"Failed to process {file_name}: {str(e)}")
                    self._handle_process_error(file_name, e, cfg)
                    results.append({
                        'file_name': file_name,
                        'file_index': file_index,
                        'error': str(e)
                    })
        
                
        # Aggregate results
        aggregated = aggregate_results(results, cfg)
        
        self._save_aggregated(aggregated, load_matrix, cfg)
        
        # Finish output control
        output_controller.finish_processing()

        self._raise_if_files_failed(results, cfg)
        return cfg

    def _post_process_sequential_with_output(self, cfg, output_controller):
        """Process simulation files sequentially with output control."""
        load_matrix = ou.get_load_matrix_with_filenames(cfg)
        sim_files = cfg.file_management["input_files"]["sim"]
        
        results = []
        for idx, file_name in enumerate(sim_files):
            output_controller.file_started(file_name)
            try:
                result = process_single_file((file_name, idx, cfg))
                results.append(result)
                if result.get('error'):
                    output_controller.file_completed(file_name, result['error'])
                    self._handle_process_error(file_name, Exception(result['error']), cfg)
                else:
                    output_controller.file_completed(file_name)
            except Exception as e:
                output_controller.file_completed(file_name, str(e))
                logging.error(f"Failed to process {file_name}: {str(e)}")
                self._handle_process_error(file_name, e, cfg)
                results.append({
                    'file_name': file_name,
                    'file_index': idx,
                    'error': str(e)
                })
        
        # Aggregate results
        aggregated = aggregate_results(results, cfg)
        
        self._save_aggregated(aggregated, load_matrix, cfg)

        self._raise_if_files_failed(results, cfg)
        return cfg

    def _post_process_sequential(self, cfg):
        """Process simulation files sequentially (legacy method - consider using post_process instead)."""
        
        # Create output controller for legacy method
        output_controller = OutputController.from_config(cfg)
        
        load_matrix = ou.get_load_matrix_with_filenames(cfg)
        sim_files = cfg.file_management["input_files"]["sim"]
        
        output_controller.start_processing(len(sim_files), 1, None)
        
        # Process files sequentially
        results = []
        for file_index, file_name in enumerate(sim_files):
            try:
                # Use the same process_single_file function as parallel processing
                result = process_single_file((file_name, file_index, cfg))
                results.append(result)
                
                if result.get('error'):
                    output_controller.file_completed(file_name, result['error'])
                    self._handle_process_error(file_name, Exception(result['error']), cfg)
                else:
                    output_controller.file_completed(file_name)
                    
            except Exception as e:
                logging.error(f"Failed to process {file_name}: {str(e)}")
                self._handle_process_error(file_name, e, cfg)
                results.append({
                    'file_name': file_name,
                    'file_index': file_index,
                    'error': str(e)
                })
        
        # Use the same aggregation function as parallel processing
        aggregated = aggregate_results(results, cfg)
        
        self._save_aggregated(aggregated, load_matrix, cfg)
        
        # Finish output control
        output_controller.finish_processing()

        self._raise_if_files_failed(results, cfg)
        return cfg

    def get_cfg_with_linked_statistics_master_data(self, cfg):
        if "linked_statistics_settings_master" in cfg:
            linked_statistics_settings_master = cfg[
                "linked_statistics_settings_master"
            ].copy()
            linked_statistics_settings = cfg["linked_statistics_settings"]

            for group_index in range(0, len(linked_statistics_settings["groups"])):
                group = linked_statistics_settings["groups"][group_index].copy()

                if "Columns" in linked_statistics_settings_master["groups"][0]:
                    for column_index in range(0, len(group["Columns"])):
                        column = group["Columns"][column_index].copy()
                        column = update_deep_dictionary(
                            linked_statistics_settings_master["groups"][group_index][
                                "Columns"
                            ][0],
                            column,
                        )
                        group["Columns"][column_index] = copy.deepcopy(column)

                group = update_deep_dictionary(
                    linked_statistics_settings_master["groups"][group_index], group
                )
                linked_statistics_settings["groups"][group_index] = copy.deepcopy(group)

            cfg["linked_statistics_settings"] = copy.deepcopy(
                linked_statistics_settings
            )

    def get_cfg_with_time_series_master_data(self, cfg):
        if "time_series_settings_master" in cfg:
            time_series_settings_master = cfg["time_series_settings_master"].copy()
            time_series_settings = cfg["time_series_settings"]

            for group_index in range(0, len(time_series_settings["groups"])):
                group = time_series_settings["groups"][group_index].copy()

                if "Columns" in time_series_settings_master["groups"][0]:
                    for column_index in range(0, len(group["Columns"])):
                        column = group["Columns"][column_index].copy()
                        column = update_deep_dictionary(
                            time_series_settings_master["groups"][group_index][
                                "Columns"
                            ][0],
                            column,
                        )
                        group["Columns"][column_index] = copy.deepcopy(column)

                group = update_deep_dictionary(
                    time_series_settings_master["groups"][group_index], group
                )
                time_series_settings["groups"][group_index] = copy.deepcopy(group)

            cfg["time_series_settings"] = copy.deepcopy(time_series_settings)

    def get_cfg_with_summary_master_data(self, cfg):
        if "summary_settings_master" in cfg:
            summary_settings_master = cfg["summary_settings_master"].copy()
            summary_settings_master_keys = summary_settings_master.keys()
            summary_settings_master_non_groups = summary_settings_master.copy()
            if "groups" in summary_settings_master_keys:
                summary_settings_master_non_groups.pop("groups")
            cfg["summary_settings"] = update_deep_dictionary(
                summary_settings_master_non_groups, cfg["summary_settings"]
            )
            summary_settings = cfg["summary_settings"]

            for group_index in range(0, len(summary_settings["groups"])):
                group = summary_settings["groups"][group_index].copy()

                if "Columns" in summary_settings_master["groups"][0]:
                    for column_index in range(0, len(group["Columns"])):
                        column = group["Columns"][column_index].copy()
                        column = update_deep_dictionary(
                            summary_settings_master["groups"][group_index]["Columns"][
                                0
                            ],
                            column,
                        )
                        group["Columns"][column_index] = copy.deepcopy(column)

                group = update_deep_dictionary(
                    summary_settings_master["groups"][group_index], group
                )
                summary_settings["groups"][group_index] = copy.deepcopy(group)

            cfg["summary_settings"] = copy.deepcopy(summary_settings)
