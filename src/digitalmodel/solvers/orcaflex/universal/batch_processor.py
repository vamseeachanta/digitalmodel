"""
Batch Processing System
=======================

Manage batch processing with resource optimization and parallel execution.
"""

import os
import time
import logging
from pathlib import Path
from typing import List, Dict, Optional, Callable, Any
from concurrent.futures import ThreadPoolExecutor, as_completed
from threading import Lock
import psutil
from digitalmodel.solvers.orcaflex.core.mock_artifacts import write_mock_artifact
from digitalmodel.solvers.orcaflex.run_to_sim import _solver_threads

from digitalmodel.solvers.orcaflex.run_state import check_simulation, check_statics
from digitalmodel.solvers.orcaflex.file_size_optimizer import FileSizeOptimizer
from digitalmodel.solvers.orcaflex.simulation_stages import (
    set_main_stage_duration,
    stage_durations,
)

logger = logging.getLogger(__name__)


VALID_ANALYSIS_TYPES = ('static', 'dynamic', 'both')


def split_output_collisions(model_files: List[Path]):
    """Keep the first model per output name; fail the others (#4957).

    Every model writes ``<stem>.sim`` in one output folder, so a second
    model with the same stem would replace the first result.
    """
    kept, failed, owner = [], [], {}
    for model in model_files:
        first = owner.get(model.stem.lower())
        if first is None:
            owner[model.stem.lower()] = model
            kept.append(model)
            continue
        failed.append({
            'model': model.name,
            'input': str(model),
            'success': False,
            'sim_file': None,
            'error': (f"not run: {model.stem}.sim is also the output of {first}; "
                      "rename one model or use separate output folders"),
            'duration': 0,
        })
    return kept, failed


def record_result(status_reporter: Any, result: Dict, model_name: str) -> None:
    """Record one model result on a status reporter (both run paths)."""
    if hasattr(status_reporter, 'log_result'):
        status_reporter.log_result(
            model_name,
            bool(result.get('success')),
            sim_file=result.get('sim_file'),
            error=result.get('error'),
            duration=result.get('duration', 0) or 0,
        )
    if hasattr(status_reporter, 'current_model'):
        status_reporter.current_model = model_name


def solve_model(model_path: Path,
                output_directory: Path,
                analysis_type: str = 'static',
                simulation_time: Optional[float] = None,
                mock_mode: bool = False,
                solver_threads: Optional[int] = None) -> Dict:
    """Load, solve and save one model.  The one solve used by both the
    parallel and the sequential path of the universal runner (#4957).

    ``analysis_type`` is 'static' (statics only), 'dynamic' (dynamic
    simulation, which OrcaFlex starts from statics) or 'both' (statics,
    checked, then the simulation).  A ``simulation_time`` that cannot be
    written to the model is an error, not a warning: the model is not run
    with a duration the caller did not ask for.

    The duration is written to stage 1, the main stage; stage 0 is the
    build-up stage and keeps the model's value (``simulation_stages``).
    Without ``simulation_time`` the model runs its own stages.  The result
    lists the durations that were run in ``stage_durations``.

    ``solver_threads`` is the native thread count per model (#2130): a whole
    positive real scalar, Python or NumPy, passed to
    ``Model(threadCount=...)`` and checked against the readback before any
    solve. Booleans, NaN, infinities, masked values, complex, text, datetimes
    and timedeltas raise. None keeps the OrcFxAPI default, which Orcina
    documents as the number of processing cores.
    """
    solver_threads = _solver_threads(solver_threads)
    model_path = Path(model_path)
    output_directory = Path(output_directory)
    result = {
        'model': model_path.name,
        'input': str(model_path),
        'success': False,
        'sim_file': None,
        'error': None,
        'duration': 0,
        'mock': mock_mode,
        'analysis_type': analysis_type,
        'stage_durations': None,
        'solver_threads_requested': solver_threads,
    }
    start_time = time.time()

    try:
        if analysis_type not in VALID_ANALYSIS_TYPES:
            raise ValueError(
                f"analysis_type must be one of {VALID_ANALYSIS_TYPES}, got {analysis_type!r}"
            )
        if mock_mode:
            time.sleep({'static': 0.1, 'dynamic': 0.2, 'both': 0.3}[analysis_type])
            # #1631 D6: a mock artifact must not sit at the real artifact
            # path where a consumer globbing *.sim would find it.
            sim_file = write_mock_artifact(
                output_directory / f"{model_path.stem}.sim",
                model_path.name,
                f"analysis: {analysis_type}",
            )
            result['sim_file'] = str(sim_file)
            result['success'] = True
        else:
            import OrcFxAPI

            if model_path.suffix.lower() not in ('.yml', '.yaml', '.dat'):
                raise ValueError(f"Unsupported file type: {model_path.suffix}")
            logger.debug(f"Loading model: {model_path}")
            model = OrcFxAPI.Model(
                str(model_path),
                **({} if solver_threads is None else {'threadCount': solver_threads}),
            )
            if solver_threads is not None:
                observed = int(model.threadCount)
                if observed != solver_threads:
                    raise RuntimeError(f"OrcaFlex thread count {observed} != {solver_threads}")
                result['solver_threads'] = observed

            if analysis_type in ('dynamic', 'both') and simulation_time is not None:
                try:
                    set_main_stage_duration(model['General'], simulation_time)
                except Exception as e:
                    raise ValueError(
                        f"simulation_time={simulation_time} was not applied to "
                        f"{model_path.name}: {e}"
                    ) from e

            if analysis_type in ('static', 'both'):
                model.CalculateStatics()
                # #3838: the state is the only signal of a diverged solve,
                # and it is read before the .sim is saved as a success.
                check_statics(model, context=str(model_path))

            if analysis_type in ('dynamic', 'both'):
                model.RunSimulation()
                check_simulation(model, context=str(model_path))
                if not model.simulationComplete:
                    raise RuntimeError("Simulation stopped before completion")
                try:
                    result['stage_durations'] = stage_durations(model['General'])
                except Exception as e:
                    logger.warning(f"Stage durations of {model_path.name} not read: {e}")

            sim_file = output_directory / f"{model_path.stem}.sim"
            model.SaveSimulation(str(sim_file))
            result['sim_file'] = str(sim_file)
            result['success'] = True
    except Exception as e:
        result['error'] = str(e)
        logger.debug(f"Error processing {model_path.name}: {e}")

    result['duration'] = time.time() - start_time
    return result


class BatchProcessor:
    """
    Manage batch processing with resource optimization.
    
    Features:
    - Parallel processing with ThreadPoolExecutor
    - Adaptive worker scaling based on system resources
    - Chunk-based processing for large batches
    - Progress tracking and reporting
    - Resource monitoring
    """
    
    def __init__(self, 
                 max_workers: int = 30,
                 mock_mode: bool = False,
                 chunk_size: Optional[int] = None,
                 solver_threads: Optional[int] = None):
        """
        Initialize the batch processor.
        
        Args:
            max_workers: Maximum number of parallel workers
            mock_mode: If True, simulate processing without OrcaFlex
            chunk_size: Size of chunks for batch processing (None for auto)
            solver_threads: Native threads per model (``solve_model``); each
                worker runs that many, so the pool size alone sets no budget
        """
        self.solver_threads = _solver_threads(solver_threads)
        self.max_workers = max_workers
        self.mock_mode = mock_mode
        self.chunk_size = chunk_size
        self.lock = Lock()
        
        # Performance tracking
        self.start_time = None
        self.completed_count = 0
        self.total_count = 0
        
        # Results storage
        self.results = []
        self.successful = 0
        self.failed = 0
        
        # System resource monitoring
        self.cpu_count = os.cpu_count() or 1
        self.memory_gb = psutil.virtual_memory().total / (1024**3)
        
        logger.info(f"BatchProcessor initialized")
        logger.info(f"System: {self.cpu_count} CPUs, {self.memory_gb:.1f}GB RAM")
        
    def process_batch(self,
                     models: List[Path],
                     output_directory: Path,
                     processor_func: Optional[Callable] = None,
                     status_reporter: Optional[Any] = None,
                     **kwargs) -> List[Dict]:
        """
        Process models in optimized batches.
        
        Args:
            models: List of model paths to process
            output_directory: Directory for output files
            processor_func: Custom processing function (optional)
            status_reporter: Status reporter for progress updates
            **kwargs: Additional arguments for processing
        
        Returns:
            List of result dictionaries
        """
        if hasattr(status_reporter, 'reset'):
            status_reporter.reset()
        if not models:
            logger.warning("No models to process")
            return []
        
        self.start_time = time.time()
        self.total_count = len(models)
        self.completed_count = 0
        self.results = []
        self.successful = 0
        self.failed = 0
        
        # Determine optimal worker count (now considers file sizes)
        optimal_workers = self._calculate_optimal_workers(len(models), models)
        
        logger.info("=" * 80)
        logger.info("BATCH PROCESSING - STARTING")
        logger.info(f"Total models: {len(models)}")
        logger.info(f"Parallel workers: {optimal_workers}")
        logger.info(f"Output directory: {output_directory}")
        logger.info(f"Mode: {'MOCK' if self.mock_mode else 'REAL'}")
        logger.info("=" * 80)
        
        # Initialize status reporter if provided
        if status_reporter:
            status_reporter.total = len(models)
            status_reporter.start_time = self.start_time
        
        # Determine processing function
        if processor_func is None:
            processor_func = self._default_processor
            models, collisions = split_output_collisions(models)
        else:
            collisions = []
        
        # Process in chunks if specified
        if self.chunk_size:
            results = self._process_in_chunks(
                models, output_directory, processor_func, 
                optimal_workers, status_reporter, **kwargs
            )
        else:
            results = self._process_parallel(
                models, output_directory, processor_func,
                optimal_workers, status_reporter, **kwargs
            )
        
        for failure in collisions:
            self._handle_result(failure, Path(failure['input']), status_reporter)
            results.append(failure)

        # Final summary
        total_time = time.time() - self.start_time
        self._display_summary(total_time)
        
        return results
    
    def _calculate_optimal_workers(self, model_count: int, models: Optional[List[Path]] = None) -> int:
        """
        Calculate optimal worker count based on system resources and file sizes.
        
        Args:
            model_count: Number of models to process
            models: Optional list of model paths for file size analysis
        
        Returns:
            Optimal number of workers
        """
        # Try to use file size optimization if models provided
        if models and len(models) > 0:
            try:
                # Check if these are .sim files or similar large files
                sample_file = str(models[0])
                if any(sample_file.endswith(ext) for ext in ['.sim', '.dat', '.yml']):
                    # Use file size optimizer for intelligent thread allocation
                    optimizer = FileSizeOptimizer(use_aggressive=True)
                    file_paths = [str(m) for m in models]
                    optimal, reason = optimizer.get_optimal_threads(
                        file_paths,
                        max_allowed=self.max_workers
                    )
                    logger.info(f"[Auto-Optimization] {reason}")
                    return optimal
            except Exception as e:
                logger.debug(f"File size optimization not applicable: {e}")
        
        # Fallback to original logic
        workers = self.max_workers
        
        # Limit by model count (no point having more workers than models)
        workers = min(workers, model_count)
        
        # Limit by CPU count (typically 2x CPU count is good for I/O bound tasks)
        workers = min(workers, self.cpu_count * 2)
        
        # Limit by memory (assume ~2GB per OrcaFlex instance)
        if not self.mock_mode:
            memory_limited_workers = int(self.memory_gb / 2)
            workers = min(workers, max(1, memory_limited_workers))
        
        # Check current system load
        try:
            cpu_percent = psutil.cpu_percent(interval=0.1)
            if cpu_percent > 80:
                # System is already loaded, reduce workers
                workers = max(1, workers // 2)
                logger.info(f"High CPU load detected ({cpu_percent}%), reducing workers")
        except:
            pass
        
        return max(1, workers)
    
    def _process_parallel(self,
                         models: List[Path],
                         output_directory: Path,
                         processor_func: Callable,
                         workers: int,
                         status_reporter: Optional[Any],
                         **kwargs) -> List[Dict]:
        """Process models in parallel."""
        results = []
        
        with ThreadPoolExecutor(max_workers=workers) as executor:
            # Submit all tasks
            future_to_model = {
                executor.submit(
                    processor_func, 
                    model, 
                    output_directory,
                    **kwargs
                ): model
                for model in models
            }
            
            # Process completed tasks
            for future in as_completed(future_to_model):
                model = future_to_model[future]
                
                try:
                    result = future.result()
                    self._handle_result(result, model, status_reporter)
                    results.append(result)
                    
                except Exception as e:
                    error_result = self._create_error_result(model, str(e))
                    self._handle_result(error_result, model, status_reporter)
                    results.append(error_result)
        
        return results
    
    def _process_in_chunks(self,
                          models: List[Path],
                          output_directory: Path,
                          processor_func: Callable,
                          workers: int,
                          status_reporter: Optional[Any],
                          **kwargs) -> List[Dict]:
        """Process models in chunks."""
        results = []
        chunk_size = self.chunk_size or workers * 2
        
        for i in range(0, len(models), chunk_size):
            chunk = models[i:i + chunk_size]
            logger.info(f"Processing chunk {i//chunk_size + 1}: {len(chunk)} models")
            
            chunk_results = self._process_parallel(
                chunk, output_directory, processor_func,
                workers, status_reporter, **kwargs
            )
            results.extend(chunk_results)
            
            # Brief pause between chunks to avoid overwhelming the system
            if i + chunk_size < len(models):
                time.sleep(1)
        
        return results
    
    def _default_processor(self, model_path: Path, output_directory: Path, **kwargs) -> Dict:
        """Default model processor: the same solve as the sequential path.

        #4957: this used to load the model and run statics only, whatever
        ``analysis_type`` and ``simulation_time`` asked for.
        """
        return solve_model(
            model_path,
            output_directory,
            analysis_type=kwargs.get('analysis_type', 'static'),
            simulation_time=kwargs.get('simulation_time'),
            mock_mode=self.mock_mode,
            solver_threads=self.solver_threads,
        )

    def _handle_result(self, result: Dict, model: Path, status_reporter: Optional[Any]):
        """Handle a processing result."""
        with self.lock:
            self.completed_count += 1
            
            if result.get('success'):
                self.successful += 1
                status = "OK"
            else:
                self.failed += 1
                status = "FAIL"
            
            # Log progress
            progress = self.completed_count / self.total_count * 100
            elapsed = time.time() - self.start_time
            rate = self.completed_count / elapsed if elapsed > 0 else 0
            
            logger.info(
                f"[{self.completed_count}/{self.total_count}] "
                f"{status} {model.name} "
                f"({result.get('duration', 0):.2f}s) "
                f"[{progress:.1f}% @ {rate:.1f}/s]"
            )
            
            # Update status reporter.  log_result also lists failed models
            # and created .sim files, which the saved report reads (#4957).
            if status_reporter:
                record_result(status_reporter, result, model.name)
                
                if hasattr(status_reporter, 'update_terminal_title'):
                    status_reporter.update_terminal_title()
                if hasattr(status_reporter, 'display_progress'):
                    status_reporter.display_progress()
    
    def _create_error_result(self, model: Path, error: str) -> Dict:
        """Create an error result dictionary."""
        return {
            'model': model.name,
            'input': str(model),
            'success': False,
            'sim_file': None,
            'error': error,
            'duration': 0
        }
    
    def _display_summary(self, total_time: float):
        """Display batch processing summary."""
        logger.info("\n" + "=" * 80)
        logger.info("BATCH PROCESSING - COMPLETE")
        logger.info(f"Total: {self.total_count}")
        logger.info(f"Successful: {self.successful}")
        logger.info(f"Failed: {self.failed}")
        
        if self.total_count > 0:
            success_rate = self.successful / self.total_count * 100
            avg_time = total_time / self.total_count
            logger.info(f"Success Rate: {success_rate:.1f}%")
            logger.info(f"Total Time: {total_time:.2f} seconds")
            logger.info(f"Average Time per Model: {avg_time:.2f} seconds")
            logger.info(f"Processing Rate: {self.total_count/total_time:.1f} models/second")
        
        logger.info("=" * 80)
    
    def get_performance_stats(self) -> Dict:
        """Get performance statistics from the last batch run."""
        if not self.start_time:
            return {}
        
        elapsed = time.time() - self.start_time
        
        return {
            'total_models': self.total_count,
            'completed': self.completed_count,
            'successful': self.successful,
            'failed': self.failed,
            'success_rate': (self.successful / self.total_count * 100) if self.total_count > 0 else 0,
            'total_time': elapsed,
            'avg_time_per_model': elapsed / self.total_count if self.total_count > 0 else 0,
            'processing_rate': self.total_count / elapsed if elapsed > 0 else 0,
        }