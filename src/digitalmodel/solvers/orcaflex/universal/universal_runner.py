"""
Universal OrcaFlex Runner - Main Implementation
===============================================

Core runner class that provides flexible execution of OrcaFlex simulations
from any directory with comprehensive keyword argument support.
"""

import os
import sys
import logging
from pathlib import Path
from typing import List, Dict, Optional, Union, Any
from dataclasses import dataclass
import yaml
import time

from digitalmodel.solvers.orcaflex.core.exceptions import LicenseError



def _mock_mode_requested() -> bool:
    """Whether an unlicensed run was explicitly opted into via the environment.

    Same two switches core/model_interface.py:156-157 reads.
    """
    return any(
        os.environ.get(name, "").lower() in ("1", "true", "yes")
        for name in ("ORCAFLEX_FORCE_MOCK", "ORCAFLEX_SKIP_REAL")
    )


def _orcaflex_api_available() -> bool:
    """Whether OrcFxAPI can be imported here.

    Factored out so the refusal path is testable on any host: a test that only
    passes because OrcFxAPI happens to be missing on the runner proves nothing.
    """
    try:
        import OrcFxAPI  # noqa: F401
    except ImportError:
        return False
    return True

# Setup logging
logger = logging.getLogger(__name__)


@dataclass
class RunResults:
    """Results from a simulation run."""
    total: int = 0
    successful: int = 0
    failed: int = 0
    results: List[Dict] = None
    total_time: float = 0.0
    sim_files_created: List[Path] = None
    error_details: List[Dict] = None
    # Files found by discovery but not run, each with the reason (#4957)
    excluded: List[Dict] = None
    
    def __post_init__(self):
        if self.results is None:
            self.results = []
        if self.sim_files_created is None:
            self.sim_files_created = []
        if self.error_details is None:
            self.error_details = []
        if self.excluded is None:
            self.excluded = []

    @property
    def status(self) -> str:
        """'success' only when at least one model ran and none failed;
        'failed' when any model failed; 'no_models' when nothing ran."""
        if self.total == 0:
            return "no_models"
        if self.failed > 0 or self.successful < self.total:
            return "failed"
        return "success"
    
    @property
    def success_rate(self) -> float:
        """Calculate success rate percentage."""
        return (self.successful / self.total * 100) if self.total > 0 else 0.0


class UniversalOrcaFlexRunner:
    """
    Universal OrcaFlex simulation runner with flexible configuration.
    
    This runner can process OrcaFlex models from any directory with support for:
    - Pattern-based file discovery
    - Batch processing with parallelization
    - Configuration file support
    - Mock mode for testing
    - Real-time status reporting
    """
    
    def __init__(self, 
                 base_dir: Optional[Path] = None,
                 mock_mode: bool = False,
                 max_workers: Optional[int] = None,
                 license_timeout: int = 300,
                 verbose: bool = False,
                 analysis_type: str = 'static',
                 solver_threads: Optional[int] = None):
        """
        Initialize the Universal OrcaFlex Runner.
        
        Args:
            base_dir: Base directory for operations (default: current directory)
            mock_mode: If True, simulate without OrcaFlex license
            max_workers: Maximum number of parallel workers (default 30, or the
                value in the configuration file)
            license_timeout: Timeout for license acquisition in seconds
            verbose: Enable verbose logging
            analysis_type: Type of analysis ('static', 'dynamic', or 'both')
            solver_threads: Native threads per model, forwarded to
                ``solve_model`` on both paths (#2130); None keeps the
                OrcFxAPI default
        """
        from .batch_processor import _solver_threads
        self.solver_threads = _solver_threads(solver_threads)
        self.base_dir = Path(base_dir) if base_dir else Path.cwd()
        # #1631 D4: honour the same explicit env opt-in core/model_interface.py
        # already honours, so unlicensed development has one documented switch
        # across the package. This is an EXPLICIT request, not an inference
        # from a failed import -- the distinction is the whole point of D5.
        self.mock_mode = mock_mode or _mock_mode_requested()
        self._max_workers_given = max_workers is not None
        self.max_workers = 30 if max_workers is None else max_workers
        self.license_timeout = license_timeout
        self.verbose = verbose
        self.analysis_type = analysis_type.lower()
        
        # Validate analysis type
        if self.analysis_type not in ['static', 'dynamic', 'both']:
            raise ValueError(f"Invalid analysis_type: {analysis_type}. Must be 'static', 'dynamic', or 'both'")
        
        # Configure logging
        log_level = logging.DEBUG if verbose else logging.INFO
        logging.basicConfig(
            level=log_level,
            format='%(asctime)s - %(name)s - %(levelname)s - %(message)s',
            datefmt='%H:%M:%S'
        )
        
        # Initialize components (will be imported when needed)
        self._path_resolver = None
        self._model_discovery = None
        self._batch_processor = None
        self._status_reporter = None
        
        # Check OrcaFlex availability
        self._check_orcaflex_availability()
        
        logger.info(f"UniversalOrcaFlexRunner initialized")
        logger.info(f"Base directory: {self.base_dir}")
        logger.info(f"Mock mode: {self.mock_mode}")
        logger.info(f"Max workers: {self.max_workers}")
        logger.info(f"Analysis type: {self.analysis_type}")
    
    def _check_orcaflex_availability(self):
        """Check if OrcaFlex API is available.

        #1631: this used to flip self.mock_mode to True on ImportError, behind
        a caller who had explicitly passed mock_mode=False, and then report
        success for models it never solved. Absence of a license with no
        explicit opt-in is now a refusal.
        """
        if not self.mock_mode:
            self.orcaflex_available = _orcaflex_api_available()
            if not self.orcaflex_available:
                raise LicenseError(
                    "OrcFxAPI is not available on this host, so no model can "
                    "be solved. Run on a licensed OrcaFlex workstation, or "
                    "construct the runner with mock_mode=True to simulate the "
                    "batch explicitly.",
                    error_code="NO_MODULE",
                )
            logger.info("OrcaFlex API available")
        else:
            self.orcaflex_available = False
            logger.info("Running in mock mode")
    
    @property
    def path_resolver(self):
        """Lazy load path resolver."""
        if self._path_resolver is None:
            from .path_resolver import PathResolver
            self._path_resolver = PathResolver()
        return self._path_resolver
    
    @property
    def model_discovery(self):
        """Lazy load model discovery."""
        if self._model_discovery is None:
            from .model_discovery import ModelDiscovery
            self._model_discovery = ModelDiscovery()
        return self._model_discovery
    
    @property
    def batch_processor(self):
        """Lazy load batch processor."""
        if self._batch_processor is None:
            from .batch_processor import BatchProcessor
            self._batch_processor = BatchProcessor(
                max_workers=self.max_workers,
                mock_mode=self.mock_mode,
                solver_threads=self.solver_threads,
            )
        return self._batch_processor
    
    @property
    def status_reporter(self):
        """Lazy load status reporter."""
        if self._status_reporter is None:
            from .status_reporter import StatusReporter
            self._status_reporter = StatusReporter()
        return self._status_reporter
    
    def run(self,
            pattern: Optional[str] = None,
            input_directory: Optional[Union[str, Path]] = None,
            output_directory: Optional[Union[str, Path]] = None,
            models: Optional[List[Union[str, Path]]] = None,
            config_file: Optional[Union[str, Path]] = None,
            recursive: Optional[bool] = None,
            parallel: Optional[bool] = None,
            exclude_patterns: Optional[List[str]] = None,
            analysis_type: Optional[str] = None,
            simulation_time: Optional[float] = None,
            **kwargs) -> RunResults:
        """
        Execute simulations with flexible keyword arguments.
        
        Args:
            pattern: File pattern to match (e.g., "*.yml", "fsts_*.dat")
            input_directory: Directory to search for models
            output_directory: Directory to save .sim files
            models: Specific model files to process
            config_file: Configuration file with processing settings
            recursive: Search directories recursively (default False)
            parallel: Enable parallel processing (default True)
            exclude_patterns: Patterns to exclude from processing
            analysis_type: Override analysis type ('static', 'dynamic', or 'both')
            simulation_time: Duration of the main stage for dynamic analysis
                (seconds); the model's own stages are run when it is not given
            **kwargs: Additional keyword arguments for processing
        
        Returns:
            RunResults: Results of the simulation run
        
        Examples:
            # Pattern-based processing
            results = runner.run(pattern="fsts_*.yml", input_directory="./models")
            
            # Specific files
            results = runner.run(models=["model1.yml", "model2.yml"])
            
            # Configuration file
            results = runner.run(config_file="batch_config.yml")
        """
        logger.info("=" * 80)
        logger.info("UNIVERSAL ORCAFLEX RUNNER - STARTING")
        logger.info("=" * 80)
        
        start_time = time.time()
        
        # Values from the configuration file; arguments override them (#4957)
        if config_file:
            config = self._load_config(config_file)
            analysis_type = analysis_type or config.pop('analysis_type', None)
            if simulation_time is None:
                simulation_time = config.pop('simulation_time', None)
            pattern = pattern if pattern is not None else config.get('pattern')
            input_directory = input_directory or config.get('input_directory')
            output_directory = output_directory or config.get('output_directory')
            models = models or config.get('models')
            recursive = config.get('recursive') if recursive is None else recursive
            parallel = config.get('parallel') if parallel is None else parallel
            if exclude_patterns is None:
                exclude_patterns = config.get('exclude_patterns')
            if config.get('max_workers') and not self._max_workers_given:
                self.max_workers = int(config['max_workers'])
                self.batch_processor.max_workers = self.max_workers
            known = {'analysis_type', 'simulation_time', 'pattern', 'input_directory',
                     'output_directory', 'models', 'recursive', 'parallel',
                     'exclude_patterns', 'max_workers'}
            unread = sorted(set(config) - known)
            if unread:
                raise ValueError(f"Unknown processing settings in {config_file}: {', '.join(unread)}")
        recursive = bool(recursive)
        parallel = True if parallel is None else bool(parallel)
        
        # Use provided analysis_type or default from init
        current_analysis_type = analysis_type or self.analysis_type
        if current_analysis_type not in ['static', 'dynamic', 'both']:
            raise ValueError(f"Invalid analysis_type: {current_analysis_type}")
        
        # Add to kwargs for passing to processing methods
        kwargs['analysis_type'] = current_analysis_type
        kwargs['simulation_time'] = simulation_time
        
        # Resolve directories
        input_dir = self.path_resolver.resolve_path(
            input_directory or self.base_dir
        )
        output_dir = self.path_resolver.resolve_path(
            output_directory or input_dir / "sim"
        )
        
        # Ensure output directory exists
        output_dir.mkdir(parents=True, exist_ok=True)
        
        # Discover models to process
        excluded: List[Dict] = []
        if models:
            # Specific models provided
            model_files = [self.path_resolver.resolve_path(m) for m in models]
            logger.info(f"Processing {len(model_files)} specified models")
        else:
            # Discover models based on pattern
            model_files = self.model_discovery.find_models(
                directory=input_dir,
                pattern=pattern or "*.yml",
                recursive=recursive,
                exclude_patterns=exclude_patterns
            )
            logger.info(f"Discovered {len(model_files)} models matching pattern")
            # #4957: files left out by discovery are listed, not hidden
            excluded = list(getattr(self.model_discovery, 'exclusions', []))
            for entry in excluded:
                logger.warning(f"Not run: {entry['model']} ({entry['reason']})")
        
        report_path = kwargs.pop('report_path', None)
        if report_path is not None:
            from ..core.mock_artifacts import mock_artifact_path
            from .model_discovery import ModelDiscovery

            report = Path(report_path).resolve()
            protected = set(model_files)
            if config_file:
                protected.add(self.path_resolver.resolve_path(config_file))
            for model in model_files:
                sim = output_dir / f"{model.stem}.sim"
                protected.add(sim)
                if self.mock_mode:
                    protected.add(mock_artifact_path(sim))
            # An existing model or simulation file is never a report target,
            # even when discovery left it out or found nothing (#9060 r2).
            if report.is_file() and (report.suffix.lower()
                                     in ModelDiscovery.ORCAFLEX_EXTENSIONS):
                raise ValueError("Report path is an existing model or simulation file")
            if any(report == path.resolve() or
                   (report.exists() and path.exists() and report.samefile(path))
                   for path in protected):
                raise ValueError("Report path conflicts with an input or simulation output")

        if kwargs.pop('test_mode', False):
            model_files = model_files[:3]
        status_reporter = kwargs.pop('status_reporter', self.status_reporter)
        if not model_files:
            if hasattr(status_reporter, 'reset'):
                status_reporter.reset()
            if status_reporter is not None:
                status_reporter.excluded_models = excluded
            logger.warning("No models found to process")
            return RunResults(total=0, excluded=excluded)
        
        # Display models to process
        logger.info(f"\nModels to process: {len(model_files)}")
        for i, model in enumerate(model_files[:5], 1):
            logger.info(f"  {i}. {model.name}")
        if len(model_files) > 5:
            logger.info(f"  ... and {len(model_files) - 5} more")
        
        # Process models.  Both paths use the same solve function
        # (batch_processor.solve_model) and update the status reporter (#4957).
        from .batch_processor import split_output_collisions
        model_files, collisions = split_output_collisions(model_files)
        if parallel and len(model_files) > 1:
            results = self.batch_processor.process_batch(
                models=model_files,
                output_directory=output_dir,
                status_reporter=status_reporter,
                **kwargs
            )
        else:
            # Sequential processing
            results = self._process_sequential(
                model_files, output_dir, status_reporter=status_reporter, **kwargs
            )
        
        if status_reporter is not None:
            status_reporter.excluded_models = excluded

        # Models left out because their .sim would replace another model's
        results = list(results) + collisions
        if status_reporter is not None and collisions:
            from .batch_processor import record_result
            status_reporter.total += len(collisions)
            for result in collisions:
                record_result(status_reporter, result, result['model'])
        
        # Generate summary
        total_time = time.time() - start_time
        run_results = self._create_run_results(results, total_time)
        run_results.excluded = excluded
        
        # Display summary
        self._display_summary(run_results)
        
        return run_results
    
    def _load_config(self, config_file: Union[str, Path]) -> Dict:
        """Load configuration from YAML file."""
        config_path = self.path_resolver.resolve_path(config_file)
        
        if not config_path.exists():
            raise FileNotFoundError(f"Configuration file not found: {config_path}")
        
        with open(config_path, 'r') as f:
            config = yaml.safe_load(f)
        
        logger.info(f"Loaded configuration from: {config_path}")
        if (config or {}).get('options'):
            logger.warning(f"The 'options' section of {config_path} is not applied; "
                           "use the command line flags")
        return dict((config or {}).get('processing') or {})
    
    def _process_sequential(self, 
                          model_files: List[Path], 
                          output_dir: Path,
                          status_reporter: Optional[Any] = None,
                          **kwargs) -> List[Dict]:
        """Process models sequentially."""
        from .batch_processor import record_result

        results = []
        if status_reporter is not None:
            if hasattr(status_reporter, 'reset'):
                status_reporter.reset()
            status_reporter.total = len(model_files)
            status_reporter.start_time = time.time()
        
        for i, model_file in enumerate(model_files, 1):
            logger.info(f"Processing [{i}/{len(model_files)}]: {model_file.name}")
            
            # Process single model
            result = self._process_single_model(model_file, output_dir, **kwargs)
            results.append(result)
            if status_reporter is not None:
                record_result(status_reporter, result, model_file.name)
            
            # Update status
            if result['success']:
                logger.info(f"  OK: Success: {result.get('sim_file', 'N/A')}")
            else:
                logger.error(f"  FAIL: {result.get('error', 'Unknown error')}")
        
        return results
    
    def _process_single_model(self, 
                            model_file: Path, 
                            output_dir: Path,
                            **kwargs) -> Dict:
        """Process a single model file with the shared solve function."""
        from .batch_processor import solve_model

        return solve_model(
            model_file,
            output_dir,
            analysis_type=kwargs.get('analysis_type', 'static'),
            simulation_time=kwargs.get('simulation_time'),
            mock_mode=self.mock_mode,
            solver_threads=self.solver_threads,
        )
    
    def _create_run_results(self, results: List[Dict], total_time: float) -> RunResults:
        """Create RunResults from processing results."""
        run_results = RunResults(
            total=len(results),
            successful=sum(1 for r in results if r.get('success', False)),
            failed=sum(1 for r in results if not r.get('success', False)),
            results=results,
            total_time=total_time
        )
        
        # Extract sim files and errors
        for result in results:
            if result.get('success') and result.get('sim_file'):
                run_results.sim_files_created.append(Path(result['sim_file']))
            elif not result.get('success'):
                run_results.error_details.append({
                    'model': result.get('model', 'Unknown'),
                    'error': result.get('error', 'Unknown error')
                })
        
        return run_results
    
    def _display_summary(self, results: RunResults):
        """Display summary of run results."""
        logger.info("\n" + "=" * 80)
        logger.info("UNIVERSAL ORCAFLEX RUNNER - SUMMARY")
        logger.info("=" * 80)
        logger.info(f"Total Models: {results.total}")
        logger.info(f"Successful: {results.successful}")
        logger.info(f"Failed: {results.failed}")
        logger.info(f"Success Rate: {results.success_rate:.1f}%")
        logger.info(f"Total Time: {results.total_time:.2f} seconds")
        
        if results.total > 0:
            avg_time = results.total_time / results.total
            logger.info(f"Average Time per Model: {avg_time:.2f} seconds")
        
        if results.sim_files_created:
            logger.info(f"\nSimulation Files Created: {len(results.sim_files_created)}")
            for sim_file in results.sim_files_created[:5]:
                logger.info(f"  - {sim_file.name}")
            if len(results.sim_files_created) > 5:
                logger.info(f"  ... and {len(results.sim_files_created) - 5} more")
        
        if results.error_details:
            logger.error(f"\nFailed Models: {len(results.error_details)}")
            for error in results.error_details[:3]:
                logger.error(f"  - {error['model']}: {error['error'][:50]}...")
            if len(results.error_details) > 3:
                logger.error(f"  ... and {len(results.error_details) - 3} more")
        
        logger.info("=" * 80)