"""
OrcFxAPI Abstraction Layer

This module provides a comprehensive abstraction layer over the OrcFxAPI,
offering consistent error handling, progress tracking, and mock support for testing.
"""

import os
import re
import time
from pathlib import Path
from typing import Any, Dict, List, Optional, Union, Callable, Iterator
from dataclasses import dataclass, field
from datetime import datetime
from contextlib import contextmanager
from enum import Enum
import threading
from concurrent.futures import ThreadPoolExecutor, Future

from .interfaces import ModelInterface, ResultInterface
from .exceptions import (
    OrcaFlexError,
    ModelError,
    LicenseError,
    AnalysisError,
    FileError,
    TimeoutError
)
from .logging_config import LoggerMixin, OrcaFlexLogger
from .mock_artifacts import write_mock_artifact
from .configuration import OrcaFlexConfig, AnalysisType


# Access to OrcFxAPI, or None where it is not installed.
# #3838: routed through the facade instead of `import OrcFxAPI`. A module-scope
# import binds the DLL before OrcFxAPIConfig.setLibPath() can select a version.
from ..orcaflex_api import available as _orcaflex_available
from ..orcaflex_api import lazy_api as _lazy_orcaflex_api
from ..run_state import check_simulation, check_statics, state_name
from ..simulation_stages import has_build_up, set_main_stage_duration, stage_durations

ORCFXAPI_AVAILABLE = _orcaflex_available()
OrcFxAPI = _lazy_orcaflex_api() if ORCFXAPI_AVAILABLE else None


class ModelState(Enum):
    """Enumeration of model states."""
    UNINITIALIZED = "uninitialized"
    LOADED = "loaded"
    STATIC_COMPLETE = "static_complete"
    DYNAMIC_COMPLETE = "dynamic_complete"
    FAILED = "failed"


class ProgressState(Enum):
    """Progress tracking states."""
    NOT_STARTED = "not_started"
    INITIALIZING = "initializing"
    RUNNING = "running"
    FINALIZING = "finalizing"
    COMPLETE = "complete"
    CANCELLED = "cancelled"
    ERROR = "error"


@dataclass
class AnalysisProgress:
    """Progress tracking for analysis operations."""
    state: ProgressState = ProgressState.NOT_STARTED
    current_step: int = 0
    total_steps: int = 0
    percent_complete: float = 0.0
    message: str = ""
    start_time: Optional[datetime] = None
    end_time: Optional[datetime] = None
    errors: List[str] = field(default_factory=list)
    
    def update(self, 
               step: Optional[int] = None,
               message: Optional[str] = None,
               state: Optional[ProgressState] = None) -> None:
        """Update progress information."""
        if step is not None:
            self.current_step = step
            if self.total_steps > 0:
                self.percent_complete = (step / self.total_steps) * 100
        
        if message is not None:
            self.message = message
        
        if state is not None:
            self.state = state
            if state == ProgressState.RUNNING and self.start_time is None:
                self.start_time = datetime.now()
            elif state in [ProgressState.COMPLETE, ProgressState.ERROR, ProgressState.CANCELLED]:
                self.end_time = datetime.now()
    
    @property
    def elapsed_time(self) -> Optional[float]:
        """Get elapsed time in seconds."""
        if self.start_time is None:
            return None
        
        end = self.end_time or datetime.now()
        return (end - self.start_time).total_seconds()
    
    @property
    def is_complete(self) -> bool:
        """Check if analysis is complete."""
        return self.state in [ProgressState.COMPLETE, ProgressState.ERROR, ProgressState.CANCELLED]


@dataclass
class ModelResult:
    """Container for model analysis results."""
    state: ModelState
    static_results: Optional[Dict[str, Any]] = None
    dynamic_results: Optional[Dict[str, Any]] = None
    warnings: List[str] = field(default_factory=list)
    errors: List[str] = field(default_factory=list)
    metadata: Dict[str, Any] = field(default_factory=dict)
    
    def to_dict(self) -> Dict[str, Any]:
        """Convert to dictionary representation."""
        return {
            'state': self.state.value,
            'static_results': self.static_results,
            'dynamic_results': self.dynamic_results,
            'warnings': self.warnings,
            'errors': self.errors,
            'metadata': self.metadata
        }


class OrcaFlexModelWrapper(LoggerMixin):
    """
    Wrapper for OrcFxAPI.Model providing consistent interface and error handling.
    
    This class abstracts all OrcFxAPI interactions, providing:
    - Consistent error handling with detailed context
    - Progress tracking for long-running operations
    - License checking and validation
    - Mock support for testing without OrcaFlex
    """
    
    def __init__(self, 
                 config: Optional[OrcaFlexConfig] = None,
                 use_mock: bool = False,
                 progress_callback: Optional[Callable[[AnalysisProgress], None]] = None):
        """
        Initialize the model wrapper.
        
        Args:
            config: Configuration object
            use_mock: Force use of mock implementation
            progress_callback: Callback for progress updates
        """
        self.config = config or OrcaFlexConfig()
        
        # Check environment variables for test control
        force_mock = os.environ.get('ORCAFLEX_FORCE_MOCK', '').lower() in ('1', 'true', 'yes')
        skip_real = os.environ.get('ORCAFLEX_SKIP_REAL', '').lower() in ('1', 'true', 'yes')
        
        # Determine mock usage with environment variable override
        # #1631: mock mode must be asked for, never inferred from a failed
        # import. This line used to fall back to mock whenever the OrcFxAPI
        # availability flag was false, which forced mock exactly when the
        # module was missing -- and so made the NO_MODULE LicenseError below
        # provably dead code. The explicit opt-ins (this argument and the two
        # env vars) all survive.
        if not isinstance(use_mock, bool):
            raise ValueError("use_mock must be a boolean")
        if force_mock or skip_real:
            self.use_mock = True
        else:
            self.use_mock = use_mock
        
        self.progress_callback = progress_callback
        
        self._model = None
        self._state = ModelState.UNINITIALIZED
        self._progress = AnalysisProgress()
        self._file_path: Optional[Path] = None
        
        # Initialize logger
        self.log_info(f"Initialized OrcaFlexModelWrapper (mock={self.use_mock})")
        
        # Check license if using real OrcFxAPI
        if not self.use_mock:
            self._check_license()
    
    def _check_license(self) -> None:
        """Check OrcaFlex license availability."""
        try:
            if not ORCFXAPI_AVAILABLE:
                raise LicenseError(
                    "OrcFxAPI module not available",
                    error_code="NO_MODULE",
                    suggestions=["Install OrcaFlex", "Use mock mode for testing"]
                )
            
            # Try to create a model to check license
            test_model = OrcFxAPI.Model()
            del test_model
            self.log_info("OrcaFlex license check passed")
            
        except LicenseError:
            # #1631: a missing MODULE is not an unavailable license server.
            # Rewriting NO_MODULE into NO_LICENSE below sent the reader to
            # check a license server that was never the problem.
            raise
        except Exception as e:
            if "license" in str(e).lower() or "OrcFxAPI" not in str(e):
                raise LicenseError(
                    f"OrcaFlex license not available: {e}",
                    error_code="NO_LICENSE",
                    suggestions=[
                        "Check license server connection",
                        "Verify license is available",
                        "Use mock mode for testing"
                    ]
                )
            raise
    
    @contextmanager
    def _error_handler(self, operation: str):
        """Context manager for consistent error handling."""
        try:
            yield
        except LicenseError:
            raise
        except FileError:
            raise
        except Exception as e:
            self.log_error(f"Error during {operation}: {e}", exc_info=True)
            self._state = ModelState.FAILED
            raise ModelError(
                f"Model operation failed: {operation}",
                error_code="MODEL_ERROR",
                context={
                    'operation': operation,
                    'error': str(e),
                    'state': self._state.value
                }
            )
    
    def _update_progress(self, 
                        step: Optional[int] = None,
                        message: Optional[str] = None,
                        state: Optional[ProgressState] = None) -> None:
        """Update and notify progress."""
        self._progress.update(step, message, state)
        
        if self.progress_callback:
            self.progress_callback(self._progress)
        
        if message:
            self.log_info(f"Progress: {message}")
    
    def load_file(self, file_path: Union[str, Path]) -> None:
        """
        Load an OrcaFlex model file.
        
        Args:
            file_path: Path to .dat, .sim, or .yml file
            
        Raises:
            FileError: If file doesn't exist or is invalid
            ModelError: If loading fails
        """
        file_path = Path(file_path)
        
        if not file_path.exists():
            raise FileError(
                f"Model file not found: {file_path}",
                error_code="FILE_NOT_FOUND",
                suggestions=["Check file path", "Verify file exists"]
            )
        
        valid_extensions = {'.dat', '.sim', '.yml', '.yaml'}
        if file_path.suffix.lower() not in valid_extensions:
            raise FileError(
                f"Invalid file extension: {file_path.suffix}",
                error_code="INVALID_EXTENSION",
                context={'valid_extensions': list(valid_extensions)}
            )
        
        with self._error_handler(f"loading file {file_path.name}"):
            self._update_progress(
                state=ProgressState.INITIALIZING,
                message=f"Loading {file_path.name}"
            )
            
            self._model = MockOrcaFlexModel() if self.use_mock else OrcFxAPI.Model()
            self._state = ModelState.LOADED
            if not self.use_mock and file_path.suffix.lower() == ".sim":
                self._model.LoadSimulation(str(file_path))
                state = state_name(self._model)
                if state == "InStaticState":
                    self._state = ModelState.STATIC_COMPLETE
                elif state == "SimulationStopped" and self._model.simulationComplete:
                    self._state = ModelState.DYNAMIC_COMPLETE
            else:
                self._model.LoadData(str(file_path))
            self._file_path = file_path
            
            self._update_progress(
                state=ProgressState.COMPLETE,
                message=f"Successfully loaded {file_path.name}"
            )
            
            self.log_info(f"Model loaded from {file_path}")
    
    def validate_model(self) -> List[str]:
        """
        Validate the loaded model.
        
        Returns:
            List of validation warnings
            
        Raises:
            ModelError: If model not loaded
        """
        if self._state == ModelState.UNINITIALIZED:
            raise ModelError(
                "No model loaded for validation",
                error_code="NO_MODEL",
                suggestions=["Load a model file first"]
            )
        
        warnings = []
        
        with self._error_handler("model validation"):
            if not self.use_mock:
                # Check for common issues
                try:
                    # Check general data
                    general = self._model.general
                    if min(stage_durations(general)) <= 0:
                        warnings.append("Stage duration is not positive")
                    
                    # Check environment
                    env = self._model.environment
                    if env.WaterDepth <= 0:
                        warnings.append("Water depth is not positive")
                    
                except Exception as e:
                    warnings.append(f"Validation warning: {e}")
        
        self.log_info(f"Model validation complete: {len(warnings)} warnings")
        return warnings
    
    def _requested(self, value, section: str, field_name: str):
        """The argument, else the configured value, else None.

        Only a value somebody wrote counts: the configuration class defaults
        (100 iterations, 3600 s, ...) are not the model's settings and must
        not replace them (#4957).
        """
        if value is not None:
            return value
        settings = getattr(self.config.analysis, section)
        if field_name in settings.model_fields_set:
            return getattr(settings, field_name)
        return None
    
    def _apply_general(self, name: str, value):
        """Write one General data item when asked for, and return what the
        model holds. A value the model does not take is an error."""
        general = self._model.general
        if value is not None:
            setattr(general, name, value)
            held = getattr(general, name)
            if abs(float(held) - float(value)) > 1e-9 * abs(float(value)):
                raise ValueError(f"General.{name} is {held} after {value} was written")
            return held
        return getattr(general, name, None)
    
    def run_static_analysis(self, 
                           tolerance: Optional[float] = None,
                           max_iterations: Optional[int] = None) -> Dict[str, Any]:
        """
        Run static analysis on the model.
        
        Args:
            tolerance: Whole system statics tolerance (General.StaticsTolerance)
            max_iterations: Whole system statics limit (General.StaticsMaxIterations)

        A value not given here or set in the configuration leaves the model's
        own setting. The result holds the settings read from the model.
            
        Returns:
            Static analysis results
            
        Raises:
            AnalysisError: If analysis fails
        """
        if self._state == ModelState.UNINITIALIZED:
            raise ModelError("No model loaded for analysis")
        
        tolerance = self._requested(tolerance, 'static', 'tolerance')
        max_iterations = self._requested(max_iterations, 'static', 'max_iterations')
        
        with self._error_handler("static analysis"):
            self._update_progress(
                state=ProgressState.RUNNING,
                message="Starting static analysis",
                step=0
            )
            
            start_time = time.time()
            
            if self.use_mock:
                # Mock static analysis
                time.sleep(0.1)  # Simulate processing
                converged = None  # nothing was solved
            else:
                # Real static analysis
                tolerance = self._apply_general('StaticsTolerance', tolerance)
                max_iterations = self._apply_general('StaticsMaxIterations', max_iterations)
                self._model.CalculateStatics()

                # #3838: the model state, not the absence of an exception, is
                # what says the solve converged. check_statics raises otherwise,
                # and the enclosing _error_handler records the failure.
                check_statics(self._model, context="static analysis")
                converged = True
            
            elapsed = time.time() - start_time
            
            self._state = ModelState.STATIC_COMPLETE
            
            results = {
                'converged': converged,
                'iterations': None,
                'iterations_reason': 'not evaluated: OrcFxAPI gives no count here',
                'tolerance': tolerance,
                'max_iterations': max_iterations,
                'mock': self.use_mock,
                'elapsed_time': elapsed,
                'timestamp': datetime.now().isoformat()
            }
            
            self._update_progress(
                state=ProgressState.COMPLETE,
                message=f"Static analysis complete in {elapsed:.2f}s",
                step=100
            )
            
            OrcaFlexLogger.log_performance("static_analysis", elapsed, {
                'file': str(self._file_path)
            })
            
            return results
    
    def _is_restart(self) -> bool:
        """True when the loaded text data file is a restart analysis.

        OrcaFlex text data names the parent model with a top-level
        ``RestartingFrom`` key. A binary .dat file is not inspected.
        """
        path = self._file_path
        if path is None or path.suffix.lower() not in {'.yml', '.yaml'}:
            return False
        text = path.read_text(encoding='utf-8', errors='replace')
        return re.search(r'^RestartingFrom[ \t]*:', text, re.MULTILINE) is not None

    def run_dynamic_simulation(self,
                              duration: Optional[float] = None,
                              time_step: Optional[float] = None,
                              progress_interval: float = 1.0) -> Dict[str, Any]:
        """
        Run dynamic simulation on the model.
        
        Args:
            duration: Main stage duration in seconds; the build-up stage keeps
                the model's value. Refused unless the model has two stages
            time_step: General.InnerTimeStep in seconds
            progress_interval: Progress update interval in seconds
            
        Returns:
            Dynamic simulation results
            
        Raises:
            AnalysisError: If simulation fails
        """
        if self._state not in [ModelState.LOADED, ModelState.STATIC_COMPLETE]:
            raise ModelError(
                f"Model must be loaded or have completed statics. Current state: {self._state}",
                suggestions=["Load a model", "Run static analysis first"]
            )
        
        duration = self._requested(duration, 'dynamic', 'duration')
        time_step = self._requested(time_step, 'dynamic', 'time_step')
        
        with self._error_handler("dynamic simulation"):
            self._progress = AnalysisProgress(
                total_steps=max(1, int(duration / progress_interval)) if duration else 100,
                state=ProgressState.RUNNING,
                message="Starting dynamic simulation"
            )
            
            start_time = time.time()
            
            if self.use_mock:
                # Mock dynamic simulation with progress
                stages = None
                for i in range(self._progress.total_steps):
                    time.sleep(0.01)  # Simulate processing
                    self._update_progress(
                        step=i + 1,
                        message=f"Simulating: {((i+1)/self._progress.total_steps)*100:.1f}%"
                    )
            else:
                # Real dynamic simulation
                # Set simulation parameters
                restart = self._is_restart()
                if duration is not None:
                    set_main_stage_duration(self._model.general, duration, restart)
                if time_step is not None:
                    self._apply_general('InnerTimeStep', time_step)
                stages = stage_durations(self._model.general)
                build_up = len(stages) > 1 and has_build_up(self._model.general, restart)
                duration = sum(stages[1:] if build_up else stages)
                
                # Run simulation
                self._model.RunSimulation()
                # #3838: RunSimulation returns success for a run that went
                # unstable; only the model state distinguishes the two.
                check_simulation(self._model, context="dynamic analysis")
                if not self._model.simulationComplete:
                    status = getattr(self._model, "simulationTimeStatus", None)
                    if status is not None and duration > 0:
                        # The build-up precedes the main stage. StopTime includes both.
                        stop = getattr(status, "StopTime", duration)
                        fraction = 1 - (stop - status.CurrentTime) / duration
                        self._progress.percent_complete = 100 * max(0, min(1, fraction))
                    self._update_progress(state=ProgressState.ERROR, message="Simulation incomplete")
                    raise ModelError("Simulation incomplete")

            elapsed = time.time() - start_time
            
            self._state = ModelState.DYNAMIC_COMPLETE
            
            results = {
                'duration': duration,
                'time_step': time_step,
                'stage_durations': stages,
                'mock': self.use_mock,
                'elapsed_time': elapsed,
                'timestamp': datetime.now().isoformat(),
                'simulation_speed': duration / elapsed if duration and elapsed > 0 else None
            }
            
            self._update_progress(
                state=ProgressState.COMPLETE,
                message=f"Dynamic simulation complete in {elapsed:.2f}s",
                step=self._progress.total_steps
            )
            
            OrcaFlexLogger.log_performance("dynamic_simulation", elapsed, {
                'duration': duration,
                'file': str(self._file_path)
            })
            
            return results
    
    def save_simulation(self, output_path: Union[str, Path]) -> None:
        """
        Save simulation results.
        
        Args:
            output_path: Path for output file
            
        Raises:
            ModelError: If no results to save
            FileError: If save fails
        """
        if self._state == ModelState.UNINITIALIZED:
            raise ModelError("No model to save")
        
        output_path = Path(output_path)
        
        # Create directory if needed
        output_path.parent.mkdir(parents=True, exist_ok=True)
        
        with self._error_handler(f"saving to {output_path.name}"):
            if self.use_mock:
                # #1631 D6: a mock artifact must not be mistakable for a real
                # one. This used to touch() an EMPTY file at exactly the path a
                # real solve would have written, giving a downstream consumer
                # nothing to inspect. Three independent signals now: a distinct
                # directory, a .mock infix, and an in-band body marker.
                mock_path = write_mock_artifact(
                    output_path, output_path.name, "digitalmodel mock mode"
                )
                self.log_info(f"Mock artifact written to {mock_path}")
                return mock_path
            else:
                if output_path.exists() and not self.config.file_management.overwrite_existing:
                    raise FileError(f"Output already exists: {output_path.name}")
                # Determine save method based on extension
                if output_path.suffix.lower() == '.sim':
                    self._model.SaveSimulation(str(output_path))
                elif output_path.suffix.lower() in ['.dat', '.yml', '.yaml']:
                    self._model.SaveData(str(output_path))
                else:
                    raise FileError(f"Unknown output format: {output_path.suffix}")
            
            self.log_info(f"Model saved to {output_path}")
    
    def get_model_info(self) -> Dict[str, Any]:
        """
        Get information about the loaded model.
        
        Returns:
            Dictionary of model information
        """
        if self._state == ModelState.UNINITIALIZED:
            return {'state': 'uninitialized'}
        
        info = {
            'state': self._state.value,
            'file_path': str(self._file_path) if self._file_path else None,
            'is_mock': self.use_mock
        }
        
        if not self.use_mock and self._model:
            try:
                info.update({
                    'water_depth': self._model.environment.WaterDepth,
                    'stage_durations': stage_durations(self._model.general),
                    'num_objects': len(self._model.objects)
                })
            except:
                pass
        
        return info
    
    def extract_results(self, 
                       object_name: str,
                       variable_name: str,
                       period: Optional[int] = None) -> Any:
        """
        Extract results from the simulation.
        
        Args:
            object_name: Name of object to extract from
            variable_name: Variable to extract
            period: Time period (None for all)
            
        Returns:
            Extracted results
        """
        if self._state not in [ModelState.STATIC_COMPLETE, ModelState.DYNAMIC_COMPLETE]:
            raise ModelError("No results available for extraction")
        
        with self._error_handler(f"extracting {variable_name} from {object_name}"):
            if self.use_mock:
                # #1631: this used to `return np.random.randn(100)` -- random
                # numbers presented as engineering results, indistinguishable
                # from a real time history. Refusing is the only honest answer:
                # a mock model has no results to extract.
                raise ModelError(
                    f"Cannot extract {variable_name!r} from {object_name!r} in "
                    "mock mode: there are no results. Run on a licensed "
                    "OrcaFlex host, or read a real .sim file."
                )
            else:
                obj = self._model[object_name]
                if period is None:
                    return obj.TimeHistory(variable_name)
                else:
                    return obj.TimeHistory(variable_name, period)
    
    @property
    def state(self) -> ModelState:
        """Get current model state."""
        return self._state
    
    @property
    def progress(self) -> AnalysisProgress:
        """Get current progress."""
        return self._progress
    
    @property
    def model(self):
        """Get underlying model (for advanced usage)."""
        return self._model
    
    def __enter__(self):
        """Context manager entry."""
        return self
    
    def __exit__(self, exc_type, exc_val, exc_tb):
        """Context manager exit - cleanup resources."""
        if self._model and not self.use_mock:
            try:
                del self._model
            except:
                pass
        self._model = None
        self._state = ModelState.UNINITIALIZED


class MockOrcaFlexModel:
    """Mock implementation of OrcaFlex model for testing."""
    
    def __init__(self):
        """Initialize mock model."""
        self.general = type('obj', (object,), {
            'StageDuration': 3600.0,
            'InnerTimeStep': 0.1
        })()
        self.environment = type('obj', (object,), {
            'WaterDepth': 100.0
        })()
        self.state = type('obj', (object,), {
            'StaticsIterationCount': 5
        })()
        self.objects = []
    
    def LoadData(self, filename: str) -> None:
        """Mock load data."""
        pass
    
    def CalculateStatics(self) -> None:
        """Mock static calculation."""
        time.sleep(0.1)
    
    def RunSimulation(self) -> None:
        """Mock dynamic simulation."""
        time.sleep(0.2)
    
    def SaveSimulation(self, filename: str) -> None:
        """Mock save simulation."""
        Path(filename).touch()
    
    def SaveData(self, filename: str) -> None:
        """Mock save data."""
        Path(filename).touch()
    
    def __getitem__(self, name: str):
        """Mock object access."""
        return self

    def TimeHistory(self, variable, period=None):
        raise ModelError("No time histories are available in mock mode")


# Convenience function for checking OrcaFlex availability
def check_orcaflex_available() -> Dict[str, bool]:
    """
    Check OrcaFlex availability.
    
    Returns:
        Dictionary with 'has_module' and 'has_license' flags
    """
    status = {'has_module': False, 'has_license': False}
    
    try:
        import OrcFxAPI
        status['has_module'] = True
        
        try:
            model = OrcFxAPI.Model()
            del model
            status['has_license'] = True
        except:
            pass
    except ImportError:
        pass
    
    return status