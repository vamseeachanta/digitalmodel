"""
ABOUTME: Level 2 OrcaFlex API validation
ABOUTME: Validates YAML files by loading them through OrcaFlex API and running static analysis
"""

from pathlib import Path
from typing import Optional, Tuple
import sys
from .models import Level2Result, ValidationStatus, OrcaFlexAvailability
from .utils import load_yaml_file


class Level2OrcaFlexValidator:
    """
    Level 2 validator using OrcaFlex API.

    Validates:
    - OrcaFlex software availability
    - File loading via OrcFxAPI
    - Static analysis and warnings
    - Model compatibility
    """

    def __init__(self):
        """Initialize Level 2 validator."""
        self.orcaflex_available = False
        self.orcaflex_version = None
        self.OrcFxAPI = None

        # Check OrcaFlex availability
        self._check_orcaflex_availability()

    def _check_orcaflex_availability(self) -> None:
        """
        Check if OrcaFlex is available and detect version.

        Sets:
            self.orcaflex_available: True if OrcaFlex can be imported
            self.orcaflex_version: Version string if available
            self.OrcFxAPI: Module reference if available
        """
        try:
            import OrcFxAPI
            self.OrcFxAPI = OrcFxAPI
            self.orcaflex_available = True

            # Try to get version
            try:
                self.orcaflex_version = OrcFxAPI.Version()
            except Exception:
                self.orcaflex_version = "Unknown"

        except ImportError:
            self.orcaflex_available = False
            self.orcaflex_version = None
        except Exception as e:
            self.orcaflex_available = False
            self.orcaflex_version = None
            print(f"Warning: OrcaFlex import failed: {e}")

    def validate(self, file_path: Path) -> Level2Result:
        """
        Run Level 2 OrcaFlex API validation.

        Args:
            file_path: Path to YAML file to validate

        Returns:
            Level2Result with validation findings
        """
        file_path = Path(file_path)

        result = Level2Result(
            orcaflex_loadable=False,
            orcaflex_available=OrcaFlexAvailability.UNKNOWN
        )

        # Check file existence
        if not file_path.exists():
            result.orcaflex_available = OrcaFlexAvailability.NO
            result.load_errors.append(f"File not found: {file_path}")
            result.status = ValidationStatus.FAIL
            return result

        # Check OrcaFlex availability
        if not self.orcaflex_available:
            result.orcaflex_available = OrcaFlexAvailability.NO
            result.orcaflex_version = None
            result.comments = "OrcaFlex not available - skipping API validation"
            result.status = ValidationStatus.SKIPPED
            return result

        # OrcaFlex is available
        result.orcaflex_available = OrcaFlexAvailability.YES
        result.orcaflex_version = self.orcaflex_version

        # Try to load the file with OrcaFlex
        success, model_data, error = self._load_with_orcaflex(file_path)

        if not success:
            result.orcaflex_loadable = False
            result.load_errors.append(error)
            result.status = ValidationStatus.FAIL
            return result

        # File loaded successfully
        result.orcaflex_loadable = True

        # Extract model information (stage is read AFTER statics, #4955)
        if model_data:
            result.model_stage = model_data.get('stage', 'Unknown')
            result.analysis_mode = model_data.get('mode', 'Unknown')
            result.warnings = list(model_data.get('warnings', []))
            result.object_count = model_data.get('object_count', 0)
            result.static_converged = bool(model_data.get('statics_converged', False))
            result.static_errors = list(model_data.get('statics_errors', []))

        # Run static analysis checks if model loaded
        analysis_result = self._run_static_analysis(file_path, model_data)
        result.static_analysis_passed = analysis_result['passed']
        result.warnings.extend(analysis_result.get('warnings', []))
        if analysis_result.get('errors'):
            result.load_errors.extend(analysis_result['errors'])

        # Determine overall status.  A statics failure is a failure of the
        # model, not a warning (#4955).
        if not result.static_analysis_passed:
            result.status = ValidationStatus.FAIL
            detail = "; ".join(result.static_errors + analysis_result.get('errors', []))
            result.comments = "Static analysis failed" + (f": {detail}" if detail else "")
        elif result.warnings:
            result.status = ValidationStatus.WARN
            result.comments = f"{len(result.warnings)} warnings found"
        else:
            result.status = ValidationStatus.PASS
            result.comments = "File loaded and statics converged with no warnings"

        return result

    def _load_with_orcaflex(self, file_path: Path) -> Tuple[bool, Optional[dict], Optional[str]]:
        """
        Load YAML file using OrcaFlex API.

        Args:
            file_path: Path to YAML file

        Returns:
            Tuple of (success, model_data, error_message)
        """
        if not self.orcaflex_available:
            return False, None, "OrcaFlex not available"

        try:
            # Create new model
            model = self.OrcFxAPI.Model()

            # Load the YAML file
            # Note: OrcaFlex expects .yml or .dat files
            # For modular YAML, we need to load it as a data file
            model.LoadData(str(file_path))

            # Run statics first so the stage reflects the solved model
            # (#4955: the stage used to be read before statics ran).
            statics = self._calculate_statics(model)
            model_data = {
                'stage': self._get_model_stage(model),
                'mode': self._get_analysis_mode(model),
                'warnings': statics['warnings'],
                'statics_converged': statics['converged'],
                'statics_errors': statics['errors'],
                'object_count': self._count_model_objects(model)
            }

            return True, model_data, None

        except Exception as e:
            error_msg = f"OrcaFlex loading error: {str(e)}"
            return False, None, error_msg

    def _get_model_stage(self, model) -> str:
        """
        Get model calculation stage.

        Args:
            model: OrcaFlex model object

        Returns:
            Stage name (e.g., 'Whole Simulation', 'Statics', 'Unknown')
        """
        try:
            # Get the model state
            state = model.state
            if state == self.OrcFxAPI.ModelState.Reset:
                return "Reset"
            elif state == self.OrcFxAPI.ModelState.CalculatingStatics:
                return "Calculating Statics"
            elif state == self.OrcFxAPI.ModelState.InStaticState:
                return "Static State"
            elif state == self.OrcFxAPI.ModelState.RunningSimulation:
                return "Running Simulation"
            elif state == self.OrcFxAPI.ModelState.SimulationStopped:
                return "Simulation Complete"
            else:
                return "Unknown"
        except Exception:
            return "Unknown"

    def _get_analysis_mode(self, model) -> str:
        """
        Get analysis mode from model.

        Args:
            model: OrcaFlex model object

        Returns:
            The model's ``DynamicsSolutionMethod`` (for example
            ``"Implicit time domain"`` or ``"Frequency domain"``), or
            ``"Unknown"`` when the model does not state it.
        """
        # #4966: the mode was inferred from the presence of StaticsMinDamping,
        # a statics parameter every model has, so every model was labelled
        # "Time Domain (Dynamic)", a frequency-domain model included.
        try:
            method = getattr(model.general, 'DynamicsSolutionMethod')
        except Exception:
            return "Unknown"
        if isinstance(method, str) and method.strip():
            return method.strip()
        return "Unknown"

    def _calculate_statics(self, model) -> dict:
        """
        Calculate statics and report whether a static state was reached.

        Args:
            model: OrcaFlex model object

        Returns:
            Dictionary with ``converged`` (bool), ``errors`` (statics
            failures) and ``warnings`` (solver warning messages).
        """
        outcome = {'converged': False, 'errors': [], 'warnings': []}

        try:
            model.CalculateStatics()
        except Exception as e:
            outcome['errors'].append(f"Statics calculation failed: {str(e)}")
            return outcome

        # #3838 / #4955: a solve that did not reach a static state is a
        # failure.  The state is confirmed by name, or by the stage mapping
        # when the API reports a ModelState member that has no name.
        from digitalmodel.solvers.orcaflex import run_state

        state = run_state.state_name(model)
        stage = self._get_model_stage(model)
        if state in run_state.STATICS_COMPLETE_STATES or stage in (
            "Static State", "Simulation Complete"
        ):
            outcome['converged'] = True
        else:
            outcome['errors'].append(
                f"Statics did not reach a static state: model state is "
                f"{state or stage}"
            )

        warnings = getattr(model, "warnings", None)
        if warnings is None:
            warnings = getattr(model, "WarningMessages", ())
        for warning in warnings:
            outcome["warnings"].append(str(warning))

        return outcome

    def _count_model_objects(self, model) -> int:
        """
        Count objects in the model.

        Args:
            model: OrcaFlex model object

        Returns:
            Total object count
        """
        try:
            # Get all objects in the model
            objects = model.objects
            return len(objects) if objects else 0
        except Exception:
            return 0

    def _run_static_analysis(self, file_path: Path, model_data: Optional[dict]) -> dict:
        """
        Run static analysis on the model.

        Args:
            file_path: Path to YAML file
            model_data: Model data from loading

        Returns:
            Dictionary with analysis results
        """
        result = {
            'passed': True,
            'warnings': [],
            'errors': []
        }

        try:
            # Static analysis checks
            # 1. Check if model has minimum required objects
            if model_data and model_data.get('object_count', 0) == 0:
                result['errors'].append("Model contains no objects")
                result['passed'] = False

            # 2. Check for stage appropriateness
            stage = model_data.get('stage', 'Unknown') if model_data else 'Unknown'
            if stage == 'Unknown':
                result['warnings'].append("Could not determine model stage")

            # 3. Statics must have reached a static state (#4955)
            if not model_data or not model_data.get('statics_converged', False):
                result['passed'] = False

            # If we have critical errors, mark as not passed
            if result['errors']:
                result['passed'] = False

        except Exception as e:
            result['errors'].append(f"Static analysis error: {str(e)}")
            result['passed'] = False

        return result

    def get_software_info(self) -> dict:
        """
        Get OrcaFlex software information.

        Returns:
            Dictionary with software details
        """
        return {
            'available': self.orcaflex_available,
            'version': self.orcaflex_version,
            'python_version': f"{sys.version_info.major}.{sys.version_info.minor}.{sys.version_info.micro}"
        }
