"""
ABOUTME: Level 3 physical consistency validation
ABOUTME: Validates YAML parameters against CALM buoy reference data and project-specific values
"""

import math
from dataclasses import dataclass
from pathlib import Path
from typing import Dict, List, Optional, Any

from digitalmodel.common.validate import finite, in_range

from .models import (
    Level3Result,
    ValidationStatus,
    PhysicalConsistencyCheck as _BasePhysicalConsistencyCheck,
    Severity,
)


@dataclass
class PhysicalConsistencyCheck(_BasePhysicalConsistencyCheck):
    """models.PhysicalConsistencyCheck plus the reporting fields consumed
    by validator._collect_issues_from_level_3 and the markdown/console
    reporters (message, expected_range, expected_value, reference_basis).

    The base dataclass in models.py lacks these fields, so constructing a
    check with them raised TypeError — previously undetected because the
    old dot-path probes never matched a real model and no check was ever
    built.
    """
    message: str = ""
    expected_range: Optional[str] = None
    expected_value: Optional[Any] = None
    reference_basis: str = ""
from .data_loader import CALMBuoyDataLoader, ParameterRange
from .utils import (
    load_yaml_file,
    extract_parameter_from_yaml,
    is_within_range,
    is_within_tolerance,
    calculate_percentage_difference,
    resolve_include_path,
    is_include
)
from .config import ValidationConfig
import re

_PATH_INDEX_RE = re.compile(r'^(?P<name>[^\[\]]+)(?P<indices>(?:\[\d+\])*)$')


def _extract_path(content: Any, path: str, default: Any = None) -> Any:
    """Extract a value from nested YAML using dot notation with list indices.

    Unlike utils.extract_parameter_from_yaml (dict-only key walk), this
    supports list traversal, e.g. 'Environment.WaveTrains[0].WaveHs' or
    '6DBuoys[0].Cylinders[0].CylinderOuterDiameter', which is how real
    OrcaFlex models store these parameters (see
    docs/domains/orcaflex/examples/modular/C06/.../includes/03_environment.yml
    and 08_buoys.yml).
    """
    current = content
    for part in path.split('.'):
        m = _PATH_INDEX_RE.match(part)
        if not m:
            return default
        name = m.group('name')
        if not (isinstance(current, dict) and name in current):
            return default
        current = current[name]
        for idx_str in re.findall(r'\[(\d+)\]', m.group('indices')):
            idx = int(idx_str)
            if not (isinstance(current, list) and idx < len(current)):
                return default
            current = current[idx]
    return current


def _extract_first(content: Any, paths: List[str], default: Any = None) -> Any:
    """Return the first non-None value found among candidate paths."""
    for path in paths:
        value = _extract_path(content, path)
        if value is not None:
            return value
    return default


def _measurement(value):
    """A finite real number from the model (bool, NaN, inf and text are refused)."""
    return finite("measurement", value)


class Level3PhysicalValidator:
    """
    Level 3 validator for physical consistency.

    Validates:
    - Hull geometry parameter ranges
    - Metocean design parameters
    - Mooring component capacities
    - Environmental conditions
    - Mooring line properties
    - Project-specific value comparisons
    """

    def __init__(self, config: Optional[ValidationConfig] = None):
        """
        Initialize Level 3 validator.

        Args:
            config: Validation configuration
        """
        self.config = config or ValidationConfig()
        self.data_loader = CALMBuoyDataLoader(self.config.calm_buoy_data_dir)
        # Checks that could not run in the last validate() call, with the
        # reason (#4955).  Copied to Level3Result.not_checked.
        self.last_not_checked: List[str] = []

    def validate(self, file_path: Path) -> Level3Result:
        """
        Run Level 3 physical consistency validation.

        Args:
            file_path: Path to YAML file

        Returns:
            Level3Result with validation findings
        """
        file_path = Path(file_path)
        result = Level3Result()
        self.last_not_checked = []

        # Check file existence
        if not file_path.exists():
            result.status = ValidationStatus.FAIL
            return result

        # Load and merge YAML content (base + includefiles)
        merged_content = self._load_and_merge_yaml(file_path)
        if not merged_content:
            result.not_checked = list(self.last_not_checked)
            result.status = ValidationStatus.FAIL
            return result

        units = _extract_path(merged_content, "General.UnitsSystem",
                              merged_content.get("UnitsSystem", "SI"))
        if units != "SI":
            result.status = ValidationStatus.INCOMPLETE
            result.not_checked = [f"UnitsSystem {units!r} cannot be checked against SI ranges"]
            return result

        # Load reference data
        reference_data = self.data_loader.load_all()

        # Validate hull geometry
        hull_checks = self._validate_hull_geometry(
            merged_content,
            reference_data.hull_geometry
        )
        result.hull_geometry_checks.extend(hull_checks)

        # Validate metocean parameters
        metocean_checks = self._validate_metocean(
            merged_content,
            reference_data.metocean
        )
        result.metocean_checks.extend(metocean_checks)

        # Validate mooring capacity
        mooring_checks = self._validate_mooring_capacity(
            merged_content,
            reference_data.mooring_capacity
        )
        result.mooring_capacity_checks.extend(mooring_checks)

        # Compare to project-specific data
        project_checks = self._compare_to_project_data(
            merged_content,
            reference_data.environmental_conditions,
            reference_data.mooring_line_properties
        )
        result.project_comparison_checks.extend(project_checks)

        # Count issues by severity
        result.parameters_validated = (
            len(result.hull_geometry_checks) +
            len(result.metocean_checks) +
            len(result.mooring_capacity_checks) +
            len(result.project_comparison_checks)
        )

        for check in (result.hull_geometry_checks +
                     result.metocean_checks +
                     result.mooring_capacity_checks +
                     result.project_comparison_checks):
            if check.severity == Severity.CRITICAL:
                result.critical_issues += 1
            elif check.severity == Severity.WARNING:
                result.warnings += 1

        result.not_checked = list(self.last_not_checked)

        # Determine overall status.  Content that could not be read, or a
        # parameter that does not match the reference quantity, means the
        # physical checks are incomplete; that is never a PASS (#4955).
        if result.critical_issues > 0:
            result.status = ValidationStatus.FAIL
        elif result.not_checked:
            result.status = ValidationStatus.INCOMPLETE
        elif result.warnings > 0:
            result.status = ValidationStatus.WARN
        elif result.parameters_validated > 0:
            result.status = ValidationStatus.PASS
        else:
            result.status = ValidationStatus.UNKNOWN

        return result

    def _load_and_merge_yaml(self, file_path: Path) -> Optional[Dict]:
        """Read a YAML path containing named sections or an ordered list of them.

        Includes apply in place. Mappings update the section and sequences
        replace it. Match data names below without regard to case, preserving
        train names and paths. Wind speed, Hs, Tp and Tz must be finite reals.
        Edit one train by exact nonempty name or numeric index 1. Counts and
        indexed fields are unsupported even inside a train, as are named mappings.
        """
        active = set()
        wave_errors = []
        wave_fields = ("WaveHs", "WaveTp", "WaveTz")
        selectors = ("SelectedWave", "SelectedWaveIndex")
        edits = ("WindSpeed", *selectors, *wave_fields)
        data_names = {
            "model": {"environment": "Environment"},
            "Environment": {name.casefold(): name for name in ("WaveTrains", *edits)},
            "WaveTrains": {name.casefold(): name for name in ("Name", *wave_fields)},
        }

        def load(path, target, section):
            path = path.resolve()
            if path in active:
                raise ValueError(f"Circular include {path.name}")
            valid, content, error = load_yaml_file(path)
            if not valid or not content:
                raise ValueError(f"{path.name}: {error or 'no sections'}")
            active.add(path)
            for part in content if isinstance(content, list) else [content]:
                if not isinstance(part, dict):
                    raise ValueError(f"{path.name}: expected named sections")
                expand(part, path, target, section)
            active.remove(path)
            return target

        def expand(value, path, previous, section):
            if isinstance(value, list):
                return [expand(item, path, None, section) for item in value]
            if not isinstance(value, dict):
                return value
            result = previous if isinstance(previous, dict) else {}
            names = data_names.get(section, {})
            for original, item in value.assignments:
                if is_include(original):
                    load(resolve_include_path(path, item), result, section)
                    continue
                folded = original.casefold() if isinstance(original, str) else ""
                key = names.get(folded)
                # Adding a train changes selection. A count or indexed edit
                # within a train item also leaves the target uncertain.
                if section in ("Environment", "WaveTrains") and (
                    folded == "numberofwavetrains"
                    or (folded.startswith(("wave", "selectedwave")) and "[" in folded)
                    or (key == "WaveTrains" and not isinstance(item, list))
                ):
                    wave_errors.append(f"{path.name}: {original}: unresolved wave train edit")
                if key == "WaveTrains":
                    for field in wave_fields:
                        result.pop(field, None)
                if key not in edits:
                    field = key or original
                    result[field] = expand(item, path, result.get(field), key)
                    continue
                try:
                    target = result
                    if key in selectors or (key in wave_fields and "WaveTrains" in result):
                        if wave_errors:
                            continue
                        trains = result.get("WaveTrains")
                        if not isinstance(trains, list) or len(trains) != 1 or not isinstance(trains[0], dict):
                            raise ValueError("expected one wave train")
                        target = trains[0]
                    if key == "SelectedWaveIndex":
                        in_range(key, item, 1, 1)
                    elif key == "SelectedWave":
                        if not isinstance(item, str) or not item.strip() or item != target.get("Name"):
                            raise ValueError("unknown wave name")
                    else:
                        target[key] = finite(key, item)
                except (TypeError, ValueError) as exc:
                    errors = self.last_not_checked if key == "WindSpeed" else wave_errors
                    errors.append(f"{path.name}: {original}: {exc}")
                    result.pop(key, None)
            return result

        try:
            model = load(file_path, {}, "model")
        except (OSError, ValueError) as exc:
            self.last_not_checked.append(str(exc))
            return None

        # Omit unresolved wave values from both range and project comparisons.
        # Independent evidence (including critical safety factors) still counts.
        environment = model.get("Environment")
        self.last_not_checked.extend(wave_errors)
        if wave_errors and isinstance(environment, dict):
            for field in ("WaveTrains", *wave_fields):
                environment.pop(field, None)
        return model

    def _validate_hull_geometry(
        self,
        content: Dict,
        ranges: Dict[str, ParameterRange]
    ) -> List[PhysicalConsistencyCheck]:
        """
        Validate hull geometry parameters.

        Args:
            content: Merged YAML content
            ranges: Hull geometry parameter ranges

        Returns:
            List of physical checks
        """
        checks = []

        # Common hull geometry parameters to check.  Real models store buoy
        # data in the '6DBuoys' list (spar-buoy cylinders carry the outer
        # diameter — see docs/domains/orcaflex/examples/modular/C06/
        # 'C06 CALM buoy'/includes/08_buoys.yml); legacy flat 'Buoy.*' paths
        # are kept as fallbacks for synthetic project files.
        hull_params = {
            'buoy_diameter': [
                '6DBuoys[0].Cylinders[0].CylinderOuterDiameter',
                'Buoy.OuterDiameter',
            ],
            'buoy_draft': ['Buoy.Draft'],
            'buoy_mass': ['6DBuoys[0].Mass', 'Buoy.Mass'],
            'buoy_displacement': ['Buoy.Displacement'],
        }

        for param_name, yaml_paths in hull_params.items():
            if param_name not in ranges:
                continue

            param_range = ranges[param_name]
            actual_value = _extract_first(content, yaml_paths)

            if actual_value is None:
                continue

            try:
                actual_value = _measurement(actual_value)
            except (ValueError, TypeError):
                checks.append(PhysicalConsistencyCheck(
                    parameter=param_name,
                    actual_value=str(actual_value),
                    expected_range=f"[{param_range.min_value}, {param_range.max_value}]",
                    within_range=False,
                    difference_percent=None,
                    severity=Severity.WARNING,
                    message=f"Could not convert {param_name} to numeric value"
                ))
                continue

            # Check if within range
            try:
                within_range = is_within_range(
                    actual_value, param_range.min_value, param_range.max_value
                )
            except (TypeError, ValueError) as exc:
                self.last_not_checked.append(f"{param_name}: invalid reference limits: {exc}")
                continue

            # Determine severity
            if within_range:
                severity = Severity.INFO
                message = f"{param_name} within acceptable range"
            else:
                severity = Severity.WARNING
                message = f"{param_name} outside generic range - verify design basis"

            checks.append(PhysicalConsistencyCheck(
                parameter=param_name,
                actual_value=f"{actual_value:.2f}",
                expected_range=f"[{param_range.min_value}, {param_range.max_value}]",
                within_range=within_range,
                difference_percent=None,
                severity=severity,
                message=message,
                reference_basis=param_range.reference_basis
            ))

        return checks

    def _validate_metocean(
        self,
        content: Dict,
        ranges: Dict[str, ParameterRange]
    ) -> List[PhysicalConsistencyCheck]:
        """
        Compare finite real metocean measurements with inclusive reference bounds.

        Args:
            content: Merged YAML content
            ranges: Metocean parameter ranges

        Returns:
            List of physical checks
        """
        checks = []

        # Common metocean parameters.  In real OrcaFlex models Hs/Tp live
        # inside the Environment.WaveTrains list (spectral trains use
        # WaveHs/WaveTz — see modular_generator/builders/environment_builder.py
        # and docs/domains/orcaflex/examples/modular/C06/.../03_environment.yml)
        # and the surface current is 'RefCurrentSpeed' (see
        # format_converter/section_mapping.py INPUT_PARAMETERS).  Legacy flat
        # paths are kept as fallbacks for synthetic project files.
        metocean_params = {
            'operating_hs': [
                'Environment.WaveTrains[0].WaveHs',
                'Environment.WaveHs',
            ],
            # Tp only.  WaveTz is a zero-crossing period and is never
            # compared with a Tp range (#4955).
            'operating_tp': [
                'Environment.WaveTrains[0].WaveTp',
                'Environment.WaveTp',
            ],
            'operating_wind_speed': ['Environment.WindSpeed'],
            'operating_surface_current': [
                'Environment.RefCurrentSpeed',
                'Environment.SurfaceCurrentSpeed',
            ],
        }

        for param_name, yaml_paths in metocean_params.items():
            # Check if we have range data for this parameter
            matching_ranges = [k for k in ranges.keys() if param_name in k.lower()]

            if not matching_ranges:
                continue

            actual_value = _extract_first(content, yaml_paths)

            if actual_value is None:
                if param_name == 'operating_tp':
                    self._note_tz_only(content, param_name)
                continue

            try:
                actual_value = _measurement(actual_value)
            except (ValueError, TypeError):
                self.last_not_checked.append(f"{param_name}: invalid measurement")
                continue

            # Use first matching range
            param_range = ranges[matching_ranges[0]]

            try:
                within_range = is_within_range(
                    actual_value, param_range.min_value, param_range.max_value
                )
            except (TypeError, ValueError) as exc:
                self.last_not_checked.append(f"{param_name}: invalid reference limits: {exc}")
                continue

            if within_range:
                severity = Severity.INFO
                message = f"{param_name} within design range"
            else:
                severity = Severity.WARNING
                message = f"{param_name} outside typical design range"

            checks.append(PhysicalConsistencyCheck(
                parameter=param_name,
                actual_value=f"{actual_value:.2f}",
                expected_range=f"[{param_range.min_value}, {param_range.max_value}]",
                within_range=within_range,
                difference_percent=None,
                severity=severity,
                message=message,
                reference_basis=param_range.reference_basis
            ))

        return checks

    def _note_tz_only(self, content: Dict, check_name: str) -> None:
        """Record that a Tp check did not run because only WaveTz is given."""
        tz = _extract_first(content, ['Environment.WaveTrains[0].WaveTz', 'Environment.WaveTz'])
        if tz is None:
            return
        note = (
            f"{check_name} not checked: the model gives WaveTz = {tz} s, a "
            "zero-crossing period, and the reference is a peak period Tp"
        )
        if note not in self.last_not_checked:
            self.last_not_checked.append(note)

    def _validate_mooring_capacity(
        self,
        content: Dict,
        ranges: Dict[str, ParameterRange]
    ) -> List[PhysicalConsistencyCheck]:
        """
        Check finite capacities and safety factors against at least one finite limit.

        Args:
            content: Merged YAML content
            ranges: Mooring capacity ranges

        Returns:
            List of physical checks
        """
        checks = []

        # Common mooring parameters.  NOTE: OrcaFlex YAML line types do not
        # carry MBL/safety-factor properties (see the curated components in
        # docs/domains/orcaflex/library/line_types/, e.g. chain_84mm_r3.yml:
        # MBL appears only as a comment), so these paths only match
        # synthetic project files that embed them explicitly.
        # Each parameter names the range it is checked against; the loader
        # keys ranges as <component>_capacity and <component>_safety_factor.
        mooring_params = {
            'chain_mbl': ('chain_capacity', ['Line.MBL']),
            'chain_safety_factor': ('chain_safety_factor', ['Line.SafetyFactor']),
            'connector_capacity': ('connector_capacity', ['Connector.Capacity']),
        }
        ranges_by_key = {key.lower(): value for key, value in ranges.items()}

        for param_name, (range_key, yaml_paths) in mooring_params.items():
            missing = object()
            actual_value = _extract_path(content, yaml_paths[0], missing)
            if actual_value is missing:
                continue
            param_range = ranges_by_key.get(range_key)
            if param_range is None or (
                param_range.min_value in (None, -math.inf) and param_range.max_value in (None, math.inf)
            ):
                self.last_not_checked.append(f"{param_name}: no reference limits")
                continue

            try:
                actual_value = _measurement(actual_value)
            except (ValueError, TypeError):
                self.last_not_checked.append(f"{param_name}: invalid measurement")
                continue

            try:
                within_range = is_within_range(
                    actual_value, param_range.min_value, param_range.max_value
                )
            except (TypeError, ValueError) as exc:
                self.last_not_checked.append(f"{param_name}: invalid reference limits: {exc}")
                continue

            # Safety factors outside range are critical
            if 'safety_factor' in param_name and not within_range:
                severity = Severity.CRITICAL
                message = f"{param_name} outside acceptable safety factor range"
            elif within_range:
                severity = Severity.INFO
                message = f"{param_name} within acceptable range"
            else:
                severity = Severity.WARNING
                message = f"{param_name} outside typical capacity range"

            checks.append(PhysicalConsistencyCheck(
                parameter=param_name,
                actual_value=f"{actual_value:.2f}",
                expected_range=f"[{param_range.min_value}, {param_range.max_value}]",
                within_range=within_range,
                difference_percent=None,
                severity=severity,
                message=message,
                reference_basis=param_range.reference_basis
            ))

        return checks

    def _compare_to_project_data(
        self,
        content: Dict,
        env_conditions: Dict[str, Dict],
        line_properties: Dict[str, Dict]
    ) -> List[PhysicalConsistencyCheck]:
        """
        Compare parameters to project-specific data.

        Args:
            content: Merged YAML content
            env_conditions: Project environmental conditions
            line_properties: Project mooring line properties

        Returns:
            List of physical checks
        """
        checks = []

        # Compare environmental conditions if available
        if env_conditions:
            env_checks = self._compare_environmental_conditions(content, env_conditions)
            checks.extend(env_checks)

        # Compare mooring line properties if available
        if line_properties:
            line_checks = self._compare_line_properties(content, line_properties)
            checks.extend(line_checks)

        return checks

    def _compare_environmental_conditions(
        self,
        content: Dict,
        env_conditions: Dict[str, Dict]
    ) -> List[PhysicalConsistencyCheck]:
        """
        Compare environmental conditions to project-specific data.

        Args:
            content: Merged YAML content
            env_conditions: Project environmental conditions

        Returns:
            List of physical checks
        """
        checks = []

        # Extract wave parameters (WaveTrains list first — real-model
        # layout — then legacy flat paths)
        actual_hs = _extract_first(content, [
            'Environment.WaveTrains[0].WaveHs',
            'Environment.WaveHs',
        ])
        actual_tp = _extract_first(content, [
            'Environment.WaveTrains[0].WaveTp',
            'Environment.WaveTp',
        ])

        if actual_tp is None and any(
            isinstance(c, dict) and c.get('tp') is not None for c in env_conditions.values()
        ):
            self._note_tz_only(content, 'project sea-state Tp')
        if actual_hs is None or actual_tp is None:
            return checks

        try:
            actual_hs = _measurement(actual_hs)
            actual_tp = _measurement(actual_tp)
        except (ValueError, TypeError):
            self.last_not_checked.append("Invalid project wave measurement")
            return checks

        mismatches = []
        invalid = []
        for sea_state_id, conditions in env_conditions.items():
            expected_hs = conditions.get('hs')
            expected_tp = conditions.get('tp')

            if expected_hs is None or expected_tp is None:
                continue
            try:
                expected_hs = finite(f"project hs {sea_state_id}", expected_hs)
                expected_tp = finite(f"project tp {sea_state_id}", expected_tp)
            except (TypeError, ValueError):
                invalid.append(f"Invalid project wave reference {sea_state_id}")
                continue

            # Check if within tolerance
            hs_within = is_within_tolerance(actual_hs, expected_hs, self.config.tolerance_percent)
            tp_within = is_within_tolerance(actual_tp, expected_tp, self.config.tolerance_percent)

            if not (hs_within and tp_within):
                if not hs_within:
                    mismatches.append(self._mismatch(f"wave_hs_{sea_state_id}", actual_hs, expected_hs))
                if not tp_within:
                    mismatches.append(self._mismatch(f"wave_tp_{sea_state_id}", actual_tp, expected_tp))
            else:
                # Found matching sea state
                hs_diff = calculate_percentage_difference(actual_hs, expected_hs)
                tp_diff = calculate_percentage_difference(actual_tp, expected_tp)

                checks.append(PhysicalConsistencyCheck(
                    parameter=f"wave_hs_{sea_state_id}",
                    actual_value=f"{actual_hs:.2f}",
                    expected_value=f"{expected_hs:.2f}",
                    within_range=True,
                    difference_percent=abs(hs_diff),
                    severity=Severity.INFO,
                    message=f"Hs matches {sea_state_id} within {self.config.tolerance_percent}% tolerance",
                    reference_basis="Project-specific data"
                ))

                checks.append(PhysicalConsistencyCheck(
                    parameter=f"wave_tp_{sea_state_id}",
                    actual_value=f"{actual_tp:.2f}",
                    expected_value=f"{expected_tp:.2f}",
                    within_range=True,
                    difference_percent=abs(tp_diff),
                    severity=Severity.INFO,
                    message=f"Tp matches {sea_state_id} within {self.config.tolerance_percent}% tolerance",
                    reference_basis="Project-specific data"
                ))

                break

        if not checks:
            self.last_not_checked.extend(invalid)
        return checks or mismatches

    def _mismatch(self, parameter, actual, expected):
        return PhysicalConsistencyCheck(
            parameter=parameter, actual_value=f"{actual:.2f}", expected_value=f"{expected:.2f}",
            within_range=False, severity=Severity.WARNING,
            difference_percent=abs(calculate_percentage_difference(actual, expected)) if expected else None,
            message=f"{parameter} outside {self.config.tolerance_percent}% project tolerance",
            reference_basis="Project-specific data",
        )

    def _compare_line_properties(
        self,
        content: Dict,
        line_properties: Dict[str, Dict]
    ) -> List[PhysicalConsistencyCheck]:
        """
        Compare mooring line properties to project-specific data.

        Args:
            content: Merged YAML content
            line_properties: Project line properties

        Returns:
            List of physical checks
        """
        checks = []

        # Extract line parameters
        actual_mbl = extract_parameter_from_yaml(content, 'Line.MBL')

        if actual_mbl is None:
            return checks

        try:
            actual_mbl = _measurement(actual_mbl)
        except (ValueError, TypeError):
            self.last_not_checked.append("Invalid project line MBL")
            return checks

        mismatches = []
        invalid = []
        for line_id, properties in line_properties.items():
            expected_mbl = properties.get('mbl')

            if expected_mbl is None:
                continue
            try:
                expected_mbl = finite(f"project mbl {line_id}", expected_mbl)
            except (TypeError, ValueError):
                invalid.append(f"Invalid project line reference {line_id}")
                continue

            mbl_within = is_within_tolerance(actual_mbl, expected_mbl, self.config.tolerance_percent)

            if not mbl_within:
                mismatches.append(self._mismatch(f"line_mbl_{line_id}", actual_mbl, expected_mbl))
            else:
                mbl_diff = calculate_percentage_difference(actual_mbl, expected_mbl)

                severity = Severity.INFO if abs(mbl_diff) < 5.0 else Severity.WARNING

                checks.append(PhysicalConsistencyCheck(
                    parameter=f"line_mbl_{line_id}",
                    actual_value=f"{actual_mbl:.2f}",
                    expected_value=f"{expected_mbl:.2f}",
                    within_range=True,
                    difference_percent=abs(mbl_diff),
                    severity=severity,
                    message=f"MBL matches {line_id} (diff: {mbl_diff:.1f}%)",
                    reference_basis="Project-specific mooring data"
                ))

        if not checks:
            self.last_not_checked.extend(invalid)
        return checks or mismatches
