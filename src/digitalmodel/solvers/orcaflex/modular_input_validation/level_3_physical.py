"""
ABOUTME: Level 3 physical consistency validation
ABOUTME: Validates YAML parameters against CALM buoy reference data and project-specific values
"""

from dataclasses import dataclass
from pathlib import Path
from typing import Dict, List, Optional, Any

from ..model_merge import merge_include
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
    extract_includefiles
)
from .config import ValidationConfig
from digitalmodel.common import validate
import re
import yaml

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
        # Why an environment input could not be established, if any.
        self._environment_gap: Optional[str] = None

    def validate(self, file_path: Path) -> Level3Result:
        """
        Run Level 3 physical consistency validation.

        Args:
            file_path: Path to a nonempty YAML model mapping

        Returns:
            Level3Result with validation findings
        """
        file_path = Path(file_path)
        result = Level3Result()
        self.last_not_checked = []
        self._environment_gap = None

        # Check file existence
        if not file_path.exists():
            result.status = ValidationStatus.FAIL
            return result

        # Load and merge YAML content (base + includefiles)
        merged_content = self._load_and_merge_yaml(file_path)
        if not merged_content:
            result.status = ValidationStatus.FAIL
            return result

        # Load reference data
        reference_data = self.data_loader.load_all()

        # Validate hull geometry
        hull_checks = self._validate_hull_geometry(
            merged_content,
            reference_data.hull_geometry
        )
        result.hull_geometry_checks.extend(hull_checks)

        # Both comparisons must see the same ordered environment inputs.
        merged_content["Environment"], self._environment_gap = _comparison_environment(
            file_path, merged_content
        )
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

        # A valid Tp or missing reference must not hide an unresolved input.
        if self._environment_gap and not self.last_not_checked:
            self.last_not_checked.append(f"Environment incomplete: {self._environment_gap}")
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
        """Load a nonempty YAML mapping from the supplied path.

        Merge direct includes for physical checks. Environment comparisons
        read the ordered assignments separately, including repeated keys.
        """
        valid, base_content, error = load_yaml_file(file_path)
        if not valid or not isinstance(base_content, dict) or not base_content:
            return None

        includefiles = extract_includefiles(base_content)
        merged = base_content.copy()

        for include_file in includefiles:
            include_path = resolve_include_path(file_path, include_file)

            if not include_path.exists():
                self.last_not_checked.append(
                    f"include {include_file} not found; its parameters were not checked"
                )
                continue

            valid, include_content, include_error = load_yaml_file(include_path)
            if not valid:
                self.last_not_checked.append(
                    f"include {include_file} could not be read ({include_error}); "
                    "its parameters were not checked"
                )
                continue
            if include_content and not isinstance(include_content, dict):
                self.last_not_checked.append(
                    f"include {include_file} is not a set of named sections; "
                    "its parameters were not checked"
                )
            elif include_content:
                try:
                    merged = merge_include(merged, include_content)
                except ValueError as exc:
                    # The include cannot be merged without losing an
                    # assignment; report it rather than raise (#4962).
                    self.last_not_checked.append(
                        f"include {include_file} could not be merged ({exc}); "
                        "its parameters were not checked"
                    )

        return merged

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

            # Convert to float if string
            try:
                actual_value = float(actual_value)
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
            within_range = is_within_range(
                actual_value,
                param_range.min_value,
                param_range.max_value
            )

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
        Validate metocean design parameters.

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
        # The flat model assumes an unscaled current. _comparison_environment
        # withholds the speed when a profile or current selection is present.
        # Legacy flat paths are kept as fallbacks for synthetic project files.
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
                actual_value = float(actual_value)
            except (ValueError, TypeError):
                continue

            # Use first matching range
            param_range = ranges[matching_ranges[0]]

            within_range = is_within_range(
                actual_value,
                param_range.min_value,
                param_range.max_value
            )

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
        if self._environment_gap:
            note = f"{check_name} not checked: {self._environment_gap}"
            if note not in self.last_not_checked:
                self.last_not_checked.append(note)
            return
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
        Validate mooring component capacities and safety factors.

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
            param_range = ranges_by_key.get(range_key)
            if param_range is None:
                continue

            actual_value = _extract_first(content, yaml_paths)

            if actual_value is None:
                continue

            try:
                actual_value = float(actual_value)
            except (ValueError, TypeError):
                continue

            within_range = is_within_range(
                actual_value,
                param_range.min_value,
                param_range.max_value
            )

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
            actual_hs = float(actual_hs)
            actual_tp = float(actual_tp)
        except (ValueError, TypeError):
            return checks

        # Find matching sea state
        for sea_state_id, conditions in env_conditions.items():
            expected_hs = conditions.get('hs')
            expected_tp = conditions.get('tp')

            if expected_hs is None or expected_tp is None:
                continue

            # Check if within tolerance
            hs_within = is_within_tolerance(actual_hs, expected_hs, self.config.tolerance_percent)
            tp_within = is_within_tolerance(actual_tp, expected_tp, self.config.tolerance_percent)

            if hs_within and tp_within:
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

        return checks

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
        actual_length = extract_parameter_from_yaml(content, 'Line.Length')

        if actual_mbl is None:
            return checks

        try:
            actual_mbl = float(actual_mbl)
            if actual_length is not None:
                actual_length = float(actual_length)
        except (ValueError, TypeError):
            return checks

        # Compare to project-specific line properties
        for line_id, properties in line_properties.items():
            expected_mbl = properties.get('mbl')

            if expected_mbl is None:
                continue

            mbl_within = is_within_tolerance(actual_mbl, expected_mbl, self.config.tolerance_percent)

            if mbl_within:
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

        return checks


class _Pairs(list):
    """A YAML mapping kept as (key, value) pairs in file order, repeats included."""


class _PairsLoader(yaml.SafeLoader):
    """Safe loader that keeps repeated keys, which a dictionary collapses."""


def _construct_pairs(loader, node):
    loader.flatten_mapping(node)
    return _Pairs(loader.construct_pairs(node, deep=True))


_PairsLoader.add_constructor(
    yaml.resolver.BaseResolver.DEFAULT_MAPPING_TAG, _construct_pairs
)


def _load_pairs(path: Path) -> Any:
    try:
        with open(path, "r", encoding="utf-8") as handle:
            return yaml.load(handle, Loader=_PairsLoader)
    except (OSError, ValueError, yaml.YAMLError):
        return None


def _environment_events(file_path: Path) -> List[tuple]:
    """Read Environment assignments from a YAML path in order, preserving repeats.

    A direct include supplies a mapping at the point where it appears.
    Refuse unresolved or nested includes and ambiguous wave train lists.
    """
    def items(mapping, included=False):
        if not isinstance(mapping, _Pairs):
            return
        for key, value in mapping:
            if key not in ("IncludeFile", "includefile"):
                yield key, value, included
                continue
            if included or not isinstance(value, str) or not value.strip():
                raise ValueError("cannot establish environment inputs through IncludeFile")
            part = _load_pairs(resolve_include_path(file_path, value))
            if not isinstance(part, _Pairs):
                raise ValueError(f"cannot read IncludeFile {value} as a mapping")
            yield from items(part, True)

    events = []
    for section, content, included in items(_load_pairs(file_path)):
        if section != "Environment":
            continue
        for key, value, in_part in items(content, included):
            events.append((key, value))
            if key == "WaveTrains":
                if type(value) is not list or len(value) != 1 or not isinstance(value[0], _Pairs):
                    raise ValueError("cannot identify a single train in WaveTrains")
                events.extend((k, v) for k, v, _ in items(value[0], in_part))
    return events


def _comparison_environment(file_path: Path, merged: Dict) -> tuple[Dict, Optional[str]]:
    """Project one YAML model into the inputs for both environment comparisons.

    Accept a model path and its merged mapping. Explicit multi-train lists
    retain the first-train lookup. For flat or single-train input, read finite
    real scalars in file order. Heights and speeds must be nonnegative,
    periods, frequency and gamma positive, and count and index equal to one.
    Names and wave types must be nonempty text. Named selections must match.
    Accept only the three JONSWAP modes and plain, unscaled current speeds.
    Withhold calculated quantities and unresolved current profiles.
    """
    env = merged.get("Environment")
    trains = env.get("WaveTrains") if isinstance(env, dict) else None
    if isinstance(trains, list) and len(trains) > 1:
        return env, None

    inputs = {}
    wave = {}
    hs_reason = tp_reason = None
    type_changed = False
    current_reason = None
    try:
        for key, value in _environment_events(file_path):
            if key == "WaveTrains":
                # A new list replaces wave data, leaving wind and current alone.
                wave.clear()
                hs_reason = tp_reason = None
                type_changed = False
            elif key in ("NumberOfWaveTrains", "SelectedWaveIndex"):
                validate.in_range(key, value, 1, 1)
            elif key in ("Name", "WaveType", "WaveJONSWAPParameters"):
                if not isinstance(value, str) or not value.strip():
                    raise ValueError(f"{key} must be nonempty text")
                if key == "WaveType":
                    value = value.strip().casefold()
                    if wave.get(key) != value and wave.keys() & {key, "WaveHs", "WaveTp"}:
                        type_changed = True
                elif key == "WaveJONSWAPParameters":
                    if value not in ("Automatic", "Partially specified", "Fully specified"):
                        raise ValueError(f"unknown {key} mode")
                wave[key] = value
            elif key == "SelectedWave":
                if not isinstance(value, str) or value != wave.get("Name"):
                    raise ValueError("SelectedWave does not identify the single train")
            elif isinstance(key, str) and key.startswith("WaveName["):
                raise ValueError(f"cannot establish the single train after {key}")
            elif key in ("WindSpeed", "RefCurrentSpeed", "SurfaceCurrentSpeed"):
                field = "RefCurrentSpeed" if key == "SurfaceCurrentSpeed" else key
                inputs[field] = validate.non_negative(key, value)
            elif isinstance(key, str) and "current" in key.casefold():
                # A reference speed alone cannot resolve profiles or active sets.
                current_reason = f"surface current is not established with {key}"
            elif key == "WaveHs":
                wave[key] = validate.non_negative(key, value)
                hs_reason = None
            elif key == "WaveTp":
                wave[key] = validate.positive(key, value)
                tp_reason = None
            elif key in ("WaveTz", "WaveFm", "Wavefm", "WaveGamma"):
                # Only an explicit peak can restore comparisons after a linked edit.
                validate.positive(key, value)
                if key == "WaveGamma":
                    if (wave.get("WaveType") != "jonswap"
                            or wave.get("WaveJONSWAPParameters") != "Partially specified"):
                        continue
                    tp_reason = "a partially specified JONSWAP WaveGamma edit recalculates Tp"
                elif key == "WaveTz":
                    tp_reason = f"the model gives WaveTz = {value} s, a zero-crossing period, not Tp"
                else:
                    tp_reason = f"{key} sets peak frequency and supersedes WaveTp"
                wave.pop("WaveTp", None)

            # A calculated quantity stays unavailable until a new active input.
            mode = wave.get("WaveJONSWAPParameters")
            if mode == "Fully specified":
                wave.pop("WaveHs", None)
                hs_reason = "fully specified JONSWAP calculates WaveHs"
            elif mode == "Automatic":
                if key == "WaveTp":
                    raise ValueError("WaveTp is inactive in Automatic JONSWAP")
                wave.pop("WaveTp", None)
                tp_reason = "Automatic JONSWAP calculates WaveTp"
    except (TypeError, ValueError, OSError, RuntimeError) as exc:
        # Never fall back to values from the unordered merge after a failed edit.
        return {}, str(exc)
    if current_reason:
        inputs.pop("RefCurrentSpeed", None)
    if type_changed:
        wave.clear()
        hs_reason = "WaveType changed, so WaveHs and WaveTp are not established"
        tp_reason = None
    reasons = (hs_reason, tp_reason, current_reason)
    return inputs | wave, " and ".join(filter(None, reasons)) or None
