"""
ABOUTME: Utility functions for modular input validation
ABOUTME: Helper functions for file operations, parameter extraction, and comparisons
"""

import math
from pathlib import Path
from typing import Any, Dict, List, Optional, Tuple
import yaml


def is_include(key):
    return key in ("IncludeFile", "includefile") or isinstance(key, _RepeatedInclude)


class _RepeatedInclude:
    """Unique mapping key for each extra OrcaFlex directive, in file order."""


class _ModelLoader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        self.flatten_mapping(node)
        result = {}
        for key, value in self.construct_pairs(node, deep=deep):
            if is_include(key):
                if not isinstance(value, str) or not value.strip():
                    raise ValueError("IncludeFile requires a nonempty path")
                if key in result:
                    key = _RepeatedInclude()
            result[key] = value
        return result


def load_yaml_file(file_path: Path) -> Tuple[bool, Optional[Dict], Optional[str]]:
    """
    Load and parse YAML file.

    Args:
        file_path: Path to YAML file

    Returns:
        Tuple of (success, content, error_message)
    """
    try:
        with open(file_path, 'r', encoding='utf-8') as f:
            content = yaml.load(f, Loader=_ModelLoader)
        return True, content, None
    except yaml.YAMLError as e:
        return False, None, f"YAML syntax error: {str(e)}"
    except FileNotFoundError:
        return False, None, f"File not found: {file_path}"
    except Exception as e:
        return False, None, f"Error reading file: {str(e)}"


def extract_includefiles(content: Dict) -> List[str]:
    """
    Recursively extract all includefile references from YAML content.

    Args:
        content: Parsed YAML content

    Returns:
        List of includefile paths
    """
    includefiles = []

    def traverse(obj):
        if isinstance(obj, dict):
            for key, value in obj.items():
                if is_include(key) and isinstance(value, str):
                    includefiles.append(value)
                else:
                    traverse(value)
        elif isinstance(obj, list):
            for item in obj:
                traverse(item)

    if content:
        traverse(content)

    return includefiles


def _finite_number(value):
    return isinstance(value, (int, float)) and not isinstance(value, bool) and math.isfinite(value)


def calculate_percentage_difference(actual: float, expected: float) -> float:
    """
    Calculate percentage difference between actual and expected values.

    Args:
        actual: Actual value
        expected: Expected value

    Returns:
        Percentage difference (positive if actual > expected)
    """
    if not _finite_number(actual) or not _finite_number(expected):
        raise ValueError("actual and expected must be finite numbers")
    if expected == 0:
        return math.copysign(math.inf, actual) if actual != 0 else 0.0

    return ((actual - expected) / abs(expected)) * 100.0


def is_within_tolerance(actual: float, expected: float, tolerance_percent: float) -> bool:
    """
    Check if actual value is within tolerance of expected value.

    Args:
        actual: Actual value
        expected: Expected value
        tolerance_percent: Tolerance percentage (e.g., 10 for ±10%)

    Returns:
        True if within tolerance
    """
    if not all(_finite_number(x) for x in (actual, expected, tolerance_percent)):
        return False
    diff_percent = abs(calculate_percentage_difference(actual, expected))
    return diff_percent <= tolerance_percent


def is_within_range(value: float, min_value: Optional[float], max_value: Optional[float]) -> bool:
    """
    Check if value is within specified range.

    Args:
        value: Value to check
        min_value: Minimum acceptable value (None for no minimum)
        max_value: Maximum acceptable value (None for no maximum)

    Returns:
        True if within range. NaN is never within range.

    Raises:
        ValueError: if a bound is NaN, so a missing limit cannot pass every value.
    """
    for name, bound in (("min_value", min_value), ("max_value", max_value)):
        if bound is not None and not _finite_number(bound):
            raise ValueError(f"{name} must be finite or None, got NaN or invalid bound")
    if not _finite_number(value):
        return False
    if min_value is not None and value < min_value:
        return False
    if max_value is not None and value > max_value:
        return False
    return True


def resolve_include_path(base_file: Path, include_file: str) -> Path:
    """
    Resolve includefile path relative to base file.

    Args:
        base_file: Path to base YAML file
        include_file: Includefile reference (relative or absolute)

    Returns:
        Resolved absolute path
    """
    include_path = Path(include_file)

    # If absolute, return as-is
    if include_path.is_absolute():
        return include_path

    # Resolve relative to base file directory
    return (base_file.parent / include_path).resolve()


def extract_parameter_from_yaml(content: Dict, path: str, default: Any = None) -> Any:
    """
    Extract parameter from nested YAML structure using dot notation.

    Args:
        content: Parsed YAML content
        path: Parameter path (e.g., "Environment.WaveHs")
        default: Default value if path not found

    Returns:
        Parameter value or default
    """
    parts = path.split('.')
    current = content

    for part in parts:
        if isinstance(current, dict) and part in current:
            current = current[part]
        else:
            return default

    return current


def format_file_size(size_bytes: int) -> str:
    """
    Format file size in human-readable format.

    Args:
        size_bytes: Size in bytes

    Returns:
        Formatted string (e.g., "1.5 MB")
    """
    for unit in ['B', 'KB', 'MB', 'GB']:
        if size_bytes < 1024.0:
            return f"{size_bytes:.1f} {unit}"
        size_bytes /= 1024.0
    return f"{size_bytes:.1f} TB"


def sanitize_filename(filename: str) -> str:
    """
    Sanitize filename for safe file system usage.

    Args:
        filename: Original filename

    Returns:
        Sanitized filename
    """
    # Remove or replace invalid characters
    invalid_chars = '<>:"/\\|?*'
    for char in invalid_chars:
        filename = filename.replace(char, '_')

    # Limit length
    max_length = 255
    if len(filename) > max_length:
        name, ext = filename.rsplit('.', 1) if '.' in filename else (filename, '')
        name = name[:max_length - len(ext) - 1]
        filename = f"{name}.{ext}" if ext else name

    return filename


def merge_dicts_deep(base: Dict, override: Dict) -> Dict:
    """
    Deep merge two dictionaries.

    For plain settings: a list is replaced. Model content has its own rules
    in ``solvers/orcaflex/model_merge.py`` (#4962).

    Args:
        base: Base dictionary
        override: Override dictionary

    Returns:
        Merged dictionary
    """
    result = base.copy()

    for key, value in override.items():
        if key in result and isinstance(result[key], dict) and isinstance(value, dict):
            result[key] = merge_dicts_deep(result[key], value)
        else:
            result[key] = value

    return result
