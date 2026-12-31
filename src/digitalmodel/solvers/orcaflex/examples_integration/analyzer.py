"""
Feature Analyzer Module

Analyzes OrcaFlex YAML files to extract model features and characteristics.
"""

import hashlib
import json
import logging
import re
from pathlib import Path
from typing import Any, Dict, List

from ruamel.yaml.error import YAMLError

from digitalmodel.common import validate
from digitalmodel.solvers.orcaflex.simulation_stages import model_entries

logger = logging.getLogger(__name__)

_COUNTED = ("Vessels", "Lines", "Buoys")


def _object_name(value: Any) -> str:
    if not isinstance(value, str) or not value.strip():
        raise ValueError("Object directives require one object name")
    return value


def _properties(row: Any) -> dict:
    """Read a property mapping, preserving the spelling of object names."""
    if not isinstance(row, dict):
        raise ValueError("Expected an object property mapping")
    result = {}
    for key, value in row.items():
        if not isinstance(key, str) or not key.strip():
            raise ValueError("Expected a property name")
        key = key.removesuffix("*")
        result[{"name": "Name", "type": "Type"}.get(key.casefold(), key)] = value
    if "Name" in result:
        _object_name(result["Name"])
    return result


class _Objects:
    """Keep one live index for named rows across the three counted sections."""

    def __init__(self):
        self.rows: dict[str, list] = {}
        # Keep a vacant slot so a legacy edit of a removed name is refused.
        self.named: dict[str, tuple[str, dict] | None] = {}

    def add(self, section: str, row: dict):
        """Append a validated row, allowing unnamed rows in replacement lists."""
        if "Name" in row:
            name = row["Name"]
            if self.named.get(name):
                raise ValueError(f"Object already exists: {name}")
            self.named[name] = (section, row)
        self.rows.setdefault(section, []).append(row)

    def edit(self, name: str, properties: dict):
        """Apply properties to an existing name and move its index on rename."""
        current = self.named.get(name)
        if not current:
            raise ValueError(f"Unknown object: {name}")
        _, row = current
        new = properties.get("Name", name)
        if new != name:
            if self.named.get(new):
                raise ValueError(f"Object already exists: {new}")
            self.named[name] = None
            self.named[new] = current
        row.update(properties)

    def delete(self, name: str):
        """Remove one existing object by its non-empty text name."""
        current = self.named.get(name)
        if not current:
            raise ValueError(f"Unresolved Delete: {name}")
        self.named[name] = None
        section, row = current
        self.rows[section].remove(row)

    def apply(self, section: str, value: list | tuple):
        """Replace with a row list or apply ordered (action, value) pairs."""
        if isinstance(value, list):
            for row in self.rows.get(section, []):
                if "Name" in row:
                    self.named[row["Name"]] = None
            self.rows[section] = []
            for row in value:
                self.add(section, _properties(row))
            return
        if not isinstance(value, tuple):
            raise ValueError(f"{section} requires object rows or named edits")

        # A plain initial mapping can define rows. After that, only New creates.
        initial = section not in self.rows
        self.rows.setdefault(section, [])
        for key, item in value:
            key = _object_name(key)
            # A mapping edits the exact object name, even if it spells "New".
            action = key.removesuffix("*").casefold()
            if isinstance(item, dict) and self.named.get(key):
                action = ""
            if action in ("new", "delete", "deleted"):
                initial = False
            if action == "new":
                self.add(section, {"Name": _object_name(item)})
                continue
            delete = action in ("deleted", "delete")
            name = _object_name(item) if delete else key
            if initial and name not in self.named:
                self.add(section, {"Name": name})
            current = self.named.get(name)
            if not current or current[0] != section:
                raise ValueError(f"Unknown {section} object: {name}")
            if delete:
                self.delete(name)
            else:
                self.edit(name, _properties(item))


def load_example(path: Path) -> Dict:
    """Read a local YAML model with positive finite stage seconds.

    StageCount and one-based indices must be positive integers. An expanded
    table needs an explicit duration for every new row still present at EOF.
    DynamicsEnabled is a yes/no switch. DynamicsSolutionMethod selects implicit
    or explicit time domain (also written Implicit or Explicit), or frequency
    domain. Text base and restart parents load before child edits. Counted
    sections accept row lists or ordered mappings with non-empty text names.
    Sequences replace, named edits preserve siblings and only explicit creation
    can reuse a deleted name. Simplified Buoys.Type is 3DOF or 6DOF (default).
    """
    data = {}
    objects = _Objects()
    # Keep only assigned rows. A large count alone must not allocate a table.
    rows: dict[int, float] = {}
    count = 0
    for section, value in model_entries(path):
        if section == "BaseFile":
            data, objects, rows, count = {}, _Objects(), {}, 0
            continue
        if section != "General":
            if section in _COUNTED:
                objects.apply(section, value)
            elif section in ("Delete", "Deleted"):
                objects.delete(_object_name(value))
            elif section + "s" in _COUNTED:
                row = _properties(value)
                _object_name(row.get("Name"))
                objects.add(section + "s", row)
            elif section in objects.named:
                objects.edit(section, _properties(value))
            else:
                data[section] = value
            continue
        general = data.setdefault("General", {})
        for name, setting in value:
            if name == "StageDuration":
                if not isinstance(setting, list) or not setting:
                    raise ValueError("General.StageDuration requires a list of seconds")
                stages = validate.finite_values("General.StageDuration", setting)
                if stages.ndim != 1 or (stages <= 0).any():
                    raise ValueError("General.StageDuration requires positive seconds")
                rows = dict(enumerate(stages.tolist(), 1))
                count = len(rows)
            elif name == "StageCount":
                try:
                    size = validate.positive("General.StageCount", setting)
                except TypeError as exc:
                    raise ValueError(str(exc)) from exc
                if not size.is_integer():
                    raise ValueError("General.StageCount must be a positive integer")
                count = int(size)
                rows = {index: seconds for index, seconds in rows.items() if index <= count}
                general[name] = count
            elif name.startswith("StageDuration["):
                match = re.fullmatch(r"StageDuration\[([1-9][0-9]*)\]", name)
                index = int(match[1]) if match else 0
                if not 1 <= index <= count:
                    raise ValueError(f"Unresolved General.StageDuration edit: {name}")
                try:
                    rows[index] = validate.positive(f"General.{name}", setting)
                except TypeError as exc:
                    raise ValueError(str(exc)) from exc
            else:
                general[name] = setting
    if len(rows) != count:
        raise ValueError("Unresolved General.StageDuration rows after StageCount")
    general = data.get("General", {})
    if "DynamicsEnabled" in general:
        enabled = general["DynamicsEnabled"]
        # YAML 1.1 resolves Yes/No as booleans, YAML 1.2 as strings.
        if isinstance(enabled, str) and enabled.casefold() in {"yes", "no"}:
            general["DynamicsEnabled"] = enabled.casefold() == "yes"
        elif not isinstance(enabled, bool):
            raise ValueError("General.DynamicsEnabled requires Yes or No")
    if "DynamicsSolutionMethod" in general:
        method = general["DynamicsSolutionMethod"]
        if not isinstance(method, str) or method.casefold() not in {
            "explicit time domain", "implicit time domain", "frequency domain",
            # Saved text data files write the time-domain methods in short form.
            "explicit", "implicit",
        }:
            raise ValueError("Unknown General.DynamicsSolutionMethod")
    if count:
        if "StageCount" in general:
            general["StageCount"] = count
        general["StageDuration"] = [rows[i] for i in range(1, count + 1)]
        validate.finite("General.StageDuration total", sum(general["StageDuration"]))
    for buoy in objects.rows.get("Buoys", []):
        kind = buoy.get("Type", "6DOF")
        if not isinstance(kind, str) or kind.casefold() not in ("3dof", "6dof"):
            raise ValueError("Buoys.Type requires 3DOF or 6DOF")
    data.update(objects.rows)
    return data


class FeatureAnalyzer:
    """Analyzes OrcaFlex models to extract features."""
    
    def __init__(self):
        """Initialize the analyzer."""
        self.feature_schema = self._define_feature_schema()
    
    def _define_feature_schema(self) -> Dict:
        """Define the schema for feature extraction."""
        return {
            'metadata': {
                'name': None,
                'category': None,
                'orcaflex_version': None,
                'file_size': None,
                'conversion_date': None
            },
            'components': {
                'vessels': {
                    'count': 0,
                    'types': []
                },
                'lines': {
                    'count': 0,
                    'types': []
                },
                'buoys': {
                    '6d_buoys': 0,
                    '3d_buoys': 0,
                    'types': []
                },
                'constraints': {
                    'types': []
                }
            },
            'analysis': {
                'static_analysis': False,
                'dynamic_analysis': False,
                'modal_analysis': False,
                'fatigue_analysis': False,
                'viv_analysis': False,
                'time_domain_duration': 0.0
            },
            'environment': {
                'waves': {
                    'type': None,
                    'height': 0.0,
                    'period': 0.0
                },
                'current': {
                    'profile': None,
                    'surface_speed': 0.0
                },
                'wind': {
                    'type': None,
                    'speed': 0.0
                }
            }
        }
    
    def analyze_file(self, yaml_path: Path) -> Dict:
        """
        Analyze a single YAML file to extract features.
        
        Args:
            yaml_path: YAML model or include master with positive stage seconds
            
        Returns:
            Dictionary of extracted features. Only active time-domain stages
            contribute to the duration and the stage-based dynamics flag.
        """
        features = self._define_feature_schema()
        
        data = load_example(yaml_path)
        general = data.get("General", {})
        stages = general.get("StageDuration")
        method = general.get("DynamicsSolutionMethod", "").casefold()
        if stages and general.get("DynamicsEnabled", True) and method != "frequency domain":
            features["analysis"]["time_domain_duration"] = sum(stages)
            features["analysis"]["dynamic_analysis"] = True

        try:
            # Extract metadata
            features['metadata']['name'] = yaml_path.stem
            features['metadata']['category'] = yaml_path.resolve().parent.name
            # Distinguish nested folders without exporting local absolute paths.
            features['metadata']['source_id'] = hashlib.sha256(
                yaml_path.resolve().as_posix().encode("utf-8")
            ).hexdigest()
            features['metadata']['file_size'] = yaml_path.stat().st_size
            
            for section in ("Vessels", "Lines"):
                features["components"][section.lower()]["count"] = len(data.get(section, []))

            for buoy in data.get("Buoys", []):
                kind = "6d_buoys" if buoy.get("Type", "6DOF").casefold() == "6dof" else "3d_buoys"
                features["components"]["buoys"][kind] += 1

            # Look for environment
            if 'Environment' in data:
                env_data = data['Environment']
                if 'Waves' in env_data:
                    wave_data = env_data['Waves']
                    features['environment']['waves']['type'] = wave_data.get('Type', 'Unknown')

                if 'Current' in env_data:
                    current_data = env_data['Current']
                    features['environment']['current']['profile'] = current_data.get('Profile', 'Unknown')

        except Exception as e:
            logger.error(f"Failed to analyze {yaml_path}: {e}")
        
        return features
    
    def analyze_directory(self, directory: Path) -> List[Dict]:
        """
        Analyze YAML files recursively, logging and skipping unreadable examples.
        
        Args:
            directory: Directory containing YAML files
            
        Returns:
            List of feature dictionaries
        """
        results = []
        yaml_files = list(directory.glob('**/*.yml')) + list(directory.glob('**/*.yaml'))
        
        for yaml_file in yaml_files:
            logger.info(f"Analyzing {yaml_file}")
            try:
                results.append(self.analyze_file(yaml_file))
            except (ValueError, OSError, YAMLError) as exc:
                logger.warning("Skipping %s: %s", yaml_file, exc)
        
        return results
    
    def save_analysis(self, features: Dict, output_path: Path):
        """
        Save analysis results to JSON.
        
        Args:
            features: Feature dictionary
            output_path: Path to save JSON file
        """
        with open(output_path, 'w') as f:
            json.dump(features, f, indent=2)
        
        logger.info(f"Analysis saved to {output_path}")
    
    def generate_summary(self, analyses: List[Dict]) -> Dict:
        """
        Generate a summary of all analyses.
        
        Args:
            analyses: List of analysis dictionaries
            
        Returns:
            Summary dictionary
        """
        summary = {
            'total_examples': len(analyses),
            'components_summary': {
                'total_vessels': sum(a['components']['vessels']['count'] for a in analyses),
                'total_lines': sum(a['components']['lines']['count'] for a in analyses),
                'total_6d_buoys': sum(a['components']['buoys']['6d_buoys'] for a in analyses),
                'total_3d_buoys': sum(a['components']['buoys']['3d_buoys'] for a in analyses)
            },
            'analysis_types': {
                'static': sum(1 for a in analyses if a['analysis']['static_analysis']),
                'dynamic': sum(1 for a in analyses if a['analysis']['dynamic_analysis']),
                'modal': sum(1 for a in analyses if a['analysis']['modal_analysis']),
                'fatigue': sum(1 for a in analyses if a['analysis']['fatigue_analysis'])
            }
        }
        
        return summary