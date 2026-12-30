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


def _apply_objects(objects: list | dict, edits: tuple) -> None:
    """Apply ordered (name, value) actions: named edits, New and Deleted.

    A mapping collection gains unknown names; a sequence refuses them.
    """
    if not isinstance(objects, (dict, list)):
        raise ValueError("Expected named object edits")
    if isinstance(objects, list):
        named = {obj["Name"]: obj for obj in objects if "Name" in obj}
    else:
        named = objects
    for name, properties in edits:
        if name == "New":
            name = _object_name(properties)
            if name in named:
                raise ValueError(f"Object already exists: {name}")
            named[name] = {"Name": name} if isinstance(objects, list) else {}
            if isinstance(objects, list):
                objects.append(named[name])
            continue
        if name in ("Deleted", "Delete"):
            _delete(objects, named, _object_name(properties))
            continue
        if name not in named and isinstance(objects, list):
            raise ValueError(f"Unknown object: {name}")
        current = named.setdefault(name, {})
        if not isinstance(properties, dict) or not isinstance(current, dict):
            raise ValueError(f"Expected properties for {name}")
        current.update(properties)


def _delete(objects: list | dict, named: dict, name: str) -> None:
    if name not in named:
        raise ValueError(f"Unknown object: {name}")
    removed = named.pop(name)
    if isinstance(objects, list):
        objects.remove(removed)


def _delete_anywhere(data: dict, name: str) -> None:
    """Apply a legacy top-level Delete to the one counted object of that name."""
    for section in _COUNTED:
        objects = data.get(section)
        if isinstance(objects, list):
            named = {obj["Name"]: obj for obj in objects if "Name" in obj}
        elif isinstance(objects, dict):
            named = objects
        else:
            continue
        if name in named:
            return _delete(objects, named, name)
    # Other object types are not read, so the deletion cannot be resolved.
    raise ValueError(f"Unresolved Delete: {name}")


def load_example(path: Path) -> Dict:
    """Read a local YAML model with positive finite stage seconds.

    StageCount and one-based indices must be positive integers. An expanded
    table needs an explicit duration for every new row still present at EOF.
    DynamicsEnabled is a yes/no switch. DynamicsSolutionMethod selects implicit
    or explicit time domain (also written Implicit or Explicit), or frequency
    domain. Vessels, Lines and Buoys rows are mappings; New and Deleted take
    one object name and apply in order. A text BaseFile clears the model and
    loads the parent; a binary one is refused. A top-level Delete removes the
    counted object of that name and is refused when none matches.
    """
    data = {}
    # Keep only assigned rows. A large count alone must not allocate a table.
    rows: dict[int, float] = {}
    count = 0
    for section, value in model_entries(path):
        if section == "BaseFile":
            # Orcina: a base file clears the model, then its contents load.
            if value.suffix.lower() not in (".yml", ".yaml"):
                raise ValueError("A binary BaseFile cannot be read as text")
            data, rows, count = {}, {}, 0
            continue
        if section in ("Delete", "Deleted"):
            _delete_anywhere(data, _object_name(value))
            continue
        if section != "General":
            # A sequence replaces the entire collection. Only named edits merge.
            if section not in _COUNTED:
                data[section] = value
            elif isinstance(value, tuple):
                _apply_objects(data.setdefault(section, {}), value)
            elif isinstance(value, list) and all(isinstance(row, dict) for row in value):
                data[section] = value
            else:
                raise ValueError(f"{section} rows must be object mappings")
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

            buoys = data.get("Buoys", [])
            for buoy in buoys.values() if isinstance(buoys, dict) else buoys:
                if isinstance(buoy, dict):
                    kind = "6d_buoys" if "6" in str(buoy.get("Type", "6DOF")) else "3d_buoys"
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