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


def _apply_objects(objects: list | dict, edits: list | dict) -> None:
    """Append object definitions or update named objects without losing siblings."""
    if isinstance(objects, list) and isinstance(edits, list):
        objects.extend(edits)
        return
    if not isinstance(objects, (dict, list)) or not isinstance(edits, dict):
        raise ValueError("Expected named object edits")
    if isinstance(objects, list):
        named = {obj["Name"]: obj for obj in objects if isinstance(obj, dict) and "Name" in obj}
    else:
        named = objects
    for name, properties in edits.items():
        if name not in named and isinstance(objects, list):
            raise ValueError(f"Unknown object: {name}")
        current = named.setdefault(name, {})
        if not isinstance(properties, dict) or not isinstance(current, dict):
            raise ValueError(f"Expected properties for {name}")
        current.update(properties)


def load_example(path: Path) -> Dict:
    """Read a local YAML model with positive finite stage seconds.

    StageCount and one-based indices must be positive integers. An expanded
    table needs an explicit duration for every new row still present at EOF.
    """
    data = {}
    # Keep only assigned rows. A large count alone must not allocate a table.
    rows: dict[int, float] = {}
    count = 0
    for section, value in model_entries(path):
        if section != "General":
            if section in data and section.lower() in {"vessels", "lines", "buoys"}:
                _apply_objects(data[section], value)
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
    if count:
        general = data["General"]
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
            Dictionary of extracted features
        """
        features = self._define_feature_schema()
        
        data = load_example(yaml_path)
        stages = data.get("General", {}).get("StageDuration")
        if stages:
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
            
            # Extract components (simplified for now)
            if isinstance(data, dict):
                # Look for vessels
                if 'Vessels' in data or 'vessels' in data:
                    vessel_data = data.get('Vessels', data.get('vessels', {}))
                    features['components']['vessels']['count'] = len(vessel_data)
                
                # Look for lines
                if 'Lines' in data or 'lines' in data:
                    line_data = data.get('Lines', data.get('lines', {}))
                    features['components']['lines']['count'] = len(line_data)
                
                # Look for buoys
                if 'Buoys' in data or 'buoys' in data:
                    buoy_data = data.get('Buoys', data.get('buoys', {}))
                    # Count different buoy types
                    for buoy_name, buoy_info in buoy_data.items():
                        if isinstance(buoy_info, dict):
                            buoy_type = buoy_info.get('Type', '6DOF')
                            if '6' in str(buoy_type):
                                features['components']['buoys']['6d_buoys'] += 1
                            else:
                                features['components']['buoys']['3d_buoys'] += 1
                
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