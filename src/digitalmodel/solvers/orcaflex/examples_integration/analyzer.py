"""
Feature Analyzer Module

Analyzes OrcaFlex YAML files to extract model features and characteristics.
"""

import hashlib
import json
import logging
import re
from pathlib import Path
from typing import Any, Dict, Iterator, List

from ruamel.yaml.error import YAMLError
from ruamel.yaml.nodes import MappingNode, SequenceNode

from digitalmodel.common import validate
from digitalmodel.solvers.orcaflex.simulation_stages import model_yaml_reader

logger = logging.getLogger(__name__)


def _model_entries(
    path: Path, root: Path, parents: tuple[Path, ...] = (),
) -> Iterator[tuple[str, Any]]:
    """Yield top-level assignments in order, expanding local YAML includes only."""
    if path in parents or not path.is_relative_to(root):
        raise ValueError("Cyclic or external IncludeFile")
    reader = model_yaml_reader()
    with path.open(encoding="utf-8-sig") as stream:
        document = reader.compose(stream)
    sequence = isinstance(document, SequenceNode)
    sections = document.value if sequence else [document]
    if not sections:
        raise ValueError("Expected a non-empty include sequence")
    for section in sections:
        if not isinstance(section, MappingNode):
            raise ValueError("Expected an OrcaFlex mapping")
        reader.constructor.flatten_mapping(section)
        if sequence and len(section.value) != 1:
            raise ValueError("Expected one IncludeFile per sequence entry")
        for key, node in section.value:
            name = key.value
            if not isinstance(name, str):
                raise ValueError("Expected an OrcaFlex property name")
            if name in ("IncludeFile", "includefile"):
                target = reader.constructor.construct_object(node, deep=True)
                if not isinstance(target, str) or not target.strip():
                    raise ValueError("IncludeFile requires a relative YAML path")
                relative = Path(target.replace("\\", "/"))
                if relative.is_absolute():
                    raise ValueError("IncludeFile requires a relative YAML path")
                child = (path.parent / relative).resolve()
                if child.suffix.lower() not in (".yml", ".yaml"):
                    raise ValueError("IncludeFile requires a YAML file")
                yield from _model_entries(child, root, (*parents, path))
            elif sequence:
                raise ValueError("Expected an IncludeFile sequence")
            elif name == "General":
                if not isinstance(node, MappingNode):
                    raise ValueError("General must be a mapping")
                reader.constructor.flatten_mapping(node)
                yield name, reader.constructor.construct_pairs(node, deep=True)
            else:
                yield name, reader.constructor.construct_object(node, deep=True)


def load_example(path: Path) -> Dict:
    """Read a model with positive finite stage seconds and one-based row edits."""
    path = path.resolve()
    data = {}
    for section, value in _model_entries(path, path.parent):
        if section != "General":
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
                general[name] = stages.tolist()
            elif isinstance(name, str) and name.startswith("StageDuration["):
                match = re.fullmatch(r"StageDuration\[([1-9][0-9]*)\]", name)
                stages = general.get("StageDuration", [])
                index = int(match[1]) if match else 0
                if not 1 <= index <= len(stages):
                    raise ValueError(f"Unresolved General.StageDuration edit: {name}")
                try:
                    stages[index - 1] = validate.positive(f"General.{name}", setting)
                except TypeError as exc:
                    raise ValueError(str(exc)) from exc
            else:
                general[name] = setting
    stages = data.get("General", {}).get("StageDuration")
    if stages:
        validate.finite("General.StageDuration total", sum(stages))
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