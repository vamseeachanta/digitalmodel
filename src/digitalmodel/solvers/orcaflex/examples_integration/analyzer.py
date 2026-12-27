"""
Feature Analyzer Module

Analyzes OrcaFlex YAML files to extract model features and characteristics.
"""

import json
import math
import logging
from pathlib import Path
from typing import Dict, List, Any
import yaml

logger = logging.getLogger(__name__)


def validate_model(data):
    """Check the structure of the model sections used for feature extraction."""
    sections = ("General", "Environment", "Buoys", "buoys")
    collections = ("Vessels", "vessels", "Lines", "lines", "3DBuoys", "6DBuoys")
    if not isinstance(data, dict) or not set(data).intersection(sections + collections):
        raise ValueError("Expected OrcaFlex model sections")
    for key in sections:
        if key in data and not isinstance(data[key], dict):
            raise ValueError(f"{key} must be a mapping")
    trains = data.get("Environment", {}).get("WaveTrains", [])
    if not isinstance(trains, list) or not all(isinstance(train, dict) for train in trains):
        raise ValueError("WaveTrains must be a list of mappings")
    for key in collections:
        if key in data and not isinstance(data[key], (list, dict)):
            raise ValueError(f"{key} must be a collection")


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
                'dynamic_analysis': None,
                'modal_analysis': False,
                'fatigue_analysis': False,
                'viv_analysis': False,
                'time_domain_duration': None
            },
            'environment': {
                'waves': {
                    'type': None,
                    'height': None,
                    'period': None
                },
                'current': {
                    'profile': None,
                    'surface_speed': None
                },
                'wind': {
                    'type': None,
                    'speed': None
                }
            }
        }
    
    def analyze_file(self, yaml_path: Path) -> Dict:
        """
        Analyze a single YAML file to extract features.
        
        Args:
            yaml_path: Path to YAML file
            
        Returns:
            Dictionary of extracted features
        """
        features = self._define_feature_schema()
        
        with yaml_path.open(encoding="utf-8-sig") as stream:
            data = yaml.safe_load(stream)
        validate_model(data)
        features["metadata"].update(name=yaml_path.stem, category=yaml_path.parent.name,
                                    file_size=yaml_path.stat().st_size)
        components = features["components"]
        for key in ("Vessels", "Lines"):
            components[key.lower()]["count"] = len(data.get(key, data.get(key.lower(), [])))
        buoys = components["buoys"]
        for dimension in (3, 6):
            buoys[f"{dimension}d_buoys"] = len(data.get(f"{dimension}DBuoys", []))
        for buoy in data.get("Buoys", data.get("buoys", {})).values():
            if isinstance(buoy, dict):
                key = "6d_buoys" if "6" in str(buoy.get("Type", "6DOF")) else "3d_buoys"
                buoys[key] += 1

        general = data.get("General", {})
        stages = general.get("StageDuration")
        if isinstance(stages, list) and stages and all(
                type(v) in (float, int) and math.isfinite(v) and v > 0 for v in stages):
            features["analysis"]["time_domain_duration"] = sum(stages)
            features["analysis"]["dynamic_analysis"] = True

        env = data.get("Environment", {})
        trains = env.get("WaveTrains", [])
        # A single scalar height and period cannot describe multiple wave trains.
        if len(trains) == 1:
            wave = trains[0]
            features["environment"]["waves"].update(
                type=wave.get("WaveType"), height=wave.get("WaveHeight"), period=wave.get("WavePeriod"))
        elif "Waves" in env:
            features["environment"]["waves"]["type"] = env["Waves"].get("Type")
        if "Current" in env:
            features["environment"]["current"]["profile"] = env["Current"].get("Profile")

        return features
    
    def analyze_directory(self, directory: Path) -> List[Dict]:
        """
        Analyze all YAML files in a directory.
        
        Args:
            directory: Directory containing YAML files
            
        Returns:
            List of feature dictionaries
        """
        results = []
        yaml_files = list(directory.glob('**/*.yml')) + list(directory.glob('**/*.yaml'))
        
        for yaml_file in yaml_files:
            logger.info(f"Analyzing {yaml_file}")
            features = self.analyze_file(yaml_file)
            results.append(features)
        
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