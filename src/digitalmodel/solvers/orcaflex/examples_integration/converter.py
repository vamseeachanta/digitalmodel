"""
YAML Converter Module

Converts OrcaFlex .dat and .sim files to YAML format using the OrcFxAPI.
"""

import logging
from pathlib import Path
from typing import List, Tuple, Optional

from .analyzer import validate_model
from digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced import (
    OrcFxAPIUnavailableError,
)

logger = logging.getLogger(__name__)


class YamlConverter:
    """Converts OrcaFlex files to YAML format."""
    
    def __init__(self, use_mock: bool = False):
        """
        Initialize the converter.
        
        Args:
            use_mock: If True, record 'mock' results without converting (tests
                only). With use_mock=False a missing OrcFxAPI raises
                OrcFxAPIUnavailableError.
        """
        self.use_mock = use_mock
        self.ofx = None
        
        if not use_mock:
            try:
                import OrcFxAPI
            except ImportError as e:
                # No silent switch to mock output for a real conversion (#4962).
                raise OrcFxAPIUnavailableError(
                    "OrcFxAPI is not available, so YamlConverter cannot convert "
                    "OrcaFlex files. Install a licensed OrcaFlex with its Python "
                    "API, or pass use_mock=True (tests only: nothing is written)."
                    f" Import error: {e}"
                ) from e
            self.ofx = OrcFxAPI.Model()
            logger.info("OrcFxAPI loaded successfully")
    
    def convert_batch(self, file_paths: List[Path]) -> List[Tuple]:
        """
        Convert a batch of files to YAML.
        
        Args:
            file_paths: List of file paths to convert
            
        Returns:
            List of tuples (status, path, [error_message])
        """
        results = []
        destinations = set()
        
        for path in file_paths:
            try:
                if self.use_mock:
                    # Mock conversion for testing
                    results.append(('mock', str(path)))
                else:
                    yaml_path = Path(path).with_suffix('.yml')
                    destination = yaml_path.resolve()
                    if destination in destinations:
                        raise ValueError(f"Output collision at {yaml_path}")
                    destinations.add(destination)
                    # Real conversion using OrcFxAPI.  A .sim file holds a
                    # simulation and is opened with LoadSimulation.
                    if Path(path).suffix.lower() == '.sim':
                        self.ofx.LoadSimulation(str(path))
                    else:
                        self.ofx.LoadData(str(path))
                    self.ofx.SaveData(str(yaml_path))
                    results.append(('success', str(path)))
                    
            except Exception as e:
                results.append(('failed', str(path), str(e)))
                logger.error(f"Failed to convert {path}: {e}")
        
        return results
    
    def validate_yaml(self, yaml_path: Path) -> bool:
        """
        Validate a converted YAML file.
        
        Args:
            yaml_path: Path to YAML file
            
        Returns:
            True if valid, False otherwise
        """
        try:
            import yaml
            
            with open(yaml_path, 'r') as f:
                data = yaml.safe_load(f)
            
            validate_model(data)
            return True
            
        except Exception as e:
            logger.error(f"Validation failed for {yaml_path}: {e}")
            return False