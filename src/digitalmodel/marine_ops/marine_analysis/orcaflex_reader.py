"""OrcaFlex YAML file parser for RAO data extraction.

This module provides functionality to parse OrcaFlex YAML files and extract
displacement RAO data following the specified structure:
VesselTypes > Name: Vessel Type1 > Draughts > Name: Draught1 > DisplacementRAOs: RAOs
"""

import yaml
from typing import Dict, List, Tuple, Any, Optional
import numpy as np
from pathlib import Path

from digitalmodel.common import validate

from .models.rao_data import rao_period_to_frequency


class OrcaFlexFileError(Exception):
    """Exception raised for OrcaFlex file parsing errors."""
    pass


class OrcaFlexReader:
    """Parser for OrcaFlex YAML files."""
    
    def __init__(self):
        """Initialize OrcaFlex reader."""
        self.vessel_types_key = "VesselTypes"
        self.draughts_key = "Draughts"
        self.displacement_raos_key = "DisplacementRAOs"
        
        # DOF mapping in OrcaFlex
        self.dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']
        self.dof_map = {name.lower(): idx for idx, name in enumerate(self.dof_names)}
    
    def parse_yml_file(self, file_path: str) -> Dict[str, Any]:
        """Read a YAML path with SI displacement RAOs per wave amplitude.

        Assume SI, forward/port/up and right-hand rotations when omitted.
        Angles default to degrees. The frequency and heading grid must have
        six finite amplitude/phase pairs per cell with nonnegative amplitudes.
        """
        try:
            with Path(file_path).open(encoding="utf-8") as f:
                documents = list(yaml.safe_load_all(f))
        except (OSError, TypeError, ValueError, yaml.YAMLError) as exc:
            raise OrcaFlexFileError(f"Failed to read YAML file {file_path}: {exc}") from exc

        # General can be in a separate document. A rotation per foot cannot
        # be combined with a crane offset in metres.
        data = None
        for doc in documents:
            if doc is None:
                continue
            if not isinstance(doc, dict):
                raise OrcaFlexFileError("Expected a YAML mapping")
            general = doc.get("General", {})
            if not isinstance(general, dict) or general.get("UnitsSystem", "SI") != "SI":
                raise OrcaFlexFileError("General.UnitsSystem must be SI for RAOs per metre")
            if data is None and self.vessel_types_key in doc:
                data = doc
        if data is None:
            raise OrcaFlexFileError(f"'{self.vessel_types_key}' not found in YAML file")
        
        vessel_types = data[self.vessel_types_key]
        
        # Find the vessel type (look for first vessel with proper structure)
        vessel_data = self._find_vessel_type(vessel_types)
        if not vessel_data:
            raise OrcaFlexFileError("No valid vessel type found in YAML file")
        
        vessel_name = vessel_data.get('Name', 'Unknown Vessel')
        
        # Navigate to Draughts
        if self.draughts_key not in vessel_data:
            raise OrcaFlexFileError(f"'{self.draughts_key}' not found in vessel data")
        
        draughts = vessel_data[self.draughts_key]
        
        # Find the draught (look for first draught with RAO data)
        draught_data = self._find_draught_with_raos(draughts)
        if not draught_data:
            raise OrcaFlexFileError("No draught with DisplacementRAOs found")
        
        # Extract RAO data
        if self.displacement_raos_key not in draught_data:
            raise OrcaFlexFileError(f"'{self.displacement_raos_key}' not found in draught data")
        
        rao_data_raw = draught_data[self.displacement_raos_key]
        
        # Match the crane-tip cross product. A reversed axis would require
        # a phase correction even when the angular units are already degrees.
        for key, allowed in (
            ("SurgePositive", ("forward",)),
            ("SwayPositive", ("port",)),
            ("HeavePositive", ("up",)),
            ("RollPositiveStarboard", ("down",)),
            ("PitchPositiveBow", ("down",)),
            ("YawPositiveBow", ("port",)),
            ("RAOWaveUnit", ("amplitude",)),
            ("RAOResponseUnits", ("degrees", "radians")),
            ("RAOPhaseUnitsConvention", ("degrees", "radians")),
        ):
            if key in vessel_data and vessel_data[key] not in allowed:
                raise OrcaFlexFileError(
                    f"{key}={vessel_data[key]!r} is not converted; expected one of {allowed}")

        tables = rao_data_raw.get("RAOs") if isinstance(rao_data_raw, dict) else None
        if not isinstance(tables, list) or not tables or not all(isinstance(t, dict) for t in tables):
            raise OrcaFlexFileError("Expected displacement RAO direction tables")
        axis = vessel_data.get("WavesReferredToBy", "period (s)")
        try:
            frequencies, headings, raos = self._parse_orcaflex_rao_data(rao_data_raw, axis)
            with np.errstate(over="raise"):
                if vessel_data.get("RAOResponseUnits") == "radians":
                    for dof in ("roll", "pitch", "yaw"):
                        raos[dof]["amplitude"] = np.rad2deg(raos[dof]["amplitude"])
                if vessel_data.get("RAOPhaseUnitsConvention") == "radians":
                    for response in raos.values():
                        response["phase"] = np.rad2deg(response["phase"])
        except (TypeError, ValueError, ArithmeticError, KeyError) as exc:
            raise OrcaFlexFileError(f"Invalid displacement RAOs: {exc}") from exc
        
        return {
            'frequencies': frequencies,
            'headings': headings,
            'raos': raos,
            'vessel_name': vessel_name
        }
    
    def _find_vessel_type(self, vessel_types: Any) -> Optional[Dict]:
        """Find a valid vessel type in the vessel types data."""
        if isinstance(vessel_types, dict):
            # Check if it's directly a vessel type with the right structure
            if 'Name' in vessel_types and self.draughts_key in vessel_types:
                return vessel_types
            
            # Otherwise, iterate through the dictionary
            for key, value in vessel_types.items():
                if isinstance(value, dict):
                    # Check if this looks like a vessel type
                    if 'Name' in value or self.draughts_key in value:
                        return value
                    
                    # Recursively check
                    result = self._find_vessel_type(value)
                    if result:
                        return result
        
        elif isinstance(vessel_types, list):
            # If it's a list, check each item
            for item in vessel_types:
                if isinstance(item, dict) and ('Name' in item or self.draughts_key in item):
                    return item
        
        return None
    
    def _find_draught_with_raos(self, draughts: Any) -> Optional[Dict]:
        """Find a draught that contains DisplacementRAOs."""
        if isinstance(draughts, dict):
            # Check if it directly contains DisplacementRAOs
            if self.displacement_raos_key in draughts:
                return draughts
            
            # Otherwise, iterate through the dictionary
            for key, value in draughts.items():
                if isinstance(value, dict):
                    # Check if this draught has DisplacementRAOs
                    if self.displacement_raos_key in value:
                        return value
                    
                    # Recursively check
                    result = self._find_draught_with_raos(value)
                    if result:
                        return result
        
        elif isinstance(draughts, list):
            # If it's a list, check each item
            for item in draughts:
                if isinstance(item, dict) and self.displacement_raos_key in item:
                    return item
        
        return None
    
    def _parse_orcaflex_rao_data(self, rao_data_raw: Any, axis="period (s)") -> Tuple[np.ndarray, np.ndarray, Dict]:
        """Parse OrcaFlex RAO data structure.
        
        Returns:
            Tuple of (frequencies, headings, raos_dict)
            where raos_dict contains amplitude and phase for each DOF
        """
        # OrcaFlex RAO data can be in various formats
        # Common format is a table with headings as columns and frequencies as rows
        
        if isinstance(rao_data_raw, dict):
            # Extract headings from the data structure
            headings = self._extract_headings(rao_data_raw)
            frequencies = self._extract_frequencies(rao_data_raw, axis)
            
            # Initialize RAO data structure
            raos = {
                dof.lower(): {
                    'amplitude': np.zeros((len(frequencies), len(headings))),
                    'phase': np.zeros((len(frequencies), len(headings)))
                }
                for dof in self.dof_names
            }
            
            # Parse RAO values
            self._fill_rao_values(rao_data_raw, frequencies, headings, raos, axis)
            
        elif isinstance(rao_data_raw, list):
            # If it's a list, it might be a table format
            frequencies, headings, raos = self._parse_table_format(rao_data_raw)
        
        else:
            raise OrcaFlexFileError(f"Unexpected RAO data format: {type(rao_data_raw)}")
        
        return np.array(frequencies), np.array(headings), raos
    
    def _extract_headings(self, rao_data: Dict) -> List[float]:
        """Extract heading values from RAO data structure."""
        headings = []
        
        # Common patterns for headings in OrcaFlex
        # They might be keys in the dictionary or in a 'Headings' field
        if 'Headings' in rao_data:
            headings = rao_data['Headings']
        elif 'RAOs' in rao_data:
            # Extract from RAO direction values
            headings_set = set()
            for rao_direction in rao_data['RAOs']:
                if 'RAODirection' in rao_direction:
                    headings_set.add(rao_direction['RAODirection'])
            headings = list(headings_set)
        else:
            # Look for numeric keys that could be headings
            for key in rao_data.keys():
                try:
                    heading = float(key)
                    headings.append(heading)
                except (ValueError, TypeError):
                    continue
        
        if not headings:
            # Default headings if not found
            headings = list(range(0, 360, 15))  # 0 to 345 in 15-degree increments
        
        return sorted(headings)
    
    @staticmethod
    def _angular_frequency(value, axis):
        """Read positive periods (+inf denotes zero) or finite nonnegative Hz or rad/s."""
        if axis == "period (s)":
            period = validate.real("RAO period", value)
            return validate.finite("angular frequency", rao_period_to_frequency(period))
        if axis not in ("frequency (rad/s)", "frequency (Hz)"):
            raise OrcaFlexFileError(f"Unknown WavesReferredToBy {axis!r}")
        frequency = validate.non_negative("frequency", value)
        if axis == "frequency (Hz)":
            return validate.finite("angular frequency", 2 * np.pi * frequency)
        return frequency

    def _extract_frequencies(self, rao_data: Dict, axis="period (s)") -> List[float]:
        """Extract frequency values from RAO data structure."""
        frequencies = []
        
        # Common patterns for frequencies in OrcaFlex
        if 'Frequencies' in rao_data:
            frequencies = rao_data['Frequencies']
        elif 'Periods' in rao_data:
            # Convert periods to frequencies
            periods = rao_data['Periods']
            frequencies = [rao_period_to_frequency(p) for p in periods]
        elif 'RAOs' in rao_data:
            # Extract from the RAO data structure
            periods_set = set()
            for rao_direction in rao_data['RAOs']:
                # Look for the data key (it has a long name with comma-separated fields)
                for key, value in rao_direction.items():
                    if 'RAOPeriodOrFreq' in key and isinstance(value, list):
                        # Extract periods/frequencies from the first column of each row
                        for row in value:
                            if isinstance(row, list) and len(row) > 0:
                                periods_set.add(row[0])  # First column is period/frequency
            
            frequencies = [self._angular_frequency(p, axis) for p in periods_set]
        
        if not frequencies:
            raise OrcaFlexFileError("No frequencies found in RAO data")
        
        return sorted(frequencies)
    
    def _fill_rao_values(self, rao_data: Dict, frequencies: List[float],
                         headings: List[float], raos: Dict, axis="period (s)") -> None:
        """Fill a complete grid of six motion pairs at finite headings and frequencies.

        Each direction table has one axis column and alternating nonnegative
        amplitudes and finite phases. Validate the cells before any float cast.
        """
        frequencies = validate.non_negative_values("frequencies", frequencies)
        headings = validate.finite_values("headings", headings)
        lookup = {}
        for table in rao_data["RAOs"]:
            heading = validate.finite("RAODirection", table["RAODirection"])
            columns = [key for key in table if key.startswith("RAOPeriodOrFreq")]
            if len(columns) != 1 or not table[columns[0]]:
                raise OrcaFlexFileError("Expected one nonempty RAO table per direction")
            for row in table[columns[0]]:
                if not isinstance(row, list) or len(row) != 13:
                    raise OrcaFlexFileError("Expected a period or frequency and six RAO pairs")
                frequency = self._angular_frequency(row[0], axis)
                amplitudes = validate.non_negative_values("RAO amplitudes", row[1::2])
                phases = validate.finite_values("RAO phases", row[2::2])
                if amplitudes.ndim != 1 or phases.ndim != 1:
                    raise OrcaFlexFileError("Expected scalar amplitudes and phases")
                if (frequency, heading) in lookup:
                    raise OrcaFlexFileError("Duplicate RAO frequency and heading")
                lookup[frequency, heading] = amplitudes, phases

        for i, freq in enumerate(frequencies):
            for j, heading in enumerate(headings):
                if (freq, heading) not in lookup:
                    raise OrcaFlexFileError(f"Missing RAO at {freq} rad/s, {heading} deg")
                amplitudes, phases = lookup[freq, heading]
                for dof, index in self.dof_map.items():
                    raos[dof]["amplitude"][i, j] = amplitudes[index]
                    raos[dof]["phase"][i, j] = phases[index]

    def _parse_table_format(self, rao_table: List) -> Tuple[List[float], List[float], Dict]:
        """Parse RAO data in table format."""
        # This would handle cases where RAO data is provided as a list of rows
        # Implementation would depend on specific OrcaFlex table format
        
        # Placeholder implementation
        frequencies = []
        headings = []
        raos = {
            dof.lower(): {
                'amplitude': np.array([]),
                'phase': np.array([])
            }
            for dof in self.dof_names
        }
        
        # Actual parsing logic would go here
        
        return frequencies, headings, raos
