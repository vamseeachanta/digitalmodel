"""OrcaFlex YAML file parser for RAO data extraction.

This parser extracts displacement RAOs from OrcaFlex YAML files.
Structure: VesselTypes > Vessel Type1 > Draughts > Draught1 > DisplacementRAOs
"""

import yaml
from typing import Dict, List, Tuple, Optional, Any
import numpy as np

from digitalmodel.common.validate import finite, finite_values, non_negative_values, real

from ..models.rao_data import (
    UnifiedRAOData,
    DisplacementRAO,
    RAOMetadata,
    SourceFormat,
    rao_period_to_frequency,
    create_empty_rao_arrays
)


class OrcaFlexParseError(Exception):
    """Exception raised for OrcaFlex file parsing errors."""
    pass


class OrcaFlexYMLParser:
    """Parser for OrcaFlex YAML files to extract RAO data.

    Currently supports:
    - Displacement RAOs from VesselTypes structure

    Future support planned:
    - Velocity RAOs (if available in OrcaFlex format)
    - Acceleration RAOs (if available in OrcaFlex format)

    Example:
        >>> parser = OrcaFlexYMLParser()
        >>> rao_data = parser.parse_yml_file('vessel.yml')
        >>> print(rao_data.displacement.frequencies)
    """

    def __init__(self):
        """Initialize OrcaFlex YAML parser."""
        self.vessel_types_key = "VesselTypes"
        self.draughts_key = "Draughts"
        self.displacement_raos_key = "DisplacementRAOs"

        # DOF names in OrcaFlex
        self.dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']

    def parse_yml_file(self, file_path: str) -> UnifiedRAOData:
        """Parse OrcaFlex YAML file and extract RAO data.

        Args:
            file_path: Path to OrcaFlex YAML with finite headings, positive
                periods (infinity for DC) and a row at every period and
                heading. Each row has six nonnegative finite amplitudes
                and six finite phases. Vessel conventions are retained.

        Returns:
            UnifiedRAOData with displacement RAOs

        Raises:
            OrcaFlexParseError: If file cannot be parsed or structure is invalid
        """
        try:
            with open(file_path, 'r', encoding='utf-8') as f:
                # Handle multi-document YAML
                documents = list(yaml.safe_load_all(f))
                data = self._find_vessel_types_document(documents)
        except Exception as e:
            raise OrcaFlexParseError(f"Failed to read YAML file {file_path}: {str(e)}")

        if not data:
            raise OrcaFlexParseError("Empty or invalid YAML file")

        # Navigate structure
        vessel_data = self._navigate_to_vessel_type(data)
        vessel_name = vessel_data.get('Name', 'Unknown Vessel')

        draught_data = self._navigate_to_draught(vessel_data)
        rao_data_raw = self._extract_displacement_raos_raw(draught_data)

        # Parse RAO structure
        frequencies, headings, dof_arrays = self._parse_orcaflex_rao_structure(rao_data_raw)

        # Create metadata
        metadata = RAOMetadata(
            source_file=str(file_path),
            source_format=SourceFormat.ORCAFLEX_YML,
            vessel_name=vessel_name,
            additional_info={key: vessel_data[key] for key in (
                "RAOPhaseConvention", "RAOPhaseUnitsConvention", "RAOPhaseRelativeToConvention",
                "HeavePositive", "RollPositiveStarboard", "PitchPositiveBow",
                "RAOResponseUnits", "RAOWaveUnit") if key in vessel_data},
            license_required=False  # YAML reading doesn't require license
        )

        # Create DisplacementRAO
        displacement_rao = DisplacementRAO(
            frequencies=frequencies,
            headings=headings,
            surge=dof_arrays['surge'],
            sway=dof_arrays['sway'],
            heave=dof_arrays['heave'],
            roll=dof_arrays['roll'],
            pitch=dof_arrays['pitch'],
            yaw=dof_arrays['yaw'],
            metadata=metadata
        )

        # Return as UnifiedRAOData
        return UnifiedRAOData(
            displacement=displacement_rao,
            metadata=metadata
        )

    def _find_vessel_types_document(self, documents: List) -> Optional[Dict]:
        """Find the YAML document containing VesselTypes."""
        if len(documents) == 1:
            return documents[0]

        for doc in documents:
            if doc and self.vessel_types_key in doc:
                return doc

        # Fallback to first document
        return documents[0] if documents else None

    def _navigate_to_vessel_type(self, data: Dict) -> Dict:
        """Navigate to vessel type data in YAML structure."""
        if self.vessel_types_key not in data:
            raise OrcaFlexParseError(f"'{self.vessel_types_key}' not found in YAML")

        vessel_types = data[self.vessel_types_key]
        vessel_data = self._find_vessel_type(vessel_types)

        if not vessel_data:
            raise OrcaFlexParseError("No valid vessel type found")

        return vessel_data

    def _find_vessel_type(self, vessel_types: Any) -> Optional[Dict]:
        """Find a valid vessel type in the data structure."""
        if isinstance(vessel_types, dict):
            # Check if it's directly a vessel type
            if 'Name' in vessel_types and self.draughts_key in vessel_types:
                return vessel_types

            # Search in nested dictionaries
            for key, value in vessel_types.items():
                if isinstance(value, dict):
                    if 'Name' in value or self.draughts_key in value:
                        return value
                    result = self._find_vessel_type(value)
                    if result:
                        return result

        elif isinstance(vessel_types, list):
            for item in vessel_types:
                if isinstance(item, dict) and ('Name' in item or self.draughts_key in item):
                    return item

        return None

    def _navigate_to_draught(self, vessel_data: Dict) -> Dict:
        """Navigate to draught data containing RAOs."""
        if self.draughts_key not in vessel_data:
            raise OrcaFlexParseError(f"'{self.draughts_key}' not found in vessel data")

        draughts = vessel_data[self.draughts_key]
        draught_data = self._find_draught_with_raos(draughts)

        if not draught_data:
            raise OrcaFlexParseError("No draught with DisplacementRAOs found")

        return draught_data

    def _find_draught_with_raos(self, draughts: Any) -> Optional[Dict]:
        """Find draught containing DisplacementRAOs."""
        if isinstance(draughts, dict):
            if self.displacement_raos_key in draughts:
                return draughts

            for key, value in draughts.items():
                if isinstance(value, dict):
                    if self.displacement_raos_key in value:
                        return value
                    result = self._find_draught_with_raos(value)
                    if result:
                        return result

        elif isinstance(draughts, list):
            for item in draughts:
                if isinstance(item, dict) and self.displacement_raos_key in item:
                    return item

        return None

    def _extract_displacement_raos_raw(self, draught_data: Dict) -> Any:
        """Extract raw displacement RAO data from draught."""
        if self.displacement_raos_key not in draught_data:
            raise OrcaFlexParseError(
                f"'{self.displacement_raos_key}' not found in draught data"
            )

        return draught_data[self.displacement_raos_key]

    def _parse_orcaflex_rao_structure(self, rao_data_raw: Any) -> Tuple[np.ndarray, np.ndarray, Dict]:
        """Read a complete displacement grid from a mapping of direction tables.

        Each finite heading in degrees needs one row per positive period in
        seconds (+inf for DC), with six nonnegative amplitudes and finite phases.
        Declared axes define the required grid when present.
        """
        if not isinstance(rao_data_raw, dict):
            raise OrcaFlexParseError(f"Expected dict for RAO data, got {type(rao_data_raw)}")
        tables = rao_data_raw.get("RAOs")
        if not isinstance(tables, list) or not tables or not all(isinstance(t, dict) for t in tables):
            raise ValueError("Missing RAO direction tables")

        headings = self._extract_headings(rao_data_raw)
        frequencies = self._extract_frequencies(rao_data_raw)
        freq_index = {freq: i for i, freq in enumerate(frequencies)}
        head_index = {head: j for j, head in enumerate(headings)}
        dof_arrays = create_empty_rao_arrays(len(frequencies), len(headings))
        # A zero transfer is valid only when the file supplied that cell.
        supplied = np.zeros((len(frequencies), len(headings)), dtype=bool)
        for table in tables:
            heading = finite("RAODirection", table.get("RAODirection"))
            if heading not in head_index:
                raise ValueError(f"RAODirection {heading:g} deg outside declared headings")
            j = head_index[heading]
            columns = [rows for key, rows in table.items() if key.startswith("RAOPeriodOrFreq")]
            if len(columns) != 1 or not isinstance(columns[0], list) or not columns[0]:
                raise ValueError(f"Missing RAO data at {heading:g} deg, expected one nonempty table")
            for row in columns[0]:
                if not isinstance(row, list) or len(row) != 13:
                    raise ValueError("expected a period and six RAO amplitude/phase pairs")
                freq = rao_period_to_frequency(real("RAO period", row[0]))
                if freq not in freq_index:
                    raise ValueError(f"RAO frequency {freq:g} rad/s outside declared frequencies")
                i = freq_index[freq]
                if supplied[i, j]:
                    raise ValueError(f"Duplicate RAO at {freq:g} rad/s, {heading:g} deg")
                amplitudes = non_negative_values("RAO amplitudes", row[1::2])
                phases = finite_values("RAO phases", row[2::2])
                if amplitudes.ndim != 1 or phases.ndim != 1:
                    raise ValueError("expected scalar RAO amplitudes and phases")
                for k, name in enumerate(self.dof_names):
                    dof = dof_arrays[name.lower()]
                    dof.amplitude[i, j] = amplitudes[k]
                    dof.phase[i, j] = phases[k]
                supplied[i, j] = True

        if not supplied.all():
            i, j = np.unravel_index(supplied.argmin(), supplied.shape)
            raise ValueError(f"Missing RAO at {frequencies[i]:g} rad/s, {headings[j]:g} deg")
        return np.array(frequencies), np.array(headings), dof_arrays

    def _extract_headings(self, rao_data: Dict) -> List[float]:
        """Read finite headings in degrees from a declared vector or direction tables."""
        if "Headings" in rao_data:
            headings = finite_values("RAO headings", rao_data["Headings"])
            if headings.ndim != 1 or not headings.size:
                raise ValueError("RAO headings must be a nonempty vector")
            return sorted(headings)
        return sorted({finite("RAODirection", table.get("RAODirection"))
                       for table in rao_data["RAOs"]})

    def _extract_frequencies(self, rao_data: Dict) -> List[float]:
        """Read nonnegative rad/s or positive periods in seconds (+inf for DC)."""
        if "Frequencies" in rao_data:
            frequencies = rao_data["Frequencies"]
        elif "Periods" in rao_data:
            frequencies = [rao_period_to_frequency(real("RAO period", p))
                           for p in rao_data["Periods"]]
        else:
            frequencies = list({
                rao_period_to_frequency(real("RAO period", row[0]))
                for table in rao_data.get("RAOs", [])
                for key, rows in table.items()
                if key.startswith("RAOPeriodOrFreq") and isinstance(rows, list)
                for row in rows if isinstance(row, list) and row
            })
        values = non_negative_values("RAO frequencies", frequencies)
        if values.ndim != 1 or not values.size:
            raise ValueError("Missing RAO frequency vector")
        return sorted(values)
