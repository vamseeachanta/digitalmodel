"""OrcaFlex YAML file parser for RAO data extraction.

This parser extracts displacement RAOs from OrcaFlex YAML files.
Structure: VesselTypes > Vessel Type1 > Draughts > Draught1 > DisplacementRAOs
"""

from math import isclose
from pathlib import Path
from typing import Any, Dict, List, Optional, Tuple

import numpy as np
import yaml

from digitalmodel.common.limits import LIMIT_REL_TOL
from digitalmodel.common.validate import finite, finite_values, non_negative_values, real

from ..models.rao_data import (
    UnifiedRAOData,
    DisplacementRAO,
    DOFData,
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
            file_path: Path to an OrcaFlex YAML file. Each RAO block gives
                one finite real RAODirection in degrees. The grid uses one
                column per heading. The RAODirections metadata preserves
                the source order and multiplicity for symmetry checks.
                Rows give a positive period (infinity denotes zero frequency)
                and six finite real amplitude and phase pairs. Each distinct
                row frequency must match a unique explicit axis node within
                1e-9 relative tolerance (zero matches only zero). The last row
                supplies the grid value. RepeatedRAOPairs records duplicate
                (direction in degrees, frequency in rad/s) keys for mirroring.

        Returns:
            UnifiedRAOData with displacement RAOs

        Raises:
            OrcaFlexParseError: If file cannot be parsed or structure is invalid
            ValueError: If a direction, heading, period or motion value is invalid
        """
        try:
            with Path(file_path).open('r', encoding='utf-8') as f:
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

        frequencies, headings, dof_arrays, repeated = self._parse_orcaflex_rao_structure(rao_data_raw)

        # Keep all block directions even when Headings supplies the axis.
        info = {key: rao_data_raw[key] for key in ("RAOOrigin", "PhaseOrigin")
                if key in rao_data_raw}
        info["RAODirections"] = [b["RAODirection"] for b in rao_data_raw.get("RAOs", [])]
        if repeated:
            info["RepeatedRAOPairs"] = repeated
        metadata = RAOMetadata(
            source_file=str(file_path),
            source_format=SourceFormat.ORCAFLEX_YML,
            vessel_name=vessel_name,
            additional_info=info,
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

    def _parse_orcaflex_rao_structure(
        self, rao_data_raw: Any,
    ) -> Tuple[np.ndarray, np.ndarray, Dict[str, DOFData], List[Tuple[float, float]]]:
        """Read a displacement mapping and retain repeated direction-frequency keys.

        Headings and directions are finite degrees. Frequencies are finite,
        nonnegative rad/s. Rows contain a positive period in seconds (+inf
        for zero frequency) and six finite real amplitude/phase pairs.
        Explicit Frequencies or Periods must identify each supplied row
        frequency uniquely within 1e-9 relative tolerance, with no absolute floor.
        """
        if not isinstance(rao_data_raw, dict):
            raise OrcaFlexParseError(f"Expected dict for RAO data, got {type(rao_data_raw)}")

        headings = self._extract_headings(rao_data_raw)
        frequencies = self._extract_frequencies(rao_data_raw)
        rows_by_frequency = {}
        repeated = []
        for block in rao_data_raw.get("RAOs", []):
            heading = finite("RAODirection", block["RAODirection"])
            for key, rows in block.items():
                if "RAOPeriodOrFreq" not in key:
                    continue
                if not isinstance(rows, list):
                    raise ValueError("RAO period rows must be a list")
                for row in rows:
                    if not isinstance(row, list) or len(row) < 13:
                        raise ValueError("RAO row needs a period and six amplitude/phase pairs")
                    try:
                        period = real("RAO period", row[0])
                    except TypeError as exc:
                        raise ValueError(str(exc)) from exc
                    frequency = finite("RAO frequency", rao_period_to_frequency(period))
                    pairs = finite_values("RAO amplitudes and phases", row[1:13])
                    if pairs.ndim != 1:
                        raise ValueError("RAO amplitudes and phases must be scalars")
                    # Record collisions before the ordinary reader takes the last row.
                    by_heading = rows_by_frequency.setdefault(frequency, {})
                    if heading in by_heading:
                        repeated.append((heading, frequency))
                    by_heading[heading] = pairs.reshape(6, 2)

        # Drive the fill from the supplied rows so no unmatched row can disappear.
        dof_arrays = create_empty_rao_arrays(len(frequencies), len(headings))
        indices = {f: i for i, f in enumerate(frequencies)}
        explicit = "Frequencies" in rao_data_raw or "Periods" in rao_data_raw
        used = set()
        for frequency, by_heading in rows_by_frequency.items():
            if explicit:
                matches = [i for i, f in enumerate(frequencies)
                           if isclose(f, frequency, rel_tol=LIMIT_REL_TOL)]
                if len(matches) != 1:
                    raise ValueError(
                        f"RAO row frequency {frequency} rad/s matches {len(matches)} axis nodes")
                i = matches[0]
                if i in used:
                    raise ValueError(f"Distinct row frequencies map to frequency {frequencies[i]} rad/s")
                used.add(i)
            else:
                i = indices[frequency]
            for j, heading in enumerate(headings):
                values = by_heading.get(heading)
                if values is None:
                    continue
                for name, (amplitude, phase) in zip(self.dof_names, values):
                    dof = dof_arrays[name.lower()]
                    dof.amplitude[i, j] = amplitude
                    dof.phase[i, j] = phase

        return np.array(frequencies), np.array(headings), dof_arrays, repeated

    def _extract_headings(self, rao_data: Dict) -> List[float]:
        """Read a nonempty vector of finite Headings or infer it from RAO blocks."""
        if "RAOs" in rao_data:
            blocks = rao_data["RAOs"]
            if not isinstance(blocks, list) or not all(isinstance(b, dict) for b in blocks):
                raise ValueError("RAOs must be a list of direction records")
            directions = finite_values("RAODirection", [b.get("RAODirection") for b in blocks])
            if directions.ndim != 1 or not directions.size:
                raise ValueError("RAODirection must be one number per block")

        if "Headings" in rao_data:
            explicit = finite_values("Headings", rao_data["Headings"])
            if explicit.ndim != 1 or not explicit.size:
                raise ValueError("Headings must be a nonempty vector")
            headings = explicit.tolist()
        elif "RAOs" in rao_data:
            headings = list(set(directions.tolist()))
        else:
            # Try numeric keys
            headings = []
            for key in rao_data.keys():
                try:
                    heading = float(key)
                    headings.append(heading)
                except (ValueError, TypeError):
                    continue

        if not headings:
            # Default headings
            headings = list(range(0, 360, 15))

        return sorted(headings)

    def _extract_frequencies(self, rao_data: Dict) -> List[float]:
        """Read finite nonnegative frequencies or positive periods (including +inf)."""
        if "Frequencies" in rao_data:
            axis = non_negative_values("RAO frequencies", rao_data["Frequencies"])
            if axis.ndim != 1:
                raise ValueError("RAO frequencies must be a vector")
            frequencies = axis.tolist()
        else:
            raw_periods = rao_data.get("Periods")
            if "Periods" not in rao_data:
                raw_periods = []
                for block in rao_data.get("RAOs", []):
                    for key, rows in block.items():
                        if "RAOPeriodOrFreq" in key and isinstance(rows, list):
                            raw_periods.extend(row[0] for row in rows if isinstance(row, list) and row)
            try:
                periods = [real("RAO period", p) for p in raw_periods]
            except TypeError as exc:
                raise ValueError(f"Invalid RAO period: {exc}") from exc
            if "Periods" not in rao_data:
                periods = list(set(periods))
            frequencies = [rao_period_to_frequency(p) for p in periods]

        if not frequencies:
            raise OrcaFlexParseError("No frequencies found in RAO data")

        return sorted(frequencies)
