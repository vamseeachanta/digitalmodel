"""OrcaFlex YAML file parser for RAO data extraction.

This parser extracts displacement RAOs from OrcaFlex YAML files.
Structure: VesselTypes > Vessel Type1 > Draughts > Draught1 > DisplacementRAOs
"""

import re
from decimal import Decimal

import yaml
from typing import Dict, List, Tuple, Optional, Any
from pathlib import Path
import numpy as np

from digitalmodel.common import validate

from ..models.rao_data import (
    UnifiedRAOData,
    DisplacementRAO,
    RAOMetadata,
    SourceFormat,
    rao_period_to_frequency,
    create_empty_rao_arrays
)


# PyYAML leaves OrcaFlex numbers such as 652e-21 as strings.
_EXPONENT = re.compile(r"[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)[Ee][+-]?[0-9]+")


class _OrcaFlexLoader(yaml.SafeLoader):
    """Keep the decimal places printed in YAML, including trailing zeros."""


_OrcaFlexLoader.add_constructor(
    "tag:yaml.org,2002:float",
    lambda loader, node: loader.construct_yaml_float(node)
    if node.value.lower().endswith((".inf", ".nan")) else Decimal(node.value),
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

    def parse_yml_file(self, file_path: str | Path) -> UnifiedRAOData:
        """Parse OrcaFlex YAML file and extract RAO data.

        Args:
            file_path: String or Path to a UTF-8 OrcaFlex model. SI and US
                fix length to m and ft respectively. User models must specify
                General.LengthUnits as m or ft. Undeclared units default to SI.
                Displacement RAOs must form a complete grid of finite headings
                and positive periods (including +inf) or finite nonnegative
                frequencies, with six finite nonnegative amplitudes and six
                finite phases per row.

        Returns:
            UnifiedRAOData with displacement RAOs

        Raises:
            OrcaFlexParseError: If file cannot be parsed or structure is invalid
        """
        try:
            with Path(file_path).open(encoding='utf-8') as f:
                # Handle multi-document YAML
                documents = list(yaml.load_all(f, Loader=_OrcaFlexLoader))
                data = self._find_vessel_types_document(documents)
        except Exception as e:
            raise OrcaFlexParseError(f"Failed to read YAML file {file_path}: {str(e)}")

        if not isinstance(data, dict) or not data:
            raise OrcaFlexParseError("Empty or invalid YAML file")

        # General can be in a separate YAML document from VesselTypes.
        settings = [doc["General"] for doc in documents if isinstance(doc, dict) and "General" in doc]
        general = settings[0] if settings else {}
        if len(settings) > 1 or not isinstance(general, dict):
            raise OrcaFlexParseError("Expected a single General mapping")
        system = general.get("UnitsSystem", "SI")
        defaults = {"SI": "m", "US": "ft", "USER": None}
        if not isinstance(system, str) or system.upper() not in defaults:
            raise OrcaFlexParseError(f"Unsupported General.UnitsSystem {system!r}")
        default = defaults[system.upper()]
        length = general.get("LengthUnits", default)
        if default is not None and length != default:
            raise OrcaFlexParseError("General.LengthUnits conflicts with UnitsSystem")

        # Navigate structure
        vessel_data = self._navigate_to_vessel_type(data)
        vessel_name = vessel_data.get('Name', 'Unknown Vessel')

        draught_data = self._navigate_to_draught(vessel_data)
        rao_data_raw = self._extract_displacement_raos_raw(draught_data)

        # Parse RAO structure
        frequencies, headings, dof_arrays = self._parse_orcaflex_rao_structure(
            rao_data_raw, vessel_data, length_unit=length
        )

        # Create metadata
        metadata = RAOMetadata(
            source_file=str(file_path),
            source_format=SourceFormat.ORCAFLEX_YML,
            vessel_name=vessel_name,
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
        self, rao_data_raw: Any, vessel: Dict, *, length_unit: str = "m"
    ) -> Tuple[np.ndarray, np.ndarray, Dict]:
        """Read a complete grid of unique, amplitude-normalized displacement RAOs.

        The RAO and vessel mappings supply finite headings in degrees, positive
        periods (including +inf) or finite nonnegative frequencies, and six
        finite nonnegative amplitude and finite phase pairs per row. Row
        fields also accept finite decimal E notation. Angles use radians
        or degrees. Wave amplitude uses m or ft. Only printed decimals can
        reconcile a unique rounded period across disjoint headings.
        """
        if not isinstance(rao_data_raw, dict) or not isinstance(vessel, dict):
            raise OrcaFlexParseError("Expected RAO and vessel mappings")
        if not isinstance(length_unit, str) or length_unit not in ("m", "ft"):
            raise OrcaFlexParseError("Expected General.LengthUnits of m or ft")
        # Orcina vessel conventions give rotations per wave amplitude. NIST defines the foot exactly.
        metres_per_unit = 0.3048 if length_unit == "ft" else 1.0

        wave_unit = vessel.get("RAOWaveUnit", "amplitude")
        if not isinstance(wave_unit, str) or wave_unit.lower() != "amplitude":
            raise OrcaFlexParseError(f"Unsupported RAOWaveUnit {wave_unit!r}, expected amplitude")
        units = vessel.get("WavesReferredToBy", "period (s)")
        if not isinstance(units, str):
            raise OrcaFlexParseError("Expected a wave period or frequency convention")
        units = units.lower()
        response = vessel.get("RAOResponseUnits", "degrees")
        phase_units = vessel.get("RAOPhaseUnitsConvention", "degrees")
        for unit in (response, phase_units):
            if not isinstance(unit, str) or unit.lower() not in ("degrees", "radians"):
                raise OrcaFlexParseError(f"Unsupported angular units {unit!r}")
        rotation_scale = (180 / np.pi if response.lower() == "radians" else 1) / metres_per_unit
        phase_scale = 180 / np.pi if phase_units.lower() == "radians" else 1

        groups = rao_data_raw.get("RAOs")
        if not isinstance(groups, list) or not groups:
            raise OrcaFlexParseError("Expected RAO direction groups")
        lookup = {}
        periods = {}
        directions = set()
        try:
            for group in groups:
                if not isinstance(group, dict):
                    raise OrcaFlexParseError("Expected an RAO direction group")
                heading = validate.finite("RAODirection", group.get("RAODirection"))
                directions.add(heading)
                for key, rows in group.items():
                    if not isinstance(key, str) or "RAOPeriodOrFreq" not in key:
                        continue
                    if not isinstance(rows, list):
                        raise OrcaFlexParseError("Expected a list of RAO rows")
                    for row in rows:
                        if not isinstance(row, list) or len(row) != 13:
                            raise OrcaFlexParseError("Expected 13 fields per RAO row")
                        row = [
                            Decimal(field)
                            if isinstance(field, str) and _EXPONENT.fullmatch(field) else field
                            for field in row
                        ]
                        freq = self._frequency(row[0], units)
                        observations = lookup.setdefault(freq, {})
                        if heading in observations:
                            raise OrcaFlexParseError(f"Duplicate RAO at {freq} rad/s, {heading} degrees")
                        if units == "period (s)" and isinstance(row[0], Decimal):
                            # The most precise spelling constrains every heading at this period.
                            period = row[0]
                            periods[freq] = min(
                                periods.get(freq, period), period, key=lambda p: p.as_tuple().exponent
                            )
                        amplitudes = validate.non_negative_values("RAO amplitudes", row[1::2])
                        phases = validate.finite_values("RAO phases", row[2::2])
                        if amplitudes.shape != (6,) or phases.shape != (6,):
                            raise OrcaFlexParseError("Expected scalar amplitudes and phases")
                        with np.errstate(over="raise"):
                            amplitudes[3:] *= rotation_scale
                            phases *= phase_scale
                        observations[heading] = amplitudes, phases

            headings = sorted(directions)
            if "Headings" in rao_data_raw:
                declared = validate.finite_values("Headings", rao_data_raw["Headings"])
                if declared.ndim != 1 or sorted(declared) != headings:
                    raise OrcaFlexParseError("Headings do not match RAO directions")
            # Step1.yml prints 125.6637061 s as 125.7 s for one heading.
            # Only join complementary rows with an unambiguous decimal match.
            partial = [f for f in periods if len(lookup[f]) < len(headings)]
            if len(partial) == 2:
                fine, coarse = sorted(partial, key=lambda f: periods[f].as_tuple().exponent)
                rounded = periods[coarse]
                matches = [f for f, p in periods.items()
                           if f != coarse and p.quantize(rounded) == rounded]
                if (rounded != rounded.to_integral_value() and matches == [fine]
                        and lookup[fine].keys().isdisjoint(lookup[coarse])):
                    lookup[fine].update(lookup.pop(coarse))
            frequencies = sorted(lookup)
            if "Periods" in rao_data_raw or "Frequencies" in rao_data_raw:
                if self._extract_frequencies(rao_data_raw) != frequencies:
                    raise OrcaFlexParseError("Declared frequencies do not match RAO rows")
        except (TypeError, ValueError, ArithmeticError) as exc:
            raise OrcaFlexParseError(str(exc)) from exc

        if not lookup or any(len(rows) != len(headings) for rows in lookup.values()):
            raise OrcaFlexParseError("Missing RAO observations in frequency-heading grid")
        dof_arrays = create_empty_rao_arrays(len(frequencies), len(headings))
        for i, freq in enumerate(frequencies):
            for j, heading in enumerate(headings):
                amplitudes, phases = lookup[freq][heading]
                for k, name in enumerate(self.dof_names):
                    dof = dof_arrays[name.lower()]
                    dof.amplitude[i, j] = amplitudes[k]
                    dof.phase[i, j] = phases[k]

        return np.array(frequencies), np.array(headings), dof_arrays

    @staticmethod
    def _frequency(value, units):
        """Convert positive seconds (including +inf) or nonnegative finite Hz or rad/s."""
        if units == "period (s)":
            # Only an explicit infinite period represents DC, never decimal overflow.
            period = (validate.finite("RAO period", value) if isinstance(value, Decimal)
                      else validate.real("RAO period", value))
            return validate.finite("frequency", rao_period_to_frequency(period))
        frequency = validate.non_negative("frequency", value)
        if units == "frequency (hz)":
            return validate.finite("frequency", 2 * np.pi * frequency)
        if units == "frequency (rad/s)":
            return frequency
        raise OrcaFlexParseError(f"Unknown wave convention {units}")

    def _extract_frequencies(self, rao_data: Dict, units="period (s)") -> List[float]:
        """Read positive periods or nonnegative frequencies from axes or row starts."""
        if "Frequencies" in rao_data:
            frequencies = [self._frequency(x, "frequency (rad/s)") for x in rao_data["Frequencies"]]
        elif "Periods" in rao_data:
            frequencies = [self._frequency(x, "period (s)") for x in rao_data["Periods"]]
        else:
            frequencies = {self._frequency(row[0], units)
                           for direction in rao_data.get("RAOs", [])
                           for key, rows in direction.items() if "RAOPeriodOrFreq" in key
                           for row in rows}
        if not frequencies:
            raise OrcaFlexParseError("No frequencies found in RAO data")
        return sorted(frequencies)
