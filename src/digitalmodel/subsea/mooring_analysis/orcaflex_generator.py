#!/usr/bin/env python3
"""
ABOUTME: OrcaFlex model generator for mooring systems, creating YAML configurations
for lines, line types, anchors, and vessel connections.
"""

from math import isfinite, pi, sqrt
from numbers import Real
from typing import Dict, List
import yaml
from pathlib import Path
from tempfile import NamedTemporaryFile
import logging

from .models import (
    MooringSystem,
    MooringLine,
    MooringLineProperties,
    LineType
)

logger = logging.getLogger(__name__)


class OrcaFlexModelGenerator:
    """Generate OrcaFlex model files for mooring analysis."""

    def __init__(self, system: MooringSystem):
        """
        Initialize OrcaFlex model generator.

        Args:
            system: Complete mooring system configuration
        """
        self.system = system

    def _get_line_type_name(self, seg: MooringLineProperties) -> str:
        """
        Generate unique line type name for OrcaFlex.

        Args:
            seg: Mooring line segment properties

        Returns:
            Line type name string
        """
        if not isfinite(seg.diameter) or seg.diameter <= 0:
            raise ValueError("diameter must be finite and positive")
        return f"{seg.line_type.value}_{int(seg.diameter)}mm"

    def _unique_line_types(self) -> List[Dict]:
        """Line types keyed by name; a shared name must mean identical properties."""
        line_types: Dict[str, Dict] = {}
        for line in self.system.lines:
            for seg in line.segments:
                line_type = self.generate_line_type(seg)
                type_name = line_type["Name"]
                if type_name not in line_types:
                    line_types[type_name] = line_type
                elif line_types[type_name] != line_type:
                    first = line_types[type_name]
                    differences = ", ".join(
                        f"{key} ({first[key]} vs {value})"
                        for key, value in line_type.items() if first[key] != value
                    )
                    raise ValueError(
                        f"Line type name {type_name!r} is shared by segments "
                        f"with different properties: {differences}"
                    )
        return list(line_types.values())

    def generate_line_type(self, seg: MooringLineProperties) -> Dict:
        """
        Generate OrcaFlex line type definition.

        Args:
            seg: Mooring line segment properties

        Returns:
            Dictionary with OrcaFlex line type parameters
        """
        for field in ("diameter", "weight_water", "ea", "mbl"):
            value = getattr(seg, field)
            # bool is a numbers.Real; it would serialize as a YAML boolean.
            if isinstance(value, bool) or not isinstance(value, Real) or not isfinite(value):
                raise ValueError(f"{field} must be a finite number")
        for field in ("ea", "mbl"):
            if getattr(seg, field) <= 0:
                raise ValueError(f"{field} must be positive (kN)")
        type_name = self._get_line_type_name(seg)

        od_m = seg.diameter / 1000.0  # mm to m
        nominal_od = round(od_m, 4)
        if nominal_od <= 0:
            raise ValueError("diameter must be positive at the exported precision")

        # Mass per unit length in air (kg/m)
        # For chain: weight_water + displaced water weight
        geometry = {"OD": nominal_od}
        if seg.line_type == LineType.CHAIN:
            # Solid steel links: Archimedes gives m_wet = m_dry * (1 - rho_w / rho_s),
            # so m_dry = m_wet / (1 - rho_w / rho_s). A single nominal-diameter
            # cylinder is not the steel volume per metre of assembled chain.
            rho_steel = 7850.0  # kg/m^3, chain steel
            rho_water = 1025.0  # kg/m^3, seawater (as in generate_environment_data)
            mass_air = seg.weight_water / (1.0 - rho_water / rho_steel)
            # Exported precision: te/m to six decimals (1 g/m).
            if not isfinite(mass_air) or round(mass_air / 1000.0, 6) <= 0:
                raise ValueError("weight_water must yield a finite, positive exported chain mass")
            # The displaced area equals the volume of steel per metre of chain.
            geometry = {
                "OD": 2 * sqrt(mass_air / rho_steel / pi),
                "OuterContactDiameter": nominal_od,
                "NormalDragLiftDiameter": nominal_od,
                "AxialDragLiftDiameter": nominal_od,
                "StressOD": nominal_od,
            }
        else:
            # For wire/polyester, weight_water accounts for buoyancy. Displace
            # with the exported OD so the exported OD and mass imply the input
            # submerged mass (an unrounded OD could flip its sign).
            displaced_mass = 1025 * pi * (nominal_od / 2)**2
            mass_air = seg.weight_water + displaced_mass

        # Exported precision: te/m to six decimals (1 g/m), for every material.
        if not isfinite(mass_air) or round(mass_air / 1000.0, 6) <= 0:
            raise ValueError("dry mass per unit length must be finite and positive at the exported precision")

        return {
            'Name': type_name,
            'Category': seg.line_type.value.capitalize(),
            **geometry,
            # OrcaFlex SI units system is m, te, kN (see library_generator.py).
            'MassPerUnitLength': round(mass_air / 1000.0, 6),  # kg/m to te/m
            'EA': seg.ea,  # kN
            'EI': 0.0,  # Flexible line (no bending stiffness)
            'NormalDragCoefficient': seg.drag_coeff,
            'AxialDragCoefficient': 0.1,
            'NormalAddedMassCoefficient': 1.0,
            'AxialAddedMassCoefficient': 0.0,
            'MBL': seg.mbl,  # kN
        }

    def generate_line_data(self, line: MooringLine) -> Dict:
        """
        Generate OrcaFlex line data for a mooring line.

        Args:
            line: Mooring line configuration

        Returns:
            Dictionary with OrcaFlex line parameters
        """
        line_data = {
            'Name': line.line_id,
            'LineType': [],
            'Length': [],
            'TargetSegmentLength': [],
            'EndAConnection': 'Fixed',  # Anchor
            'EndAX': round(line.anchor.location[0], 2),
            'EndAY': round(line.anchor.location[1], 2),
            'EndAZ': round(line.anchor.location[2], 2),
            'EndBConnection': 'Vessel',  # Fairlead
            'EndBX': round(line.fairlead_location[0], 2),
            'EndBY': round(line.fairlead_location[1], 2),
            'EndBZ': round(line.fairlead_location[2], 2),
            'IncludeTorsion': 'No',
            'StaticsStep1': 'User specified profile',
        }

        # Add segments
        for seg in line.segments:
            if isinstance(seg.length, bool) or not isinstance(seg.length, Real):
                raise ValueError(
                    f"{line.line_id}: segment length must be finite and positive "
                    "at the exported precision (m)"
                )
            length = float(seg.length)
            exported_length = round(length, 2)
            if not isfinite(exported_length) or exported_length <= 0:
                raise ValueError(
                    f"{line.line_id}: segment length must be finite and positive "
                    "at the exported precision (m)"
                )
            line_data['LineType'].append(self._get_line_type_name(seg))
            line_data['Length'].append(exported_length)
            # Target segment length: ~20 segments per line section, floored at the
            # exported precision so a short section never exports a zero target.
            target_seg_length = max(0.01, min(10.0, length / 20))
            line_data['TargetSegmentLength'].append(round(target_seg_length, 2))

        return line_data

    def generate_vessel_data(self) -> Dict:
        """
        Generate vessel data for OrcaFlex.

        Returns:
            Dictionary with vessel parameters
        """
        vessel = self.system.vessel

        return {
            'Name': 'Vessel',
            'VesselType': vessel.vessel_type.upper(),
            'Length': round(vessel.length, 2),
            'Width': round(vessel.beam, 2),
            'Draft': round(vessel.draft, 2),
            'Displacement': round(vessel.displacement, 0),
            'Connection': 'Free',
            'InitialX': 0.0,
            'InitialY': 0.0,
            'InitialZ': 0.0,
            'InitialHeading': 0.0,
        }

    def generate_environment_data(self) -> Dict:
        """
        Generate environment data for OrcaFlex.

        Returns:
            Dictionary with environment parameters
        """
        return {
            'WaterDepth': round(self.system.water_depth, 2),
            'WaterDensity': 1.025,  # te/m^3 (OrcaFlex SI: m, te, kN)
            'Density': 1.025,  # native OrcaFlex key for the same seawater density
            'KinematicViscosity': 1.19e-6,
            'SeabedModel': 'Flat',
            'SeabedOriginX': 0.0,
            'SeabedOriginY': 0.0,
            'SeabedOriginZ': -round(self.system.water_depth, 2),
        }

    def generate_model_yml(self, output_path: str) -> str:
        """
        Generate complete YAML configuration for OrcaFlex model.

        Args:
            output_path: Path to save YAML file

        Returns:
            Path to generated file
        """
        line_types = self._unique_line_types()

        # Generate lines
        lines = [self.generate_line_data(line) for line in self.system.lines]

        # Build complete model
        environment = self.generate_environment_data()
        model = {
            'General': {
                'UnitsSystem': 'SI',
                'StageDuration': [
                    {'StaticState': 100.0},
                    {'InstantaneousChange': 0.0},
                    {'Simulation': 3600.0}  # 1 hour simulation
                ]
            },
            'Environment': environment,
            'Vessel': self.generate_vessel_data(),
            'LineTypes': line_types,
            'Lines': lines,
        }

        # Write YAML file
        output_file = Path(output_path)
        output_file.parent.mkdir(parents=True, exist_ok=True)

        from digitalmodel.solvers.orcaflex.yaml_utils import OrcaFlexDumper

        # Serialize before touching the destination. OrcaFlex rejects YAML aliases.
        text = yaml.dump(model, Dumper=OrcaFlexDumper, default_flow_style=False, sort_keys=False)
        stream = NamedTemporaryFile("w", dir=output_file.parent, encoding="utf-8", delete=False)
        temporary = Path(stream.name)
        try:
            with stream:
                stream.write(text)
            temporary.replace(output_file)
        finally:
            temporary.unlink(missing_ok=True)

        logger.info(f"Generated OrcaFlex model: {output_file}")
        logger.info(f"  - {len(line_types)} line types")
        logger.info(f"  - {len(lines)} mooring lines")

        return str(output_file)

    def generate_model_dict(self) -> Dict:
        """
        Generate complete model as dictionary (without writing to file).

        Returns:
            Dictionary with complete OrcaFlex model
        """
        line_types = self._unique_line_types()

        # Generate lines
        lines = [self.generate_line_data(line) for line in self.system.lines]

        return {
            'General': {
                'UnitsSystem': 'SI',
            },
            'Environment': self.generate_environment_data(),
            'Vessel': self.generate_vessel_data(),
            'LineTypes': line_types,
            'Lines': lines,
        }
