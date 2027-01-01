#!/usr/bin/env python3
"""
OrcaWave to OrcaFlex Converter
Converts OrcaWave diffraction analysis results to OrcaFlex vessel type format
"""

from tempfile import TemporaryDirectory
import sys
import yaml
from digitalmodel.common import validate
from digitalmodel.common.yaml_dump import NoAliasDumper
import json
import h5py
import logging
import argparse
import numpy as np
import pandas as pd
from pathlib import Path
from typing import Dict, List, Any, Optional
from dataclasses import dataclass, asdict
import re

# Setup logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)

@dataclass
class VesselData:
    """Container for vessel hydrodynamic data"""
    name: str
    frequencies: np.ndarray
    directions: np.ndarray
    added_mass: np.ndarray  # Shape: (n_freq, 6, 6)
    damping: np.ndarray      # Shape: (n_freq, 6, 6)
    excitation_force: Optional[np.ndarray]
    excitation_moment: Optional[np.ndarray]
    displacement: float
    centre_of_gravity: List[float]
    centre_of_buoyancy: List[float]
    waterplane_area: float
    metacentric_height: float

def _numeric(values, name):
    """Require a nonempty array of finite real coefficients or coordinates."""
    array = validate.finite_values(name, values)
    if not array.size:
        raise ValueError(f"{name} requires finite numeric data")
    return array


def _component(file, grid, columns):
    data = pd.read_csv(file)
    if len(data) != len(grid):
        raise ValueError(f"{file.name} needs one row per grid point")
    keys = grid.names
    if any(key in data for key in keys):
        for key in keys:
            if key not in data:
                raise ValueError(f"{file.name} missing {key}")
            _numeric(data[key], key)
        data = data.set_index(list(keys), verify_integrity=True).reindex(grid)
    return _numeric(data[columns], file.name)


class OrcaFlexConverter:
    """Converts OrcaWave results to OrcaFlex format"""
    
    def __init__(self, input_dir: str, output_dir: str):
        self.input_dir = Path(input_dir)
        self.output_dir = Path(output_dir)
        self.output_dir.mkdir(parents=True, exist_ok=True)
        self.vessel_data = None
        self.requested_name = None
        
    def load_orcawave_results(self) -> VesselData:
        """Select a named database or workbook, or a lone anonymous CSV source.

        A request must identify a file by its vessel stem. Without a request
        each selected format must have one unambiguous source.
        """
        logger.info(f"Loading OrcaWave results from: {self.input_dir}")
        databases = list(self.input_dir.glob("*.h5"))
        workbooks = list(self.input_dir.glob("*.xlsx"))
        name = self.requested_name
        if name is not None and (databases or workbooks):
            databases = [p for p in databases if p.stem == name]
            workbooks = [p for p in workbooks if p.stem.removesuffix("_hydrodynamics") == name]
            if not databases and not workbooks:
                raise ValueError("No results for the requested vessel")
        if len(databases) > 1:
            raise ValueError("Ambiguous HDF5 vessel results")
        if databases:
            return self._load_from_hdf5(databases[0])

        csv_dir = self.input_dir / "csv_outputs"
        if csv_dir.exists() and not (name is not None and workbooks):
            return self._load_from_csv(csv_dir)
        if len(workbooks) > 1:
            raise ValueError("Ambiguous workbook results")
        if workbooks:
            return self._load_from_excel(workbooks[0])

        raise FileNotFoundError("No valid OrcaWave results found")
    
    def _load_from_hdf5(self, h5_file: Path) -> VesselData:
        """Read a vessel-named HDF5 file with finite real arrays and scalar properties.

        The optional vessel_name attribute must agree with the filename.
        Mass and waterplane area are nonnegative. Centres and GM are signed.
        """
        
        logger.info(f"Loading from HDF5: {h5_file}")
        
        with h5py.File(h5_file, 'r') as f:
            # Extract data
            frequencies = _numeric(f["frequencies"][:], "frequencies")
            directions = _numeric(f["directions"][:], "directions")
            added_mass = _numeric(f["added_mass"][:], "added_mass")
            damping = _numeric(f["damping"][:], "damping")
            
            # Complex excitation forces
            force_real = _numeric(f["excitation_force_real"][:], "excitation_force_real")
            force_imag = _numeric(f["excitation_force_imag"][:], "excitation_force_imag")
            excitation_force = force_real + 1j * force_imag
            
            moment_real = _numeric(f["excitation_moment_real"][:], "excitation_moment_real")
            moment_imag = _numeric(f["excitation_moment_imag"][:], "excitation_moment_imag")
            excitation_moment = moment_real + 1j * moment_imag
            
            # Vessel properties
            attrs = f.attrs
            name = attrs.get("vessel_name", h5_file.stem)
            if isinstance(name, bytes):
                name = name.decode("utf-8")
            if not isinstance(name, str) or name != h5_file.stem:
                raise ValueError("HDF5 vessel name differs from filename")
            displacement = validate.non_negative("displacement", attrs.get("displacement", 1000.0))
            cog = _numeric(attrs.get("centre_of_gravity", [0, 0, 0]), "centre_of_gravity").tolist()
            cob = _numeric(attrs.get("centre_of_buoyancy", [0, 0, -1]), "centre_of_buoyancy").tolist()
            waterplane = validate.non_negative("waterplane_area", attrs.get("waterplane_area", 100.0))
            gm = validate.finite("metacentric_height", attrs.get("metacentric_height", 1.0))

        return VesselData(
            name=name,
            frequencies=frequencies,
            directions=directions,
            added_mass=added_mass,
            damping=damping,
            excitation_force=excitation_force,
            excitation_moment=excitation_moment,
            displacement=displacement,
            centre_of_gravity=cog,
            centre_of_buoyancy=cob,
            waterplane_area=waterplane,
            metacentric_height=gm
        )
    
    def _load_from_csv(self, csv_dir: Path) -> VesselData:
        """Read finite real grid, coefficient and property columns from an anonymous CSV directory."""
        
        logger.info(f"Loading from CSV directory: {csv_dir}")

        # agent-pack section 5, G0-COMPONENTS; issue 2723: absence is not zero.
        freq_file = csv_dir / "frequencies.csv"
        dir_file = csv_dir / "directions.csv"
        coefficient_names = (
            [f"{family}_{i}{j}.csv" for family in ("added_mass", "damping")
             for i in range(1, 7) for j in range(1, 7)]
            + [f"excitation_force_{i}.csv" for i in range(1, 7)]
        )
        if not (freq_file.is_file() and dir_file.is_file()
                and any((csv_dir / name).is_file() for name in coefficient_names)):
            raise FileNotFoundError(
                f"No CSV results in {csv_dir}; frequencies.csv, directions.csv and "
                "at least one supported coefficient file are required; conversion "
                "refused before export"
            )
        
        # Load frequency and direction data
        frequencies = _numeric(pd.read_csv(freq_file)['frequency'], 'frequency')
        directions = _numeric(pd.read_csv(dir_file)['direction'], 'direction')
        freq_grid = pd.Index(frequencies, name="frequency")
        load_grid = pd.MultiIndex.from_product(
            [frequencies, directions], names=["frequency", "direction"])
        if not load_grid.is_unique:
            raise ValueError("duplicate frequency or direction")
        
        n_freq = len(frequencies)
        n_dir = len(directions)
        
        # Initialize arrays
        added_mass = np.zeros((n_freq, 6, 6))
        damping = np.zeros((n_freq, 6, 6))
        excitation_force = np.zeros((n_freq, n_dir, 6), dtype=complex)
        excitation_moment = np.zeros((n_freq, n_dir, 6), dtype=complex)
        
        for family, matrix in (("added_mass", added_mass), ("damping", damping)):
            for i in range(6):
                for j in range(6):
                    file = csv_dir / f"{family}_{i+1}{j+1}.csv"
                    if file.exists():
                        matrix[:, i, j] = _component(file, freq_grid, "value")

        for i in range(6):
            file = csv_dir / f"excitation_force_{i+1}.csv"
            if file.exists():
                real, imag = _component(file, load_grid, ["real", "imag"]).T
                target = excitation_force if i < 3 else excitation_moment
                target[:, :, i % 3] = (real + 1j * imag).reshape(n_freq, n_dir)

        # Default vessel properties
        displacement = 1000.0
        cog = [0, 0, 5.0]
        cob = [0, 0, -1.0]
        waterplane = 200.0
        gm = 1.5
        
        # Try to load vessel properties
        props_file = csv_dir / "vessel_properties.csv"
        if props_file.exists():
            props = pd.read_csv(props_file, index_col=0)
            _numeric(props["value"], "vessel properties")
            displacement = props.loc['displacement', 'value']
            cog = [props.loc[f'cog_{x}', 'value'] for x in ['x', 'y', 'z']]
            cob = [props.loc[f'cob_{x}', 'value'] for x in ['x', 'y', 'z']]
            waterplane = props.loc['waterplane_area', 'value']
            gm = props.loc['metacentric_height', 'value']
        
        return VesselData(
            name=self.requested_name or "tug_30m_1",
            frequencies=frequencies,
            directions=directions,
            added_mass=added_mass,
            damping=damping,
            excitation_force=excitation_force,
            excitation_moment=excitation_moment,
            displacement=displacement,
            centre_of_gravity=cog,
            centre_of_buoyancy=cob,
            waterplane_area=waterplane,
            metacentric_height=gm
        )
    
    def _load_from_excel(self, excel_file: Path) -> VesselData:
        """Read finite real grid, matrix and vessel properties from a vessel-named radiation workbook."""
        
        logger.info(f"Loading from Excel: {excel_file}")
        
        with pd.ExcelFile(excel_file) as xl:
            frequencies = _numeric(xl.parse("Frequencies")["Frequency"], "frequency")
            directions = _numeric(xl.parse("Directions")["Direction"], "direction")
            props = xl.parse("Vessel_Properties", index_col=0)["Value"]
            _numeric(props, "vessel properties")
            matrices = []
            for sheet, prefix in (("Added_Mass", "A"), ("Damping", "B")):
                data = xl.parse(sheet)
                if "freq_idx" in data:
                    data = data.set_index("freq_idx", verify_integrity=True).sort_index()
                if list(data.index) != list(range(len(frequencies))):
                    raise ValueError(f"{sheet} needs one row per frequency")
                matrix = np.zeros((len(frequencies), 6, 6))
                for i in range(6):
                    for j in range(i, 6):
                        key = f"{prefix}{i+1}{j+1}"
                        if key not in data:
                            raise ValueError(f"{sheet} missing {key}")
                        matrix[:, i, j] = _numeric(data[key], key)
                matrices.append(matrix)

        # This workbook layout contains radiation matrices only.
        return VesselData(
            name=excel_file.stem.removesuffix("_hydrodynamics"), frequencies=frequencies, directions=directions,
            added_mass=matrices[0], damping=matrices[1],
            excitation_force=None, excitation_moment=None,
            displacement=props["Displacement"],
            centre_of_gravity=[props[f"COG {axis}"] for axis in "XYZ"],
            centre_of_buoyancy=[props[f"COB {axis}"] for axis in "XYZ"],
            waterplane_area=props["Waterplane Area"], metacentric_height=props["GM"],
        )

    def convert_to_orcaflex(self, vessel_data: VesselData) -> Dict[str, Any]:
        """Convert vessel data to OrcaFlex YAML format"""
        
        logger.info("Converting to OrcaFlex vessel type format...")
        
        frequencies = _numeric(vessel_data.frequencies, "frequencies")
        directions = _numeric(vessel_data.directions, "directions")
        if frequencies.ndim != 1 or directions.ndim != 1:
            raise ValueError("Expected one-dimensional frequency and direction grids")
        for matrix in (vessel_data.added_mass, vessel_data.damping):
            if _numeric(matrix, "coefficients").shape != (len(frequencies), 6, 6):
                raise ValueError("Coefficient dimensions differ from frequency grid")
        has_loads = vessel_data.excitation_force is not None
        if has_loads:
            for loads in (vessel_data.excitation_force, vessel_data.excitation_moment):
                if (loads is None or loads.ndim != 3 or loads.shape[2] < 3
                        or loads.shape[:2] != (len(frequencies), len(directions))
                        or not np.isfinite(loads).all()):
                    raise ValueError("Invalid excitation grid")

        # Orcina OrcaWave help, Results, RAO conventions. Convert propagation
        # to source heading and phase lead to lag for the declared conventions.
        vessel_type = {
            'VesselType': {
                'Name': vessel_data.name,
                'DraughtsCalculatedFromRAOs': 'Displacement RAOs',
                
                # General data
                'Mass': float(vessel_data.displacement),
                'CentreOfMass': list(map(float, vessel_data.centre_of_gravity)),
                'CentreOfBuoyancy': list(map(float, vessel_data.centre_of_buoyancy)),
                'DisplacedVolume': float(vessel_data.displacement) / 1.025,  # Assuming seawater
                'WaterplaneArea': float(vessel_data.waterplane_area),
                'GMt': float(vessel_data.metacentric_height),
                
                # Frequency dependent data
                'FrequencyDependentData': {
                    'NumberOfFrequencies': len(vessel_data.frequencies),
                    'Frequencies': vessel_data.frequencies.tolist(),
                    'FrequencyUnits': 'rad/s',
                    
                    'NumberOfDirections': len(vessel_data.directions),
                    'Directions': ((directions + 180) % 360).tolist(),
                    'DirectionUnits': 'deg',
                    
                    'AddedMassAndDamping': self._format_matrices(
                        vessel_data.added_mass, 
                        vessel_data.damping
                    ),
                    
                    'LoadRAOs': self._format_load_raos(
                        vessel_data.excitation_force,
                        vessel_data.excitation_moment
                    ) if has_loads else []
                },
                
                # Additional properties
                'IncludeWaveLoad': 'Yes' if has_loads else 'No',
                'IncludeAddedMassAndDamping': 'Yes',
                'IncludeManoeuvringLoad': 'No',
                'IncludeOtherDamping': 'No',
                
                # Conventions
                'ConventionForDirection': 'Coming from',
                'ConventionForPhase': 'Lag',
                
                # Reference axes
                'ReferenceOrigin': [0, 0, 0],
                'XAxis': [1, 0, 0],
                'ZAxis': [0, 0, 1]
            }
        }
        
        return vessel_type
    
    def _format_matrices(self, added_mass: np.ndarray, damping: np.ndarray) -> List[Dict]:
        """Format added mass and damping matrices for OrcaFlex"""
        
        matrices = []
        
        for freq_idx in range(len(added_mass)):
            matrix_data = {
                'FrequencyIndex': freq_idx,
                'AddedMass': {},
                'Damping': {}
            }
            
            # Format as upper triangular (OrcaFlex convention)
            dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']
            
            for i in range(6):
                for j in range(i, 6):  # Upper triangular only
                    key = f'{dof_names[i]}{dof_names[j]}'
                    matrix_data['AddedMass'][key] = float(added_mass[freq_idx, i, j])
                    matrix_data['Damping'][key] = float(damping[freq_idx, i, j])
            
            matrices.append(matrix_data)
        
        return matrices
    
    def _format_load_raos(self, force: np.ndarray, moment: np.ndarray) -> List[Dict]:
        """Format wave load RAOs for OrcaFlex"""
        
        raos = []
        dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']
        
        for freq_idx in range(force.shape[0]):
            for dir_idx in range(force.shape[1]):
                rao_data = {
                    'FrequencyIndex': freq_idx,
                    'DirectionIndex': dir_idx,
                    'LoadRAO': {}
                }
                
                for dof_idx in range(6):
                    dof_name = dof_names[dof_idx]
                    
                    if dof_idx < 3:  # Forces
                        value = force[freq_idx, dir_idx, dof_idx]
                    else:  # Moments
                        value = moment[freq_idx, dir_idx, dof_idx - 3]
                    
                    # Store magnitude and phase
                    rao_data['LoadRAO'][dof_name] = {
                        'Amplitude': float(np.abs(value)),
                        'Phase': -float(np.angle(value, deg=True))
                    }
                
                raos.append(rao_data)
        
        return raos
    
    def save_orcaflex_file(self, vessel_type: Dict[str, Any], filename: str = None):
        """Save OrcaFlex vessel type to YAML file"""
        
        if filename is None:
            filename = f"{vessel_type['VesselType']['Name']}_vessel_type.yml"
            if Path(filename).name != filename:
                raise ValueError("Invalid vessel name")
        
        output_file = self.output_dir / filename
        
        logger.info(f"Saving OrcaFlex vessel type to: {output_file}")
        
        with open(output_file, 'w') as f:
            yaml.dump(vessel_type, f, Dumper=NoAliasDumper, default_flow_style=False, sort_keys=False)
        
        # Also save a compact version for direct import
        compact_file = self.output_dir / f"compact_{filename}"
        self._save_compact_format(vessel_type, compact_file)
        
        logger.info(f"Files saved successfully")
        return output_file
    
    def _save_compact_format(self, vessel_type: Dict, output_file: Path):
        """Save in compact format optimized for OrcaFlex import"""
        
        # Create simplified structure
        compact = {
            'General': {
                'Name': vessel_type['VesselType']['Name'],
                'Mass': vessel_type['VesselType']['Mass'],
                'CentreOfMass': vessel_type['VesselType']['CentreOfMass']
            },
            'HydrodynamicData': {
                'DataSource': 'OrcaWave Diffraction Analysis',
                'Frequencies': vessel_type['VesselType']['FrequencyDependentData']['Frequencies'],
                'Directions': vessel_type['VesselType']['FrequencyDependentData']['Directions']
            }
        }
        
        # Save matrices in separate arrays for easier parsing
        freq_data = vessel_type['VesselType']['FrequencyDependentData']
        n_freq = freq_data['NumberOfFrequencies']
        
        # Flatten matrices
        added_mass_flat = []
        damping_flat = []
        
        for matrix in freq_data['AddedMassAndDamping']:
            am_row = []
            d_row = []
            for key in ['SurgeSurge', 'SurgeSway', 'SurgeHeave', 'SurgeRoll', 'SurgePitch', 'SurgeYaw',
                       'SwaySway', 'SwayHeave', 'SwayRoll', 'SwayPitch', 'SwayYaw',
                       'HeaveHeave', 'HeaveRoll', 'HeavePitch', 'HeaveYaw',
                       'RollRoll', 'RollPitch', 'RollYaw',
                       'PitchPitch', 'PitchYaw',
                       'YawYaw']:
                am_row.append(matrix['AddedMass'].get(key, 0.0))
                d_row.append(matrix['Damping'].get(key, 0.0))
            added_mass_flat.append(am_row)
            damping_flat.append(d_row)
        
        compact['HydrodynamicData']['AddedMass'] = added_mass_flat
        compact['HydrodynamicData']['Damping'] = damping_flat
        
        with open(output_file, 'w') as f:
            yaml.dump(compact, f, Dumper=NoAliasDumper, default_flow_style=False)
    
    def generate_summary_report(self, vessel_data: VesselData) -> str:
        """Generate summary report of conversion"""
        
        report = []
        report.append("=" * 60)
        report.append("ORCAFLEX CONVERSION SUMMARY")
        report.append("=" * 60)
        report.append(f"Vessel Name: {vessel_data.name}")
        report.append(f"Displacement: {vessel_data.displacement:.1f} tonnes")
        report.append(f"Waterplane Area: {vessel_data.waterplane_area:.1f} m²")
        report.append(f"GM: {vessel_data.metacentric_height:.2f} m")
        report.append("")
        report.append("Frequency Range:")
        report.append(f"  Min: {vessel_data.frequencies.min():.3f} rad/s")
        report.append(f"  Max: {vessel_data.frequencies.max():.3f} rad/s")
        report.append(f"  Points: {len(vessel_data.frequencies)}")
        report.append("")
        report.append("Direction Range:")
        report.append(f"  Min: {vessel_data.directions.min():.1f}°")
        report.append(f"  Max: {vessel_data.directions.max():.1f}°")
        report.append(f"  Points: {len(vessel_data.directions)}")
        report.append("")
        report.append("Data Components:")
        report.append(f"  Added Mass: {vessel_data.added_mass.shape}")
        report.append(f"  Damping: {vessel_data.damping.shape}")
        if vessel_data.excitation_force is not None:
            report.append(f"  Excitation Forces: {vessel_data.excitation_force.shape}")
        report.append("=" * 60)
        
        return "\n".join(report)

def main():
    """Convert a named vessel. A supplied identifier must match the source."""
    
    parser = argparse.ArgumentParser(
        description="Convert OrcaWave results to OrcaFlex format"
    )
    parser.add_argument(
        '--input', '-i',
        required=True,
        help='Input directory containing OrcaWave results'
    )
    parser.add_argument(
        '--output', '-o',
        required=True,
        help='Output directory for OrcaFlex files'
    )
    parser.add_argument(
        '--vessel-name',
        default=None,
        help='Vessel name for OrcaFlex type'
    )
    
    args = parser.parse_args()
    
    try:
        # Initialize converter
        converter = OrcaFlexConverter(args.input, args.output)
        
        converter.requested_name = args.vessel_name
        vessel_data = converter.load_orcawave_results()
        name = vessel_data.name
        if (not isinstance(name, str) or not name.strip() or "$" in name
                or Path(name).name != name or name == ".." or "\\" in name):
            raise ValueError("Invalid vessel name")
        if args.vessel_name is not None and name != args.vessel_name:
            raise ValueError("Requested and source vessel names differ")

        # Convert to OrcaFlex format
        vessel_type = converter.convert_to_orcaflex(vessel_data)
        
        report = converter.generate_summary_report(vessel_data)
        print(report)
        # Finish all serialization before publishing any new result.
        with TemporaryDirectory(dir=converter.output_dir) as staging:
            staged = OrcaFlexConverter(args.input, staging)
            staged.save_orcaflex_file(vessel_type)
            (Path(staging) / f"{name}_conversion_report.txt").write_text(report, encoding="utf-8")
            for file in Path(staging).iterdir():
                file.replace(converter.output_dir / file.name)

        logger.info(f"Conversion complete. Files saved to: {converter.output_dir}")
        
    except Exception as e:
        logger.error(f"Conversion failed: {e}")
        return 1
    
    return 0

if __name__ == "__main__":
    sys.exit(main())
