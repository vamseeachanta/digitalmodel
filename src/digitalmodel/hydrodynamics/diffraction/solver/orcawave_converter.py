#!/usr/bin/env python3
"""
OrcaWave Results Converter

ABOUTME: Extracts diffraction data from OrcaFlex models and converts to unified schema using OrcFxAPI.

Reads OrcaWave/OrcaFlex diffraction results and converts to unified
diffraction output schema for standardized export and validation.

Version: 3.0.0 (Phase 3)
Status: Core implementation complete, data extraction placeholders
"""

import numpy as np
from pathlib import Path
from typing import Dict, List, Tuple, Optional
from datetime import datetime

# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.common.validate import positive
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

# The proxy resolves on first attribute access, so a host without the binding
# imports this module and gets ModuleNotFoundError at the call site instead.

from digitalmodel.hydrodynamics.diffraction.diffraction_units import tonnes_to_kg
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DiffractionResults, RAOSet, AddedMassSet, DampingSet,
    RAOComponent, HydrodynamicMatrix,
    FrequencyData, HeadingData, DOF, ADDED_MASS_UNITS, DAMPING_UNITS,
)

from .orcawave_data_extraction import (
    OrcaWaveDataExtractor,
    extract_all_rao_data,
    extract_all_added_mass,
    extract_all_damping
)

OrcFxAPI = _orcfxapi_lazy_api()


# Unit labels of the wave-load RAOs read from the LoadRAOs table (D2-13).
LOAD_RAO_TRANSLATION_UNIT = "load RAO: force/m (model units)"
LOAD_RAO_ROTATION_UNIT = "load RAO: moment/m (model units)"


class OrcaWaveConverter:
    """Convert OrcaWave/OrcaFlex diffraction results to unified schema"""

    def __init__(self, model_file: Path, vessel_name: Optional[str] = None):
        """
        Initialize OrcaWave converter

        Args:
            model_file: Path to OrcaFlex model file (.sim or .dat) or diffraction database
            vessel_name: Name of vessel object in model (auto-detect if None)
        """
        self.model_file = Path(model_file)
        self.vessel_name = vessel_name
        self.model = None
        self.vessel = None

        # Verify file exists
        if not self.model_file.exists():
            raise FileNotFoundError(f"Model file not found: {self.model_file}")

    def convert_to_unified_schema(
        self,
        water_depth: float,
        load_model: bool = True
    ) -> DiffractionResults:
        """
        Convert OrcaWave results to unified diffraction schema

        Args:
            water_depth: Water depth in meters
            load_model: If True, load the OrcaFlex model and extract data

        Returns:
            Unified diffraction results
        """

        # Load model if requested
        if load_model:
            self._load_model()
            self._find_vessel()

        # Load RAOs are published per metre of wave amplitude in model force
        # units (OrcaFlex vessel type conventions: load per unit wave
        # amplitude). Refuse a model whose length unit is not the metre.
        self._require_metre_length()

        # Extract data from model
        rao_data = self._extract_rao_data()
        added_mass_data = self._extract_added_mass_data()
        damping_data = self._extract_damping_data()

        # Build unified schemas
        raos = self._build_rao_set(rao_data, water_depth)
        added_mass = self._build_added_mass_set(added_mass_data, water_depth)
        damping = self._build_damping_set(damping_data, water_depth)

        # Create complete results
        results = DiffractionResults(
            vessel_name=self.vessel_name or self.vessel.Name,
            analysis_tool="OrcaWave",
            water_depth=water_depth,
            raos=raos,
            added_mass=added_mass,
            damping=damping,
            created_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            analysis_date=self._get_analysis_date(),
            source_files=[str(self.model_file)],
            notes="Converted from OrcaWave/OrcaFlex diffraction analysis"
        )

        return results

    def _load_model(self):
        """Load OrcaFlex model from file"""
        print(f"Loading OrcaFlex model: {self.model_file}")

        try:
            self.model = OrcFxAPI.Model(str(self.model_file))
            print(f"[OK] Model loaded successfully")
        except Exception as e:
            raise RuntimeError(f"Failed to load OrcaFlex model: {e}")

    def _find_vessel(self):
        """Find vessel object in model"""

        # If vessel name specified, find it
        if self.vessel_name:
            try:
                self.vessel = self.model[self.vessel_name]
                print(f"[OK] Found vessel: {self.vessel_name}")
                return
            except:
                raise ValueError(f"Vessel '{self.vessel_name}' not found in model")

        # Auto-detect: find first vessel object
        vessels = [obj for obj in self.model.objects if obj.type == OrcFxAPI.otVessel]

        if not vessels:
            raise ValueError("No vessel objects found in model")

        if len(vessels) > 1:
            print(f"Warning: Multiple vessels found. Using first: {vessels[0].Name}")

        self.vessel = vessels[0]
        self.vessel_name = self.vessel.Name
        print(f"[OK] Auto-detected vessel: {self.vessel_name}")

    def _extract_rao_data(self) -> Dict:
        """
        Extract RAO data from OrcaFlex vessel using actual OrcFxAPI calls

        Returns:
            Dictionary with RAO data structure:
            {
                'frequencies': ndarray,
                'headings': ndarray,
                'surge': {'magnitude': ndarray, 'phase': ndarray},
                'sway': ...,
                ...
            }
        """
        print(f"Extracting RAO data from vessel: {self.vessel.Name}")

        # Use data extractor utility
        rao_data = extract_all_rao_data(self.vessel, self.model)

        nfreq = len(rao_data['frequencies'])
        nhead = len(rao_data['headings'])

        print(f"[OK] Extracted RAO data: {nfreq} frequencies × {nhead} headings")

        return rao_data

    def _extract_added_mass_data(self) -> Dict:
        """
        Extract added mass matrices from OrcaFlex vessel using actual OrcFxAPI calls

        Returns:
            Dictionary with structure:
            {
                'frequencies': ndarray,
                'matrices': List of 6x6 ndarrays
            }
        """
        print(f"Extracting added mass data from vessel")

        # Use data extractor utility
        added_mass_data = extract_all_added_mass(self.vessel, self.model)

        print(f"[OK] Extracted added mass matrices: {len(added_mass_data['frequencies'])} frequencies")

        return added_mass_data

    def _extract_damping_data(self) -> Dict:
        """
        Extract damping matrices from OrcaFlex vessel using actual OrcFxAPI calls

        Returns:
            Dictionary with damping matrix data
        """
        print(f"Extracting damping data from vessel")

        # Use data extractor utility
        damping_data = extract_all_damping(self.vessel, self.model)

        print(f"[OK] Extracted damping matrices: {len(damping_data['frequencies'])} frequencies")

        return damping_data

    def _build_rao_set(self, rao_data: Dict, water_depth: float) -> RAOSet:
        """Build RAOSet from extracted data"""

        frequencies = FrequencyData(
            values=rao_data['frequencies'],
            periods=2.0 * np.pi / rao_data['frequencies'],
            count=len(rao_data['frequencies']),
            min_freq=0.0,
            max_freq=0.0
        )

        headings = HeadingData(
            values=rao_data['headings'],
            count=len(rao_data['headings']),
            min_heading=0.0,
            max_heading=0.0
        )

        # Create RAO components for each DOF. The extractor reads the vessel
        # type LoadRAOs table, so the components are wave-load RAOs
        # (force or moment per unit wave amplitude), not displacement RAOs;
        # they are labelled as such rather than m/m and deg/m (D2-13).
        dof_components = {}

        for dof in DOF:
            dof_name = dof.name.lower()
            if dof_name in rao_data:
                component = RAOComponent(
                    dof=dof,
                    magnitude=rao_data[dof_name]['magnitude'],
                    phase=rao_data[dof_name]['phase'],
                    frequencies=frequencies,
                    headings=headings,
                    unit=(LOAD_RAO_TRANSLATION_UNIT
                          if dof in (DOF.SURGE, DOF.SWAY, DOF.HEAVE)
                          else LOAD_RAO_ROTATION_UNIT),
                )
                dof_components[dof_name] = component

        rao_set = RAOSet(
            vessel_name=self.vessel_name,
            analysis_tool="OrcaWave",
            water_depth=water_depth,
            surge=dof_components.get('surge'),
            sway=dof_components.get('sway'),
            heave=dof_components.get('heave'),
            roll=dof_components.get('roll'),
            pitch=dof_components.get('pitch'),
            yaw=dof_components.get('yaw'),
            created_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            source_file=str(self.model_file),
            notes=("Wave-load RAOs from the OrcaFlex vessel type LoadRAOs "
                   "table (model force units per metre of wave amplitude); "
                   "not displacement RAOs."),
        )

        return rao_set

    def _require_metre_length(self) -> None:
        """Raise unless OrcFxAPI's SI-to-model length factor is exactly 1.

        Accepted domain: a finite positive real scalar factor
        (digitalmodel.common.validate.positive), equal to 1.0. Any other
        length unit (e.g. feet, factor 1/0.3048) raises ValueError.
        """
        length = positive("model length conversion factor (LL)",
                          self.vessel.UnitsConversionFactor("LL"))
        if length != 1.0:
            raise ValueError(
                "OrcaWave load RAO conversion requires metre length units; "
                f"model length factor LL = {length:g} per metre")

    def _matrix_scale(self, *, damping: bool) -> np.ndarray:
        """Invert OrcFxAPI factors to te or kN s/m, then convert to kg or N s/m."""
        factor = self.vessel.UnitsConversionFactor
        length = float(factor("LL"))
        # Translation/translation has dimensions M or F T/L. Each rotation
        # contributes a further length in both the mass and damping matrices.
        base = (length / (float(factor("FF")) * float(factor("TT")))
                if damping else 1 / float(factor("MM")))
        axes = np.array([1.0] * 3 + [1.0 / length] * 3)
        return tonnes_to_kg(base) * np.outer(axes, axes)

    def _build_added_mass_set(self, am_data: Dict, water_depth: float) -> AddedMassSet:
        """Build AddedMassSet from extracted data"""

        frequencies = FrequencyData(
            values=am_data['frequencies'],
            periods=2.0 * np.pi / am_data['frequencies'],
            count=len(am_data['frequencies']),
            min_freq=0.0,
            max_freq=0.0
        )

        matrices = []
        scale = self._matrix_scale(damping=False)
        for freq, matrix_data in zip(am_data['frequencies'], am_data['matrices']):
            matrix = HydrodynamicMatrix(
                matrix=matrix_data * scale,
                frequency=freq,
                matrix_type="added_mass",
                units=self._get_added_mass_units(),
                source="solver",
            )
            matrices.append(matrix)

        am_set = AddedMassSet(
            vessel_name=self.vessel_name,
            analysis_tool="OrcaWave",
            water_depth=water_depth,
            matrices=matrices,
            frequencies=frequencies,
            created_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            source_file=str(self.model_file)
        )

        return am_set

    def _build_damping_set(self, damp_data: Dict, water_depth: float) -> DampingSet:
        """Build DampingSet from extracted data"""

        frequencies = FrequencyData(
            values=damp_data['frequencies'],
            periods=2.0 * np.pi / damp_data['frequencies'],
            count=len(damp_data['frequencies']),
            min_freq=0.0,
            max_freq=0.0
        )

        matrices = []
        scale = self._matrix_scale(damping=True)
        for freq, matrix_data in zip(damp_data['frequencies'], damp_data['matrices']):
            matrix = HydrodynamicMatrix(
                matrix=matrix_data * scale,
                frequency=freq,
                matrix_type="damping",
                units=self._get_damping_units(),
                source="solver",
            )
            matrices.append(matrix)

        damp_set = DampingSet(
            vessel_name=self.vessel_name,
            analysis_tool="OrcaWave",
            water_depth=water_depth,
            matrices=matrices,
            frequencies=frequencies,
            created_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            source_file=str(self.model_file)
        )

        return damp_set

    def _get_analysis_date(self) -> Optional[str]:
        """Extract analysis date from model if available"""
        # Could extract from model metadata
        return None

    @staticmethod
    def _get_added_mass_units() -> Dict[str, str]:
        """Get added mass unit dictionary"""
        return dict(ADDED_MASS_UNITS)

    @staticmethod
    def _get_damping_units() -> Dict[str, str]:
        """Get damping unit dictionary"""
        return dict(DAMPING_UNITS)


def convert_orcawave_results(
    model_file: str,
    water_depth: float,
    output_folder: str,
    vessel_name: Optional[str] = None
) -> Path:
    """
    Convert OrcaWave results and export to OrcaFlex format

    Args:
        model_file: Path to OrcaFlex model file (.sim or .dat)
        water_depth: Water depth in meters
        output_folder: Output directory for OrcaFlex files
        vessel_name: Vessel object name in model (auto-detect if None)

    Returns:
        Path to output directory
    """
    from digitalmodel.hydrodynamics.diffraction.orcaflex_exporter import OrcaFlexExporter

    # Convert to unified schema
    converter = OrcaWaveConverter(Path(model_file), vessel_name)
    results = converter.convert_to_unified_schema(water_depth)

    # Export to OrcaFlex format
    exporter = OrcaFlexExporter(results, Path(output_folder))
    outputs = exporter.export_all()

    print(f"\nConversion complete!")
    print(f"Output files in: {output_folder}")
    for output_type, output_path in outputs.items():
        print(f"  - {output_type}: {output_path.name}")

    return Path(output_folder)
