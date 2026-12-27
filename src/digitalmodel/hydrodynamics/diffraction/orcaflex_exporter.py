#!/usr/bin/env python3
"""
OrcaFlex Export Module

Converts unified diffraction output schemas to OrcaFlex-compatible formats:
- Vessel type YAML files
- CSV data files for RAOs and coefficients
- Excel workbooks with formatted tables
"""

import logging

import yaml
import pandas as pd
import numpy as np
from pathlib import Path
from typing import Dict

from digitalmodel.common.yaml_dump import NoAliasDumper, NoAliasSafeDumper
from digitalmodel.hydrodynamics.diffraction.diffraction_units import (
    kg_to_tonnes,
    rad_per_s_to_period_s,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    ADDED_MASS_UNITS,
    DAMPING_UNITS,
    DOF,
    DiffractionResults,
    HydrodynamicMatrix,
    RAOSet,
    validate_rao_completeness,
    require_water_depth,
)


logger = logging.getLogger(__name__)

_RAO_TABLE = "RAOPeriodOrFrequency, " + ", ".join(
    f"RAO{dof.name.title()}{part}" for dof in DOF for part in ("Amp", "Phase")
)
_MASS_TABLE = (
    "AddedMassMatrixX, AddedMassMatrixY, AddedMassMatrixZ, "
    "AddedMassMatrixRx, AddedMassMatrixRy, AddedMassMatrixRz"
)
_DAMPING_TABLE = "DampingX, DampingY, DampingZ, DampingRx, DampingRy, DampingRz"


def _rao_columns(raos: RAOSet) -> list[np.ndarray]:
    """Interleave the six amplitude and phase pairs on one rad/s by degree grid."""
    errors = validate_rao_completeness(raos)
    if errors:
        raise ValueError(", ".join(errors))
    frequencies = raos.surge.frequencies.values
    headings = raos.surge.headings.values
    columns = []
    for dof in DOF:
        component = raos.get_component(dof)
        if (
            component.dof != dof
            or component.unit != ("m/m" if dof.value <= 3 else "deg/m")
            or component.frequencies.unit != "rad/s"
            or component.headings.unit != "deg"
            or not np.array_equal(component.frequencies.values, frequencies)
            or not np.array_equal(component.headings.values, headings)
        ):
            raise ValueError(f"Inconsistent {dof.name} RAO units or grid")
        columns.extend((component.magnitude, component.phase))

    if len(np.unique(headings)) != len(headings):
        raise ValueError("Duplicate RAO heading")
    return columns


def _native_rao_tables(raos: RAOSet) -> list[dict]:
    columns = _rao_columns(raos)
    frequencies = raos.surge.frequencies.values
    headings = raos.surge.headings.values
    responses = np.stack(columns, axis=-1)
    return [
        {
            "RAODirection": float(heading),
            _RAO_TABLE: np.column_stack((frequencies, responses[:, j, :])).tolist(),
        }
        for j, heading in enumerate(headings)
    ]


def _native_matrix(matrix: HydrodynamicMatrix, frequency: float, units: dict) -> list:
    if matrix.source != "solver" or matrix.units != units:
        raise ValueError("Native export requires solver matrices in canonical units")
    if matrix.frequency != frequency or not np.isfinite(matrix.matrix).all():
        raise ValueError("Invalid radiation matrix or frequency")
    # Zero-speed OrcaFlex requires exact symmetry. Use both reciprocal
    # entries, then convert SI (kg, N) to OrcaFlex SI (te, kN).
    symmetric = (matrix.matrix + matrix.matrix.T) / 2
    return kg_to_tonnes(symmetric).tolist()


def _native_radiation_tables(results: DiffractionResults) -> list[dict]:
    """Pair only solver matrices on the same grid. Retain both triangles in SI upstream."""
    frequencies = results.added_mass.frequencies.values
    if (
        results.unit_system != "SI"
        or not np.array_equal(frequencies, results.damping.frequencies.values)
        or not np.array_equal(frequencies, results.raos.surge.frequencies.values)
    ):
        raise ValueError("Expected SI radiation matrices on matching frequency grids")
    tables = [
        {
            "AMDPeriodOrFrequency": float(f),
            _MASS_TABLE: _native_matrix(mass, f, ADDED_MASS_UNITS),
            _DAMPING_TABLE: _native_matrix(damping, f, DAMPING_UNITS),
        }
        for f, mass, damping in zip(
            frequencies, results.added_mass.matrices, results.damping.matrices, strict=True
        )
    ]
    limit = results.added_mass.infinite_frequency
    if limit is not None:
        tables.append({
            "AMDPeriodOrFrequency": "Infinity",
            _MASS_TABLE: _native_matrix(limit, np.inf, ADDED_MASS_UNITS),
        })
    return tables


_NOT_AVAILABLE = "NOT_AVAILABLE"


class OrcaFlexExporter:
    """Export diffraction results to OrcaFlex formats"""

    def __init__(self, results: DiffractionResults, output_dir: Path):
        """
        Initialize exporter

        Args:
            results: Unified diffraction results
            output_dir: Directory for output files
        """
        self.results = results
        self.output_dir = Path(output_dir)
        self.output_dir.mkdir(parents=True, exist_ok=True)

        self.vessel_name = results.vessel_name.replace(" ", "_")
        #: Why export_all left out the native vessel type; None when it was written.
        self.native_export_skipped: str | None = None

    def export_all(self) -> Dict[str, Path]:
        """
        Export all results to OrcaFlex formats

        The native vessel type needs one aligned OrcaWave body with solver
        matrices. For a workbook outside that envelope the native file is left
        out, the reason goes in the summary report and a warning, and the other
        outputs are still written.

        Returns:
            Dictionary mapping output type to file path
        """
        outputs = {}

        self.native_export_skipped = None
        if self.results.orcawave_source is not None:
            try:
                outputs['native_vessel_type'] = self.export_native_vessel_type()
            except ValueError as error:
                self.native_export_skipped = str(error)
                logger.warning("Native vessel type not written: %s", error)

        # Export vessel type YAML
        outputs['vessel_type'] = self.export_vessel_type()

        # Export RAO CSV files
        outputs['rao_csv'] = self.export_raos_csv()

        # Export added mass CSV
        outputs['added_mass_csv'] = self.export_added_mass_csv()

        # Export damping CSV
        outputs['damping_csv'] = self.export_damping_csv()

        # Export Excel workbook
        outputs['excel'] = self.export_excel_workbook()

        # Export summary report
        outputs['summary'] = self.export_summary_report()

        return outputs

    def export_native_vessel_type(self) -> Path:
        """Write the native hydrodynamic section for one aligned OrcaWave body.

        The vessel origin is the body origin. OrcaWave table phases refer to
        the global origin, expressed here relative to that vessel origin.
        """
        source = self.results.orcawave_source
        if (
            source is None
            or not source.body_name
            or source.mesh_orientation_deg != [0, 0, 0]
            or source.body_position_m is None
            or len(source.body_position_m) != 3
            or not np.isfinite(source.body_position_m).all()
        ):
            raise ValueError("Native export requires one aligned OrcaWave body frame")
        if self.results.phase_convention != "iso_lead" or source.phase_convention != "iso_lead":
            raise ValueError("Native OrcaWave table phases must be leads")
        radiation = _native_radiation_tables(self.results)
        families = (self.results.raos, self.results.added_mass, self.results.damping)
        if any(family.source_file != source.file_name for family in families):
            raise ValueError("Conflicting source files for native vessel data")
        draught = {
            "Name": "Draught1",
            "DisplacementRAOs": {
                "RAOOrigin": [0, 0, 0],
                "PhaseOrigin": [-x for x in source.body_position_m],
                "RAOs": _native_rao_tables(self.results.raos),
            },
            "AMDMethod": "Frequency dependent",
            "ReferenceOrigin": [0, 0, 0],
            "FrequencyDependentAddedMassAndDamping": radiation,
        }
        vessel = {
            "Name": self.vessel_name,
            "RAOResponseUnits": "degrees",
            "RAOWaveUnit": "amplitude",
            "WavesReferredToBy": "frequency (rad/s)",
            "RAOPhaseConvention": "leads",
            "RAOPhaseUnitsConvention": "degrees",
            "RAOPhaseRelativeToConvention": "crest",
            "SurgePositive": "forward",
            "SwayPositive": "port",
            "HeavePositive": "up",
            "RollPositiveStarboard": "down",
            "PitchPositiveBow": "down",
            "YawPositiveBow": "port",
            "Symmetry": "None",
            "Draughts": [draught],
        }
        comments = (
            f"OrcaWave {source.file_name} (SHA-256 {source.sha256}), body {source.body_name}. "
            f"Displacement RAOs from {source.rotation_unit} rotations. "
            "The Added mass and Damping tables use the symmetric mean of reciprocal "
            "entries from the solver sheets."
        )
        data = {"General": {"UnitsSystem": "SI", "Comments": comments}, "VesselTypes": [vessel]}
        path = self.output_dir / f"{self.vessel_name}_native.yml"
        path.write_text(
            yaml.dump(data, Dumper=NoAliasSafeDumper, sort_keys=False), encoding="utf-8"
        )
        return path

    def export_vessel_type(self) -> Path:
        """
        Export OrcaFlex vessel type YAML file

        Returns:
            Path to created vessel type file
        """
        output_file = self.output_dir / f"{self.vessel_name}_vessel_type.yml"
        depth = require_water_depth(self.results.water_depth)

        vessel_type = {
            'VesselType': {
                'Name': self.vessel_name,
                'WaterDepth': depth if np.isfinite(depth) else 'infinite',
                'DiffractionSource': self.results.analysis_tool,
                'CreatedDate': self.results.created_date,

                # RAO data references
                'RAODataFile': f"{self.vessel_name}_RAOs.csv",

                # Added mass and damping data
                'AddedMassDataFile': f"{self.vessel_name}_AddedMass.csv",
                'DampingDataFile': f"{self.vessel_name}_Damping.csv",
                'AddedMassDataStatus': self._set_status(self.results.added_mass),
                'DampingDataStatus': self._set_status(self.results.damping),

                # Metadata
                'Notes': self.results.notes or f"Generated from {self.results.analysis_tool} analysis"
            }
        }

        with open(output_file, 'w') as f:
            yaml.dump(vessel_type, f, Dumper=NoAliasDumper, default_flow_style=False, sort_keys=False)

        print(f"Vessel type exported: {output_file}")
        return output_file

    def export_raos_csv(self) -> Path:
        """
        Export RAOs to CSV format compatible with OrcaFlex

        CSV format:
        - Rows: Frequencies
        - Columns: Headings for each DOF (magnitude and phase)

        Returns:
            Path to created CSV file
        """
        _rao_columns(self.results.raos)
        output_file = self.output_dir / f"{self.vessel_name}_RAOs.csv"

        raos = self.results.raos
        freqs = raos.surge.frequencies.values
        periods = raos.surge.frequencies.periods
        headings = raos.surge.headings.values

        # Build multi-level column headers
        columns = ['Frequency (rad/s)', 'Period (s)']

        dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']

        for heading in headings:
            for dof in dof_names:
                columns.append(f"{dof}_Mag_H{float(heading)}")
                columns.append(f"{dof}_Phase_H{float(heading)}")

        # Initialize data array
        nfreq = len(freqs)
        nhead = len(headings)
        ncols = 2 + 6 * 2 * nhead  # freq + period + 6 DOFs * 2 (mag+phase) * nheadings

        data = np.zeros((nfreq, ncols))
        data[:, 0] = freqs
        data[:, 1] = periods

        # Fill in RAO data
        col_idx = 2
        for h_idx, heading in enumerate(headings):
            for dof_idx, dof_name in enumerate(dof_names):
                dof_enum = DOF[dof_name.upper()]
                component = raos.get_component(dof_enum)

                # Magnitude
                data[:, col_idx] = component.magnitude[:, h_idx]
                col_idx += 1

                # Phase
                data[:, col_idx] = component.phase[:, h_idx]
                col_idx += 1

        # Create DataFrame and export
        df = pd.DataFrame(data, columns=columns)
        df.to_csv(output_file, index=False, float_format='%.6f')

        print(f"RAO CSV exported: {output_file}")
        return output_file

    def export_added_mass_csv(self) -> Path:
        """
        Export added mass matrices to CSV

        Format: One matrix per frequency with labeled rows/columns

        Returns:
            Path to created CSV file
        """
        output_file = self.output_dir / f"{self.vessel_name}_AddedMass.csv"

        am_set = self.results.added_mass

        # Create long-form CSV with frequency, DOF_i, DOF_j, value
        rows = []

        dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']

        for matrix in am_set.matrices:
            freq = matrix.frequency
            available = self._matrix_available(matrix)
            for i, dof_i in enumerate(dof_names):
                for j, dof_j in enumerate(dof_names):
                    rows.append({
                        'Frequency (rad/s)': freq,
                        'Period (s)': rad_per_s_to_period_s(freq),
                        'DOF_i': dof_i,
                        'DOF_j': dof_j,
                        'AddedMass': matrix.matrix[i, j] if available else np.nan,
                        'Unit': (self._added_mass_unit(i, j) if available
                                 else _NOT_AVAILABLE),
                        'Source': matrix.source,
                    })

        df = pd.DataFrame(rows)
        df.to_csv(output_file, index=False, float_format='%.6e')

        print(f"Added mass CSV exported: {output_file}")
        return output_file

    def export_damping_csv(self) -> Path:
        """
        Export damping matrices to CSV

        Returns:
            Path to created CSV file
        """
        output_file = self.output_dir / f"{self.vessel_name}_Damping.csv"

        damp_set = self.results.damping

        # Create long-form CSV
        rows = []

        dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']

        for matrix in damp_set.matrices:
            freq = matrix.frequency
            available = self._matrix_available(matrix)
            for i, dof_i in enumerate(dof_names):
                for j, dof_j in enumerate(dof_names):
                    rows.append({
                        'Frequency (rad/s)': freq,
                        'Period (s)': rad_per_s_to_period_s(freq),
                        'DOF_i': dof_i,
                        'DOF_j': dof_j,
                        'Damping': matrix.matrix[i, j] if available else np.nan,
                        'Unit': (self._damping_unit(i, j) if available
                                 else _NOT_AVAILABLE),
                        'Source': matrix.source,
                    })

        df = pd.DataFrame(rows)
        df.to_csv(output_file, index=False, float_format='%.6e')

        print(f"Damping CSV exported: {output_file}")
        return output_file

    def export_excel_workbook(self) -> Path:
        """
        Export comprehensive Excel workbook with all results

        Sheets:
        - Summary: Overview and metadata
        - RAOs: All RAO data
        - AddedMass: Added mass matrices
        - Damping: Damping matrices
        - Frequencies: Frequency discretization

        Returns:
            Path to created Excel file
        """
        _rao_columns(self.results.raos)
        output_file = self.output_dir / f"{self.vessel_name}_Results.xlsx"

        with pd.ExcelWriter(output_file, engine='openpyxl') as writer:
            # Summary sheet
            self._write_summary_sheet(writer)

            # RAO data sheet
            self._write_rao_sheet(writer)

            # Added mass sheet
            self._write_added_mass_sheet(writer)

            # Damping sheet
            self._write_damping_sheet(writer)

            # Frequency/heading info sheet
            self._write_discretization_sheet(writer)

        print(f"Excel workbook exported: {output_file}")
        return output_file

    def export_summary(self) -> Path:
        """Alias for export_summary_report kept for CLI/batch compatibility."""
        return self.export_summary_report()

    def export_summary_report(self) -> Path:
        """
        Export text summary report

        Returns:
            Path to created report file
        """
        output_file = self.output_dir / f"{self.vessel_name}_summary.txt"

        lines = []
        lines.append("=" * 80)
        lines.append("Diffraction Analysis Results Summary")
        lines.append("=" * 80)
        lines.append(f"Vessel: {self.results.vessel_name}")
        lines.append(f"Analysis Tool: {self.results.analysis_tool}")
        lines.append(f"Water Depth: {self.results.water_depth} m")
        lines.append(f"Created: {self.results.created_date}")
        lines.append("=" * 80)
        lines.append("")

        # Frequency coverage
        freqs = self.results.raos.surge.frequencies
        lines.append("Frequency Coverage:")
        lines.append(f"  Count: {freqs.count}")
        lines.append(f"  Range: {freqs.min_freq:.4f} - {freqs.max_freq:.4f} rad/s")
        lines.append(f"  Periods: {2*np.pi/freqs.max_freq:.2f} - {2*np.pi/freqs.min_freq:.2f} s")
        lines.append("")

        # Heading coverage
        heads = self.results.raos.surge.headings
        lines.append("Heading Coverage:")
        lines.append(f"  Count: {heads.count}")
        lines.append(f"  Range: {heads.min_heading:.1f} - {heads.max_heading:.1f} deg")
        lines.append("")

        # Output files
        lines.append("Generated Files:")
        if self.native_export_skipped is not None:
            lines.append(f"  - native vessel type not written: {self.native_export_skipped}")
        elif self.results.orcawave_source is not None:
            lines.append(f"  - {self.vessel_name}_native.yml")
        lines.append(f"  - {self.vessel_name}_vessel_type.yml")
        lines.append(f"  - {self.vessel_name}_RAOs.csv")
        lines.append(f"  - {self.vessel_name}_AddedMass.csv")
        lines.append(f"  - {self.vessel_name}_Damping.csv")
        lines.append(f"  - {self.vessel_name}_Results.xlsx")
        lines.append("")

        lines.append("=" * 80)
        lines.append("Ready for OrcaFlex import")
        lines.append("=" * 80)

        with open(output_file, 'w') as f:
            f.write('\n'.join(lines))

        print(f"Summary report exported: {output_file}")
        return output_file

    # Helper methods

    def _write_summary_sheet(self, writer):
        """Write summary sheet to Excel workbook"""
        summary_data = {
            'Property': [
                'Vessel Name',
                'Analysis Tool',
                'Water Depth (m)',
                'Number of Frequencies',
                'Frequency Range (rad/s)',
                'Number of Headings',
                'Heading Range (deg)',
                'Created Date',
                'Analysis Date',
                'Source Files'
            ],
            'Value': [
                self.results.vessel_name,
                self.results.analysis_tool,
                self.results.water_depth,
                self.results.raos.surge.frequencies.count,
                f"{self.results.raos.surge.frequencies.min_freq:.4f} - {self.results.raos.surge.frequencies.max_freq:.4f}",
                self.results.raos.surge.headings.count,
                f"{self.results.raos.surge.headings.min_heading:.1f} - {self.results.raos.surge.headings.max_heading:.1f}",
                self.results.created_date,
                self.results.analysis_date or 'N/A',
                ', '.join(self.results.source_files) if self.results.source_files else 'N/A'
            ]
        }

        df = pd.DataFrame(summary_data)
        df.to_excel(writer, sheet_name='Summary', index=False)

    def _write_rao_sheet(self, writer):
        """Write RAO data to Excel sheet"""
        # Reuse CSV export logic but write to Excel
        raos = self.results.raos
        freqs = raos.surge.frequencies.values
        periods = raos.surge.frequencies.periods
        headings = raos.surge.headings.values

        data_dict = {
            'Frequency (rad/s)': freqs,
            'Period (s)': periods
        }

        dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']

        for dof_name in dof_names:
            dof_enum = DOF[dof_name.upper()]
            component = raos.get_component(dof_enum)

            for h_idx, heading in enumerate(headings):
                data_dict[f"{dof_name}_Mag_H{float(heading)}"] = component.magnitude[:, h_idx]
                data_dict[f"{dof_name}_Phase_H{float(heading)}"] = component.phase[:, h_idx]

        df = pd.DataFrame(data_dict)
        df.to_excel(writer, sheet_name='RAOs', index=False)

    def _write_added_mass_sheet(self, writer):
        """Write added mass matrices to Excel sheet"""
        am_set = self.results.added_mass
        dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']

        # Create pivot table format: Frequency x (DOF_i x DOF_j)
        data = []

        for matrix in am_set.matrices:
            row = {'Frequency (rad/s)': matrix.frequency, 'Period (s)': 2*np.pi/matrix.frequency,
                   'Source': matrix.source}
            available = self._matrix_available(matrix)
            for i, dof_i in enumerate(dof_names):
                for j, dof_j in enumerate(dof_names):
                    row[f"{dof_i}_{dof_j}"] = matrix.matrix[i, j] if available else np.nan
            data.append(row)

        df = pd.DataFrame(data)
        df.to_excel(writer, sheet_name='AddedMass', index=False)

    def _write_damping_sheet(self, writer):
        """Write damping matrices to Excel sheet"""
        damp_set = self.results.damping
        dof_names = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']

        data = []

        for matrix in damp_set.matrices:
            row = {'Frequency (rad/s)': matrix.frequency, 'Period (s)': 2*np.pi/matrix.frequency,
                   'Source': matrix.source}
            available = self._matrix_available(matrix)
            for i, dof_i in enumerate(dof_names):
                for j, dof_j in enumerate(dof_names):
                    row[f"{dof_i}_{dof_j}"] = matrix.matrix[i, j] if available else np.nan
            data.append(row)

        df = pd.DataFrame(data)
        df.to_excel(writer, sheet_name='Damping', index=False)

    def _write_discretization_sheet(self, writer):
        """Write frequency and heading discretization to Excel"""
        freqs = self.results.raos.surge.frequencies
        heads = self.results.raos.surge.headings

        data = {
            'Frequency (rad/s)': freqs.values,
            'Period (s)': freqs.periods
        }

        df_freq = pd.DataFrame(data)

        df_head = pd.DataFrame({
            'Heading (deg)': heads.values
        })

        # Write to same sheet
        df_freq.to_excel(writer, sheet_name='Discretization', index=False, startrow=0)
        df_head.to_excel(writer, sheet_name='Discretization', index=False, startrow=len(df_freq)+3)

    @staticmethod
    def _matrix_available(matrix: HydrodynamicMatrix) -> bool:
        """Placeholder matrices are written as NOT_AVAILABLE, not zeros (D2-10)."""
        return matrix.source != "placeholder"

    def _set_status(self, matrix_set) -> str:
        sources = sorted({str(m.source) for m in matrix_set.matrices})
        if not sources or "placeholder" in sources:
            return f"{_NOT_AVAILABLE} (source: {sources})"
        return f"source: {sources}"

    def _mass_force_prefix(self) -> tuple[str, str]:
        """Mass and force unit names of the bundle's declared unit system."""
        unit_system = self.results.unit_system
        if unit_system == "SI":
            return "kg", "N"
        if unit_system == "orcaflex":
            return "te", "kN"
        raise ValueError(
            f"Unsupported unit_system {unit_system!r}; matrix unit labels are "
            "defined for 'SI' (kg, N) and 'orcaflex' (te, kN)"
        )

    def _added_mass_unit(self, i: int, j: int) -> str:
        mass, _ = self._mass_force_prefix()
        return self._get_added_mass_unit(i, j).replace("kg", mass)

    def _damping_unit(self, i: int, j: int) -> str:
        _, force = self._mass_force_prefix()
        return self._get_damping_unit(i, j).replace("N.", f"{force}.", 1)

    @staticmethod
    def _get_added_mass_unit(i: int, j: int) -> str:
        """Get appropriate unit for added mass coupling"""
        # i, j are 0-indexed DOF indices
        # 0-2: translation, 3-5: rotation

        if i < 3 and j < 3:
            return "kg"
        elif (i < 3 and j >= 3) or (i >= 3 and j < 3):
            return "kg.m"
        else:  # both rotational
            return "kg.m^2"

    @staticmethod
    def _get_damping_unit(i: int, j: int) -> str:
        """Get appropriate unit for damping coupling"""
        if i < 3 and j < 3:
            return "N.s/m"
        elif (i < 3 and j >= 3) or (i >= 3 and j < 3):
            return "N.s/rad"
        else:  # both rotational
            return "N.m.s/rad"
