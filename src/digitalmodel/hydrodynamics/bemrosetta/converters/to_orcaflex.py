"""OrcaFlex format converter.

Converts DiffractionResults to OrcaFlex-compatible formats including:
- Vessel type YAML files
- CSV data files for RAOs and coefficients
- QTF CSV files for second-order wave forces
"""

import csv
from pathlib import Path
from typing import Any, Dict, List, Optional, Sequence

import numpy as np
import yaml
from digitalmodel.common import validate
from digitalmodel.common.yaml_dump import NoAliasDumper
from loguru import logger

from digitalmodel.hydrodynamics.diffraction import DiffractionResults, OrcaFlexExporter
from .base import BaseConverter
from ..core.exceptions import ConverterError
from ..models import ConversionResult, QTFData, QTFType
from ..models.conversion_result import ConversionStatus


# OrcaFlex RAOPhaseConvention for each DiffractionResults.phase_convention.
_PHASE_CONVENTIONS = {"iso_lead": "leads", "orcina_lag": "lags"}


class OrcaFlexConverter(BaseConverter):
    """Convert DiffractionResults to OrcaFlex-compatible formats.

    This converter integrates with the existing OrcaFlexExporter from the
    diffraction module to produce vessel type YAML files and coefficient
    CSV files. It also supports QTF (Quadratic Transfer Function) export
    for second-order wave forces.

    Attributes:
        vessel_name: Custom vessel name to use in output files.
        include_qtf: Whether to export QTF data if available.
    """

    @property
    def output_format(self) -> str:
        """Return the output format identifier."""
        return "orcaflex"

    def __init__(
        self,
        output_dir: Optional[Path] = None,
        vessel_name: Optional[str] = None,
        include_qtf: bool = True,
        rao_origin: Optional[Sequence[float]] = None,
    ):
        """Initialize the OrcaFlex converter.

        Args:
            output_dir: Directory for output files.
            vessel_name: Custom vessel name. If not provided, uses the
                vessel name from the DiffractionResults.
            include_qtf: Whether to export QTF data if available.
                Defaults to True.
            rao_origin: Point [x, y, z] in vessel axes (m) that the RAOs refer
                to. ``convert_to_vessel_yaml`` needs it, because
                DiffractionResults does not state it.
        """
        super().__init__(output_dir)
        self.vessel_name = vessel_name
        self.include_qtf = include_qtf
        self.rao_origin = rao_origin
        self._qtf_data: Optional[QTFData] = None

    def set_qtf_data(self, qtf: QTFData) -> None:
        """Set QTF data for export.

        Args:
            qtf: QTFData model containing second-order wave force
                coefficients.
        """
        self._qtf_data = qtf

    def convert(
        self,
        results: DiffractionResults,
        output_path: Optional[Path] = None,
    ) -> Path:
        """Convert DiffractionResults to OrcaFlex format.

        Uses the existing OrcaFlexExporter to generate vessel type YAML
        and coefficient CSV files. Optionally exports QTF data if available.

        Args:
            results: DiffractionResults to convert.
            output_path: Optional override for output directory.

        Returns:
            Path to the output directory containing all generated files.

        Raises:
            ConverterError: If RAOs, added mass or damping are missing, or if
                conversion fails.
        """
        output_dir = Path(output_path) if output_path else self.output_dir
        self.output_dir = output_dir
        self._ensure_output_dir()

        missing = self.validate_input(results)
        if missing:
            raise ConverterError(
                "; ".join(missing),
                source_format="DiffractionResults",
                target_format="OrcaFlex",
            )

        # Determine vessel name
        vessel_name = self.vessel_name or results.vessel_name or "vessel"

        # Use existing OrcaFlexExporter for core export
        try:
            if self._qtf_data and self.include_qtf:
                self.validate_qtf(self._qtf_data)
            self._call_orcaflex_exporter(results, output_dir)

            # Export QTF if available
            if self._qtf_data and self.include_qtf:
                qtf_path = self._export_qtf(output_dir, vessel_name)
                logger.info(f"Exported QTF: {qtf_path}")

            return output_dir

        except ConverterError:
            raise
        except Exception as e:
            raise ConverterError(
                f"OrcaFlex conversion failed: {e}",
                source_format="DiffractionResults",
                target_format="OrcaFlex",
            ) from e

    def _call_orcaflex_exporter(
        self, results: DiffractionResults, output_dir: Path
    ) -> None:
        """Call the OrcaFlexExporter to generate output files.

        Args:
            results: DiffractionResults to export.
            output_dir: Directory for output files.
        """
        exporter = OrcaFlexExporter(results, output_dir)

        # Export vessel type YAML
        vessel_yaml_path = exporter.export_vessel_type()
        logger.info(f"Exported vessel type: {vessel_yaml_path}")

        # Export RAO CSV files
        rao_path = exporter.export_raos_csv()
        logger.info(f"Exported RAO file: {rao_path}")

        # Export added mass/damping CSV
        exporter.export_added_mass_csv()
        exporter.export_damping_csv()

    def convert_to_vessel_yaml(
        self,
        results: DiffractionResults,
        output_file: Path,
    ) -> Path:
        """Export just the vessel type YAML file.

        Creates an OrcaFlex-compatible vessel type YAML file without
        the full coefficient export.

        Args:
            results: DiffractionResults to convert.
            output_file: Path for the output YAML file.

        Returns:
            Path to the created YAML file.
        """
        vessel_name = self.vessel_name or results.vessel_name or "vessel"

        vessel_data = self._build_vessel_yaml(results, vessel_name)

        with open(output_file, "w") as f:
            yaml.dump(vessel_data, f, Dumper=NoAliasDumper, default_flow_style=False, sort_keys=False)

        return output_file

    def _build_vessel_yaml(
        self,
        results: DiffractionResults,
        vessel_name: str,
    ) -> Dict[str, Any]:
        """Build OrcaFlex vessel type YAML structure.

        Creates a dictionary structure compatible with OrcaFlex vessel
        type YAML format.

        Args:
            results: DiffractionResults for vessel configuration.
            vessel_name: Name to use for the vessel.

        Returns:
            Dictionary structure for YAML serialization.

        Raises:
            ConverterError: If the phase convention or the RAO origin is not
                known.
        """
        phase = _PHASE_CONVENTIONS.get(results.phase_convention)
        if phase is None:
            raise ConverterError(
                f"RAO phase convention {results.phase_convention!r} has no "
                f"OrcaFlex equivalent; expected one of {sorted(_PHASE_CONVENTIONS)}"
            )
        try:
            origin = validate.finite_values("RAO origin", self.rao_origin)
        except ValueError as exc:
            raise ConverterError("The RAO origin must be three finite coordinates") from exc
        if origin.shape != (3,):
            raise ConverterError("The RAO origin must be three finite coordinates")
        wave_drift = "None"
        if self.include_qtf and self._qtf_data is not None:
            self.validate_qtf(self._qtf_data)
            # Sum-frequency loads are exported separately, never as drift.
            if self._qtf_data.qtf_type == QTFType.DIFFERENCE_FREQUENCY:
                wave_drift = "Full QTF"

        return {
            "VesselType": {
                "Name": vessel_name,
                "Category": "Vessel",
                "Connection": "Free",
                "PrimaryMotion": "Calculated (6 DOF)",
                "SuperimposedMotion": "None",
                "IncludedEffects": {
                    "AddedMassAndDamping": "Yes",
                    "OtherDamping": "None",
                    "WaveDrift": wave_drift,
                },
                "RAOOrigin": origin.tolist(),
                "RAOPhaseConvention": phase,
            }
        }

    def _export_qtf(self, output_dir: Path, vessel_name: str) -> Path:
        """Export QTF data to OrcaFlex format.

        Creates a CSV file with QTF coefficients in OrcaFlex-compatible
        format with frequency pairs and complex coefficients for each DOF.

        Args:
            output_dir: Directory for the output file.
            vessel_name: Vessel name for the output filename.

        Returns:
            Path to the created QTF CSV file.

        Raises:
            ConverterError: If no QTF data has been set.
        """
        if self._qtf_data is None:
            raise ConverterError("No QTF data set")

        self.validate_qtf(self._qtf_data)

        suffix = "sum_qtf" if self._qtf_data.qtf_type == QTFType.SUM_FREQUENCY else "qtf"
        qtf_file = output_dir / f"{vessel_name}_{suffix}.csv"

        # OrcaFlex QTF format: frequency pairs with complex coefficients
        with open(qtf_file, "w", newline="") as f:
            writer = csv.writer(f)

            # Header
            header = ["Freq1_rad/s", "Freq2_rad/s", "Heading_deg"]
            dof_names = ["Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw"]
            for dof_name in dof_names:
                header.extend([f"{dof_name}_Re", f"{dof_name}_Im"])
            writer.writerow(header)

            # Data - iterate over components grouped by frequency pairs
            self._write_qtf_data(writer)

        return qtf_file

    @staticmethod
    def validate_qtf(qtf: QTFData) -> None:
        """Require one complete sum or difference matrix per DOF and heading.

        Frequencies are distinct nonnegative rad/s and headings distinct finite
        degrees. Each zero-based DOF has a square nonnegative amplitude array
        and finite phase array (rad) on the same grid. All inputs are real.
        """
        if not isinstance(qtf, QTFData) or qtf.qtf_type not in (
            QTFType.DIFFERENCE_FREQUENCY, QTFType.SUM_FREQUENCY
        ):
            raise ConverterError("Expected sum or difference QTF data")
        try:
            freqs = validate.non_negative_values("QTF frequencies", qtf.frequencies)
            headings = validate.finite_values("QTF headings", qtf.headings)
            for axis in (freqs, headings):
                if axis.ndim != 1 or not axis.size or np.unique(axis).size != axis.size:
                    raise ConverterError("QTF axes must be nonempty vectors of distinct values")

            required = {(dof, h) for h in headings for dof in range(6)}
            seen = set()
            for component in qtf.components:
                dof = validate.in_range("QTF DOF", component.dof, 0, 5)
                heading = validate.finite("QTF heading", component.heading)
                key = (dof, heading)
                if key not in required or component.qtf_type != qtf.qtf_type:
                    raise ConverterError("Unexpected QTF DOF, heading or type")
                if key in seen:
                    raise ConverterError("Duplicate QTF component for DOF and heading")
                seen.add(key)

                for axis in (component.frequencies_1, component.frequencies_2):
                    grid = validate.non_negative_values("QTF component frequencies", axis)
                    if not np.array_equal(grid, freqs):
                        raise ConverterError("QTF component grid does not match QTFData.frequencies")
                amplitude = validate.non_negative_values("QTF amplitude", component.amplitude)
                phase = validate.finite_values("QTF phase", component.phase)
                if amplitude.shape != (freqs.size, freqs.size) or phase.shape != amplitude.shape:
                    raise ConverterError("QTF coefficients must cover every frequency pair")

                # Orcina, Vessel types / Wave drift and sum frequency QTFs,
                # “Upper or lower triangle only”. Only difference terms conjugate.
                values = amplitude * np.exp(1j * phase)
                difference = qtf.qtf_type == QTFType.DIFFERENCE_FREQUENCY
                reciprocal = values.conj().T if difference else values.T
                if not np.allclose(values, reciprocal, rtol=1e-8, atol=1e-12):
                    if difference:
                        raise ConverterError("Difference QTF must be conjugate symmetric")
                    raise ConverterError("Sum QTF must be symmetric")
        except (TypeError, ValueError) as exc:
            raise ConverterError(f"Invalid QTF data: {exc}") from exc

        if required != seen:
            missing = sorted((int(dof) + 1, float(h)) for dof, h in required - seen)
            raise ConverterError(f"QTF components missing for (DOF, heading) {missing}")

    def _write_qtf_data(self, writer: csv.writer) -> None:
        """Write QTF data rows to CSV writer.

        Args:
            writer: CSV writer instance.
        """
        qtf = self._qtf_data

        # Get unique frequencies from the components
        freq_1 = qtf.frequencies
        freq_2 = qtf.frequencies
        headings = qtf.headings

        # For each frequency pair and heading, collect DOF data
        for i, f1 in enumerate(freq_1):
            for j, f2 in enumerate(freq_2):
                for heading in headings:
                    row = [f1, f2, heading]

                    # Collect data for each DOF
                    for dof in range(6):
                        component = qtf.get_component(dof, heading)
                        if component is not None:
                            # Get amplitude and phase at this frequency pair
                            amplitude = component.amplitude[i, j]
                            phase = component.phase[i, j]

                            # Convert to real/imaginary
                            real = amplitude * np.cos(phase)
                            imag = amplitude * np.sin(phase)
                            row.extend([real, imag])
                        else:
                            row.extend([0.0, 0.0])

                    writer.writerow(row)


def convert_to_orcaflex(
    results: DiffractionResults,
    output_dir: Path,
    qtf_data: Optional[QTFData] = None,
) -> ConversionResult:
    """Convenience function to convert DiffractionResults to OrcaFlex format.

    Args:
        results: DiffractionResults to convert.
        output_dir: Directory for output files.
        qtf_data: Optional QTF data to include in export.

    Returns:
        ConversionResult with status and output information.
    """
    converter = OrcaFlexConverter(output_dir=output_dir)

    if qtf_data:
        converter.set_qtf_data(qtf_data)

    try:
        output_path = converter.convert(results)
        return ConversionResult(
            status=ConversionStatus.SUCCESS,
            source_format="DiffractionResults",
            target_format="orcaflex",
            primary_output=output_path,
        )
    except Exception as e:
        result = ConversionResult(
            status=ConversionStatus.FAILED,
            source_format="DiffractionResults",
            target_format="orcaflex",
        )
        result.add_error(str(e))
        return result
