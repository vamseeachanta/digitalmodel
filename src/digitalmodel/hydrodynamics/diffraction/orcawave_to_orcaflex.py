"""
ABOUTME: Automated OrcaWave → OrcaFlex handoff pipeline.

Single-command pipeline that takes an OrcaWave .xlsx results file and
produces an OrcaFlex-compatible vessel type YAML + CSV data files.

Flow:
  .xlsx → RAOData extraction → DiffractionResults → OrcaFlex export

Reads xlsx sidecars without OrcFxAPI.

Usage:
    # As library
    from digitalmodel.hydrodynamics.diffraction.orcawave_to_orcaflex import (
        convert_orcawave_xlsx_to_orcaflex,
    )
    outputs = convert_orcawave_xlsx_to_orcaflex(
        xlsx_path="fixtures/test01_unit_box.xlsx",
        output_dir="output/orcaflex",
        water_depth=100.0,
    )

    # As CLI
    uv run python -m digitalmodel.hydrodynamics.diffraction.orcawave_to_orcaflex \\
        fixtures/test01_unit_box.xlsx -o output/orcaflex --water-depth 100

Traceability: #1768, #1592
"""
from __future__ import annotations

import argparse
import sys
from datetime import datetime
from pathlib import Path
from typing import Literal

import numpy as np

from digitalmodel.hydrodynamics.diffraction.diffraction_units import (
    radians_to_degrees,
    tonnes_to_kg,
)
from digitalmodel.hydrodynamics.diffraction.orcaflex_exporter import (
    OrcaFlexExporter,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    ADDED_MASS_UNITS,
    AddedMassSet,
    DAMPING_UNITS,
    DampingSet,
    DiffractionResults,
    DOF,
    FrequencyData,
    HeadingData,
    HydrodynamicMatrix,
    RAOComponent,
    RAOSet,
    require_water_depth,
)
from digitalmodel.hydrodynamics.hull_library.rao_extractor import (
    HydroCoefficients,
    xlsx_to_hydro_coefficients,
    xlsx_to_rao_data,
)
from digitalmodel.hydrodynamics.models import RAOData
from digitalmodel.hydrodynamics.orcawave_source import orcawave_source_of


# ---------------------------------------------------------------------------
# Bridge: RAOData + HydroCoefficients → DiffractionResults
# ---------------------------------------------------------------------------


def rao_data_to_diffraction_results(
    rao: RAOData,
    coeffs: HydroCoefficients | None = None,
    water_depth: float | str | None = None,
    analysis_tool: str = "OrcaWave",
    source_file: str | None = None,
    matrix_source: Literal["solver", "placeholder", "unknown"] | None = None,
) -> DiffractionResults:
    """Convert RAOData + HydroCoefficients to the unified DiffractionResults schema.

    This bridges the rao_extractor output to the OrcaFlexExporter input,
    enabling the full pipeline without OrcFxAPI.

    Parameters
    ----------
    rao : RAOData
        6-DOF RAO amplitudes and phases from xlsx extraction.
    coeffs : HydroCoefficients, optional
        Added mass and damping matrices. If None, zero-filled matrices are used.
    water_depth : float
        Water depth in meters, or "infinite". Required: the workbook does not
        state it, and no default is assumed.
    analysis_tool : str
        Source solver name (default "OrcaWave").
    source_file : str, optional
        Path to the source xlsx file for metadata.
    matrix_source : str
        Explicit override. Otherwise keep the coefficient reader's provenance,
        which defaults to ``unknown``.

    Returns
    -------
    DiffractionResults
        Populated schema ready for OrcaFlexExporter.
    """
    water_depth = require_water_depth(water_depth)
    source = orcawave_source_of(rao)
    if source is not None:
        if source_file and Path(source_file).name != source.file_name:
            raise ValueError("Source filename disagrees with the native RAOs")
        if coeffs is not None:
            if coeffs.source_sha256 != source.sha256:
                raise ValueError("Native RAOs and radiation matrices must come from the same workbook")
            if not np.array_equal(rao.frequencies, coeffs.frequencies):
                raise ValueError("Native RAO and radiation frequency grids differ")
        source_file = source.file_name
    freq_data = FrequencyData(
        values=rao.frequencies,
        periods=2.0 * np.pi / rao.frequencies,
        count=len(rao.frequencies),
        min_freq=float(np.min(rao.frequencies)),
        max_freq=float(np.max(rao.frequencies)),
    )
    heading_data = HeadingData(
        values=rao.directions,
        count=len(rao.directions),
        min_heading=float(np.min(rao.directions)),
        max_heading=float(np.max(rao.directions)),
    )

    rotation_unit = source.rotation_unit if source is not None else getattr(rao, "rotation_unit", None)
    if rotation_unit not in (None, "deg/m", "rad/m"):
        raise ValueError(f"Unsupported rotation unit {rotation_unit!r}")
    dof_list = [DOF.SURGE, DOF.SWAY, DOF.HEAVE, DOF.ROLL, DOF.PITCH, DOF.YAW]
    components: dict[DOF, RAOComponent] = {}
    for i, dof in enumerate(dof_list):
        unit = "m/m" if i < 3 else "deg/m"
        magnitude = rao.amplitudes[:, :, i]
        if i >= 3 and rotation_unit == "rad/m":
            magnitude = radians_to_degrees(magnitude)
        components[dof] = RAOComponent(
            dof=dof,
            magnitude=magnitude,
            phase=rao.phases[:, :, i],
            frequencies=freq_data,
            headings=heading_data,
            unit=unit,
        )

    rao_set = RAOSet(
        vessel_name=rao.vessel_name,
        analysis_tool=analysis_tool,
        water_depth=water_depth,
        surge=components[DOF.SURGE],
        sway=components[DOF.SWAY],
        heave=components[DOF.HEAVE],
        roll=components[DOF.ROLL],
        pitch=components[DOF.PITCH],
        yaw=components[DOF.YAW],
        created_date=datetime.now().strftime("%Y-%m-%d"),
        source_file=source_file,
    )

    # Build added mass / damping sets
    if coeffs is not None:
        if matrix_source is None:
            matrix_source = coeffs.matrix_source
        # The same mass factor applies to every block, including te/s → N.s/m.
        mass, damping = coeffs.added_mass, coeffs.damping
        infinite_mass = coeffs.infinite_added_mass
        if coeffs.mass_unit not in ("kg", "te", "t"):
            raise ValueError(f"Unsupported mass unit {coeffs.mass_unit!r}")
        if coeffs.mass_unit in ("te", "t"):
            mass, damping = tonnes_to_kg(mass), tonnes_to_kg(damping)
            if infinite_mass is not None:
                infinite_mass = tonnes_to_kg(infinite_mass)
        am_freq = FrequencyData(
            values=coeffs.frequencies,
            periods=2.0 * np.pi / coeffs.frequencies,
            count=len(coeffs.frequencies),
            min_freq=float(np.min(coeffs.frequencies)),
            max_freq=float(np.max(coeffs.frequencies)),
        )
        am_matrices = [
            HydrodynamicMatrix(
                matrix=mass[i],
                frequency=float(coeffs.frequencies[i]),
                matrix_type="added_mass",
                units=dict(ADDED_MASS_UNITS),
                source=matrix_source,
            )
            for i in range(len(coeffs.frequencies))
        ]
        damp_matrices = [
            HydrodynamicMatrix(
                matrix=damping[i],
                frequency=float(coeffs.frequencies[i]),
                matrix_type="damping",
                units=dict(DAMPING_UNITS),
                source=matrix_source,
            )
            for i in range(len(coeffs.frequencies))
        ]
        added_mass_set = AddedMassSet(
            vessel_name=rao.vessel_name,
            analysis_tool=analysis_tool,
            water_depth=water_depth,
            matrices=am_matrices,
            infinite_frequency=HydrodynamicMatrix(
                matrix=infinite_mass,
                frequency=np.inf,
                matrix_type="added_mass",
                units=dict(ADDED_MASS_UNITS),
                source=matrix_source,
            ) if infinite_mass is not None else None,
            frequencies=am_freq,
            source_file=source_file,
            created_date=datetime.now().strftime("%Y-%m-%d"),
        )
        damping_set = DampingSet(
            vessel_name=rao.vessel_name,
            analysis_tool=analysis_tool,
            water_depth=water_depth,
            matrices=damp_matrices,
            frequencies=am_freq,
            source_file=source_file,
            created_date=datetime.now().strftime("%Y-%m-%d"),
        )
    else:
        # DiffractionResults requires non-None sets — fill with zeros
        zero_freq = FrequencyData(
            values=rao.frequencies,
            periods=2.0 * np.pi / rao.frequencies,
            count=len(rao.frequencies),
            min_freq=float(np.min(rao.frequencies)),
            max_freq=float(np.max(rao.frequencies)),
        )
        zero_am = [
            HydrodynamicMatrix(
                matrix=np.zeros((6, 6)),
                frequency=float(f),
                matrix_type="added_mass",
                units=dict(ADDED_MASS_UNITS),
                source="placeholder",
            )
            for f in rao.frequencies
        ]
        zero_damp = [
            HydrodynamicMatrix(
                matrix=np.zeros((6, 6)),
                frequency=float(f),
                matrix_type="damping",
                units=dict(DAMPING_UNITS),
                source="placeholder",
            )
            for f in rao.frequencies
        ]
        added_mass_set = AddedMassSet(
            vessel_name=rao.vessel_name,
            analysis_tool=analysis_tool,
            water_depth=water_depth,
            matrices=zero_am,
            frequencies=zero_freq,
            created_date=datetime.now().strftime("%Y-%m-%d"),
        )
        damping_set = DampingSet(
            vessel_name=rao.vessel_name,
            analysis_tool=analysis_tool,
            water_depth=water_depth,
            matrices=zero_damp,
            frequencies=zero_freq,
            created_date=datetime.now().strftime("%Y-%m-%d"),
        )

    source_files = [source_file] if source_file else None

    return DiffractionResults(
        vessel_name=rao.vessel_name,
        analysis_tool=analysis_tool,
        water_depth=water_depth,
        raos=rao_set,
        added_mass=added_mass_set,
        damping=damping_set,
        created_date=datetime.now().strftime("%Y-%m-%d"),
        source_files=source_files,
        phase_convention=source.phase_convention if source else "unknown",
        orcawave_source=source,
    )


# ---------------------------------------------------------------------------
# Main pipeline function
# ---------------------------------------------------------------------------


def convert_orcawave_xlsx_to_orcaflex(
    xlsx_path: str | Path,
    output_dir: str | Path,
    vessel_name: str | None = None,
    water_depth: float | str | None = None,
    *,
    mass_unit: Literal["kg", "te"] | None = None,
) -> dict[str, Path]:
    """Convert an OrcaWave .xlsx results file to OrcaFlex vessel type files.

    This is the single-command entry point for the automated handoff pipeline.

    Parameters
    ----------
    xlsx_path : str or Path
        Path to OrcaWave .xlsx file (pipeline or native format).
    output_dir : str or Path
        Directory for output files (created if needed).
    vessel_name : str, optional
        Override the vessel name. Defaults to xlsx filename stem.
    water_depth : float
        Water depth in meters, or "infinite". Required: the workbook does not
        state it, and no default is assumed.
    mass_unit : {"kg", "te"}, optional
        Source mass unit for added mass and damping (kilograms or tonnes).
        Required when the pipeline workbook's unit is unknown. A declaration
        must agree with any unit established by the reader.

    Returns
    -------
    dict[str, Path]
        Mapping of output type to file path:
        - 'vessel_type': YAML manifest with CSV references
        - 'native_vessel_type': OrcaFlex hydrodynamic tables for native single-body workbooks
        - 'rao_csv': RAO CSV file
        - 'added_mass_csv': Added mass CSV
        - 'damping_csv': Damping CSV
        - 'excel': Hydrodynamics Excel workbook
        - 'summary': Text summary report
    """
    water_depth = require_water_depth(water_depth)
    xlsx_path = Path(xlsx_path)
    output_dir = Path(output_dir)

    # Step 1: Extract RAO data and hydro coefficients from xlsx
    rao = xlsx_to_rao_data(xlsx_path, vessel_name=vessel_name)
    coeffs = xlsx_to_hydro_coefficients(xlsx_path)
    if mass_unit is not None:
        if not isinstance(mass_unit, str) or mass_unit not in ("kg", "te"):
            raise ValueError("mass_unit must be 'kg' or 'te'")
        if coeffs.mass_unit not in ("unknown", mass_unit):
            raise ValueError(f"mass_unit conflicts with workbook unit {coeffs.mass_unit!r}")
        coeffs.mass_unit = mass_unit
    elif coeffs.mass_unit == "unknown":
        raise ValueError("Unknown mass unit. Supply mass_unit or --mass-unit (kg or te).")

    # Step 2: Convert to unified DiffractionResults
    results = rao_data_to_diffraction_results(
        rao=rao,
        coeffs=coeffs,
        water_depth=water_depth,
        source_file=str(xlsx_path),
    )

    # Step 3: Export to OrcaFlex formats
    exporter = OrcaFlexExporter(results, output_dir)
    outputs = exporter.export_all()

    return outputs


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------


def _build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="orcawave_to_orcaflex",
        description="Convert OrcaWave .xlsx results to OrcaFlex vessel type files.",
    )
    parser.add_argument(
        "xlsx_path",
        type=Path,
        help="Path to OrcaWave .xlsx results file",
    )
    parser.add_argument(
        "-o", "--output-dir",
        type=Path,
        default=Path("output/orcaflex"),
        help="Output directory (default: output/orcaflex)",
    )
    parser.add_argument(
        "--vessel-name",
        type=str,
        default=None,
        help="Override vessel name (default: xlsx filename stem)",
    )
    parser.add_argument(
        "--water-depth",
        type=float,
        required=True,
        help="Water depth in meters; 'inf' for deep water",
    )
    parser.add_argument(
        "--mass-unit",
        choices=("kg", "te"),
        help="Source mass unit for matrices, required when unknown (kg or tonnes)",
    )
    return parser


def main(argv: list[str] | None = None) -> int:
    """CLI entry point."""
    parser = _build_parser()
    args = parser.parse_args(argv)

    if not args.xlsx_path.exists():
        print(f"ERROR: File not found: {args.xlsx_path}", file=sys.stderr)
        return 1

    try:
        outputs = convert_orcawave_xlsx_to_orcaflex(
            xlsx_path=args.xlsx_path,
            output_dir=args.output_dir,
            vessel_name=args.vessel_name,
            water_depth=args.water_depth,
            mass_unit=args.mass_unit,
        )
    except Exception as exc:
        print(f"ERROR: {exc}", file=sys.stderr)
        return 1

    print(f"OrcaWave → OrcaFlex conversion complete:")
    print(f"  Source: {args.xlsx_path}")
    print(f"  Output: {args.output_dir}")
    for key, path in outputs.items():
        size_kb = path.stat().st_size / 1024
        print(f"    {key}: {path.name} ({size_kb:.1f} KB)")

    return 0


if __name__ == "__main__":
    sys.exit(main())


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

__all__ = [
    "convert_orcawave_xlsx_to_orcaflex",
    "rao_data_to_diffraction_results",
]
