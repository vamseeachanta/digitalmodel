#!/usr/bin/env python3
"""
Diffraction Analysis CLI Tools

ABOUTME: Command-line interface for diffraction analysis conversion, comparison, and batch processing.

Provides CLI commands for:
- Converting AQWA results to OrcaFlex format
- Converting OrcaWave results to OrcaFlex format
- Comparing AQWA vs OrcaWave results
- Batch processing multiple vessels
- Geometry quality validation

Version: 3.0.0 (Phase 3)
Status: CLI automation tools
"""

import click
from pathlib import Path
import json
import sys

from typing import Any

from digitalmodel.hydrodynamics.diffraction import (
    AQWAConverter,
    OrcaFlexExporter,
    validate_results,
)

# The OrcaWave converter imports OrcFxAPI, so it is resolved when an
# OrcaWave command runs, not when the CLI module is imported (issue #2526).
# Tests may bind ``OrcaWaveConverter`` to a fake.
_UNRESOLVED = object()
OrcaWaveConverter: Any = _UNRESOLVED


def _orcawave_converter() -> Any:
    """Return the OrcaWave converter class, or ``None`` without OrcFxAPI."""
    global OrcaWaveConverter
    if OrcaWaveConverter is _UNRESOLVED:
        from digitalmodel.hydrodynamics.diffraction import solver

        OrcaWaveConverter = solver.OrcaWaveConverter
    return OrcaWaveConverter


def __getattr__(name: str) -> Any:
    if name == "ORCAWAVE_AVAILABLE":
        return _orcawave_converter() is not None
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")

from digitalmodel.hydrodynamics.diffraction.comparison_framework import compare_diffraction_results
from digitalmodel.hydrodynamics.diffraction.batch_processor import process_batch_from_config_file
from digitalmodel.hydrodynamics.diffraction.export_contract import format_export


def _display_verdict(verdict: str) -> str:
    """Map an internal verdict to its CLI display string.

    Per locked decision D3, the canonical ``WARNING`` is displayed as ``WARN``
    at the CLI boundary only; the stored/persisted value remains ``WARNING``.
    """
    return "WARN" if verdict == "WARNING" else verdict


def _echo_validation_block(result) -> None:
    """Print the structured output paths + validation verdict for a run.

    Shared by ``run-orcawave`` and ``run-aqwa``. Prints OWR/Data/XLSX/Report/
    Validation paths (only those that apply to the given result) plus the
    verdict, displaying ``WARN`` for an internal ``WARNING``.
    """
    owr = getattr(result, "owr_path", None)
    if owr is not None:
        click.echo(f"  OWR        : {owr}")
    if result.data_file is not None:
        click.echo(f"  Data file  : {result.data_file}")
    exports = result.export_dispositions
    click.echo(f"  XLSX       : {format_export(exports['xlsx'])}")
    click.echo(f"  Report     : {format_export(exports['report'])}")
    verdict = result.validation_verdict
    color = {
        "PASS": "green",
        "WARNING": "yellow",
        "FAIL": "red",
        "ERROR": "red",
        "SKIPPED": "white",
    }.get(verdict, "white")
    click.echo(
        "  Validation : "
        + click.style(_display_verdict(verdict), fg=color)
    )
    if result.validation_report_path is not None:
        click.echo(f"  Valid. rpt : {result.validation_report_path}")
    if result.validation_issues:
        for issue in result.validation_issues[:5]:
            click.echo(f"      - {issue}")
        extra = len(result.validation_issues) - 5
        if extra > 0:
            click.echo(f"      ... and {extra} more")


def _echo_deck_check(deck_check) -> None:
    """Print whether the AQWA listing was compared with its deck."""
    from digitalmodel.hydrodynamics.diffraction.aqwa_deck_check import CHECKED, describe

    if not deck_check:
        return
    colour = 'green' if deck_check['status'] == CHECKED else 'yellow'
    click.echo(click.style(f"[{deck_check['status'].upper()}] {describe(deck_check)}", fg=colour))


@click.group()
@click.version_option(version="3.0.0", prog_name="diffraction")
def cli():
    """
    Diffraction Analysis Tools - CLI for AQWA/OrcaWave conversion and analysis

    Convert diffraction results to OrcaFlex format, compare results,
    and process multiple vessels in batch mode.
    """
    pass


@cli.command('convert-aqwa')
@click.argument('analysis_folder', type=click.Path(exists=True))
@click.argument('vessel_name')
@click.option('--water-depth', '-d', type=float, required=True,
              help='Water depth in meters')
@click.option('--output', '-o', type=click.Path(), default='output',
              help='Output directory (default: output)')
@click.option('--validate/--no-validate', default=True,
              help='Run validation checks (default: True)')
@click.option('--formats', '-f', multiple=True,
              type=click.Choice(['all', 'vessel_type', 'rao_csv', 'added_mass_csv',
                                'damping_csv', 'excel', 'summary']),
              default=['all'],
              help='Export formats (default: all)')
@click.option('--deck', type=click.Path(exists=True, dir_okay=False), default=None,
              help='AQWA .dat deck of the run. Default: the .dat beside the .LIS '
                   'with the same stem; without one the result is reported as '
                   'not checked against the deck.')
def convert_aqwa(analysis_folder, vessel_name, water_depth, output, validate, formats, deck):
    """
    Convert AQWA diffraction results to OrcaFlex format.

    ANALYSIS_FOLDER: Path to AQWA analysis folder containing .LIS files

    VESSEL_NAME: Name of vessel

    Example:
        diffraction convert-aqwa ./aqwa_analysis FPSO_A -d 1200 -o ./output
    """
    click.echo("=" * 80)
    click.echo("AQWA to OrcaFlex Conversion")
    click.echo("=" * 80)
    click.echo(f"Analysis folder: {analysis_folder}")
    click.echo(f"Vessel: {vessel_name}")
    click.echo(f"Water depth: {water_depth} m")
    click.echo(f"Output: {output}")
    click.echo()

    try:
        # Convert
        click.echo("Converting AQWA results...")
        converter = AQWAConverter(
            analysis_folder=Path(analysis_folder),
            vessel_name=vessel_name,
            dat_file=Path(deck) if deck else None,
            find_deck=True,
        )

        results = converter.convert_to_unified_schema(water_depth=water_depth)
        click.echo(click.style("[OK] Conversion successful", fg='green'))
        _echo_deck_check(converter.deck_check)

        # Validate
        if validate:
            click.echo("\nValidating results...")
            output_dir = Path(output)
            output_dir.mkdir(parents=True, exist_ok=True)

            validation_report = validate_results(
                results,
                output_file=output_dir / f"{vessel_name}_validation.json"
            )

            status = validation_report['overall_status']
            if status == 'PASS':
                click.echo(click.style(f"[OK] Validation: {status}", fg='green'))
            elif status == 'WARNING':
                click.echo(click.style(f"[WARNING] Validation: {status}", fg='yellow'))
            else:
                click.echo(click.style(f"[FAIL] Validation: {status}", fg='red'))
                sys.exit(1)

        # Export
        click.echo("\nExporting to OrcaFlex formats...")
        output_dir = Path(output)
        output_dir.mkdir(parents=True, exist_ok=True)

        exporter = OrcaFlexExporter(results, output_dir)

        if 'all' in formats:
            output_files = exporter.export_all()
        else:
            output_files = {}
            for fmt in formats:
                if fmt == 'vessel_type':
                    output_files['vessel_type'] = exporter.export_vessel_type()
                elif fmt == 'rao_csv':
                    output_files['rao_csv'] = exporter.export_raos_csv()
                elif fmt == 'added_mass_csv':
                    output_files['added_mass_csv'] = exporter.export_added_mass_csv()
                elif fmt == 'damping_csv':
                    output_files['damping_csv'] = exporter.export_damping_csv()
                elif fmt == 'excel':
                    output_files['excel'] = exporter.export_excel_workbook()
                elif fmt == 'summary':
                    output_files['summary'] = exporter.export_summary()

        click.echo(click.style(f"\n[OK] Exported {len(output_files)} files:", fg='green'))
        for fmt, path in output_files.items():
            click.echo(f"  - {fmt}: {path.name}")

        click.echo("\n" + "=" * 80)
        click.echo(click.style("Conversion Complete!", fg='green', bold=True))
        click.echo("=" * 80)
        click.echo(f"Output directory: {output_dir}")

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {str(e)}", fg='red', bold=True))
        if '--verbose' in sys.argv:
            import traceback
            traceback.print_exc()
        sys.exit(1)


@cli.command('convert-orcawave')
@click.argument('model_file', type=click.Path(exists=True))
@click.option('--vessel-name', '-v', type=str, default=None,
              help='Vessel name (auto-detect if not specified)')
@click.option('--water-depth', '-d', type=float, required=True,
              help='Water depth in meters')
@click.option('--output', '-o', type=click.Path(), default='output',
              help='Output directory (default: output)')
@click.option('--validate/--no-validate', default=True,
              help='Run validation checks (default: True)')
@click.option('--formats', '-f', multiple=True,
              type=click.Choice(['all', 'vessel_type', 'rao_csv', 'added_mass_csv',
                                'damping_csv', 'excel', 'summary']),
              default=['all'],
              help='Export formats (default: all)')
def convert_orcawave(model_file, vessel_name, water_depth, output, validate, formats):
    """
    Convert OrcaWave diffraction results to OrcaFlex format.

    MODEL_FILE: Path to OrcaFlex model file (.sim or .dat)

    Example:
        diffraction convert-orcawave model.sim -d 1200 -o ./output
        diffraction convert-orcawave model.sim -v FPSO_A -d 1200
    """
    converter_class = _orcawave_converter()
    if converter_class is None:
        click.echo(click.style("[ERROR] OrcFxAPI not available. Install OrcaFlex with Python API.", fg='red', bold=True))
        sys.exit(1)

    click.echo("=" * 80)
    click.echo("OrcaWave to OrcaFlex Conversion")
    click.echo("=" * 80)
    click.echo(f"Model file: {model_file}")
    click.echo(f"Vessel: {vessel_name or 'auto-detect'}")
    click.echo(f"Water depth: {water_depth} m")
    click.echo(f"Output: {output}")
    click.echo()

    try:
        # Convert
        click.echo("Converting OrcaWave results...")
        converter = converter_class(
            model_file=Path(model_file),
            vessel_name=vessel_name
        )

        results = converter.convert_to_unified_schema(water_depth=water_depth)
        click.echo(click.style(f"[OK] Conversion successful (vessel: {results.vessel_name})", fg='green'))

        # Validate
        if validate:
            click.echo("\nValidating results...")
            output_dir = Path(output)
            output_dir.mkdir(parents=True, exist_ok=True)

            validation_report = validate_results(
                results,
                output_file=output_dir / f"{results.vessel_name}_validation.json"
            )

            status = validation_report['overall_status']
            if status == 'PASS':
                click.echo(click.style(f"[OK] Validation: {status}", fg='green'))
            elif status == 'WARNING':
                click.echo(click.style(f"[WARNING] Validation: {status}", fg='yellow'))
            else:
                click.echo(click.style(f"[FAIL] Validation: {status}", fg='red'))

        # Export
        click.echo("\nExporting to OrcaFlex formats...")
        output_dir = Path(output)
        output_dir.mkdir(parents=True, exist_ok=True)

        exporter = OrcaFlexExporter(results, output_dir)

        if 'all' in formats:
            output_files = exporter.export_all()
        else:
            output_files = {}
            for fmt in formats:
                if fmt == 'vessel_type':
                    output_files['vessel_type'] = exporter.export_vessel_type()
                elif fmt == 'rao_csv':
                    output_files['rao_csv'] = exporter.export_raos_csv()
                elif fmt == 'added_mass_csv':
                    output_files['added_mass_csv'] = exporter.export_added_mass_csv()
                elif fmt == 'damping_csv':
                    output_files['damping_csv'] = exporter.export_damping_csv()
                elif fmt == 'excel':
                    output_files['excel'] = exporter.export_excel_workbook()
                elif fmt == 'summary':
                    output_files['summary'] = exporter.export_summary()

        click.echo(click.style(f"\n[OK] Exported {len(output_files)} files:", fg='green'))
        for fmt, path in output_files.items():
            click.echo(f"  - {fmt}: {path.name}")

        click.echo("\n" + "=" * 80)
        click.echo(click.style("Conversion Complete!", fg='green', bold=True))
        click.echo("=" * 80)
        click.echo(f"Output directory: {output_dir}")

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {str(e)}", fg='red', bold=True))
        if '--verbose' in sys.argv:
            import traceback
            traceback.print_exc()
        sys.exit(1)


@cli.command('compare')
@click.argument('aqwa_folder', type=click.Path(exists=True))
@click.argument('orcawave_file', type=click.Path(exists=True))
@click.argument('vessel_name')
@click.option('--water-depth', '-d', type=float, required=True,
              help='Water depth in meters')
@click.option('--output', '-o', type=click.Path(), default='comparison',
              help='Output directory (default: comparison)')
@click.option('--tolerance', '-t', type=float, default=None,
              help='Retired scalar option; use the Python comparison policy API.')
@click.option('--deck', type=click.Path(exists=True, dir_okay=False), default=None,
              help='AQWA .dat deck of the run. Default: the .dat beside the .LIS '
                   'with the same stem; without one the result is reported as '
                   'not checked against the deck.')
def compare(aqwa_folder, orcawave_file, vessel_name, water_depth, output, tolerance, deck):
    """
    Compare AQWA and OrcaWave diffraction results.

    AQWA_FOLDER: Path to AQWA analysis folder

    ORCAWAVE_FILE: Path to OrcaFlex model file

    VESSEL_NAME: Name of vessel

    Example:
        diffraction compare ./aqwa_analysis model.sim FPSO_A -d 1200
    """
    if tolerance is not None:
        raise click.UsageError("tolerance requires an explicit comparison policy; use the Python API")

    converter_class = _orcawave_converter()
    if converter_class is None:
        click.echo(click.style("[ERROR] OrcFxAPI not available for OrcaWave comparison.", fg='red', bold=True))
        sys.exit(1)

    click.echo("=" * 80)
    click.echo("AQWA vs OrcaWave Comparison")
    click.echo("=" * 80)
    click.echo(f"AQWA folder: {aqwa_folder}")
    click.echo(f"OrcaWave file: {orcawave_file}")
    click.echo(f"Vessel: {vessel_name}")
    click.echo(f"Water depth: {water_depth} m")
    click.echo("Comparison mode: diagnostic; no acceptance policy supplied")
    click.echo()

    try:
        # Convert AQWA
        click.echo("Converting AQWA results...")
        aqwa_converter = AQWAConverter(
            Path(aqwa_folder), vessel_name,
            dat_file=Path(deck) if deck else None, find_deck=True)
        aqwa_results = aqwa_converter.convert_to_unified_schema(water_depth)
        click.echo(click.style("[OK] AQWA conversion complete", fg='green'))
        _echo_deck_check(aqwa_converter.deck_check)

        # Convert OrcaWave
        click.echo("Converting OrcaWave results...")
        orcawave_converter = converter_class(Path(orcawave_file), vessel_name)
        orcawave_results = orcawave_converter.convert_to_unified_schema(water_depth)
        click.echo(click.style("[OK] OrcaWave conversion complete", fg='green'))

        # Compare
        click.echo("\nComparing results...")
        output_dir = Path(output)
        output_dir.mkdir(parents=True, exist_ok=True)

        report = compare_diffraction_results(
            aqwa_results,
            orcawave_results,
            output_dir,
            tolerance=tolerance
        )

        click.echo("\n" + "=" * 80)
        click.echo("Comparison Results")
        click.echo("=" * 80)
        click.echo(f"Overall Agreement: {report.overall_agreement}")
        click.echo(f"Comparison report: {output_dir / f'{vessel_name}_comparison.json'}")

        if report.notes:
            click.echo("\nNotes:")
            for note in report.notes:
                click.echo(f"  - {note}")

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {str(e)}", fg='red', bold=True))
        if '--verbose' in sys.argv:
            import traceback
            traceback.print_exc()
        sys.exit(1)


@cli.command('batch')
@click.argument('config_file', type=click.Path(exists=True))
def batch(config_file):
    """
    Batch process multiple vessels from configuration file.

    CONFIG_FILE: Path to JSON configuration file

    Example:
        diffraction batch config.json

    Config file format:
    {
      "configurations": [
        {
          "vessel_name": "FPSO_A",
          "source_type": "aqwa",
          "source_path": "./aqwa_analysis",
          "water_depth": 1200.0,
          "output_dir": "./output/FPSO_A",
          "dat_file": "./aqwa_analysis/FPSO_A.dat"
        }
      ],
      "parallel": true,
      "max_workers": 4
    }

    "dat_file" is optional: without it the .dat beside the .LIS with the
    same stem is used, and a configuration whose listing is not checked
    against a deck ends with status 'warning'.
    """
    click.echo("=" * 80)
    click.echo("Batch Diffraction Processing")
    click.echo("=" * 80)
    click.echo(f"Configuration: {config_file}")
    click.echo()

    try:
        report = process_batch_from_config_file(Path(config_file))

        click.echo("\n" + "=" * 80)
        click.echo("Batch Processing Summary")
        click.echo("=" * 80)
        click.echo(f"Total configurations: {report.total_configurations}")
        click.echo(click.style(f"Successful: {report.successful}", fg='green'))
        if report.warnings > 0:
            click.echo(click.style(f"Warnings: {report.warnings}", fg='yellow'))
        if report.failed > 0:
            click.echo(click.style(f"Failed: {report.failed}", fg='red'))
        click.echo(f"Total duration: {report.total_duration:.2f} seconds")
        if report.failed:
            sys.exit(1)

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {str(e)}", fg='red', bold=True))
        if '--verbose' in sys.argv:
            import traceback
            traceback.print_exc()
        sys.exit(1)


# ---------------------------------------------------------------------------
# WRK-061: Spec converter commands
# ---------------------------------------------------------------------------

@cli.command("convert-spec")
@click.argument("spec_path", type=click.Path(exists=True))
@click.option(
    "--solver",
    "-s",
    type=click.Choice(["aqwa", "orcawave", "all"], case_sensitive=False),
    default="all",
    help="Target solver (default: all)",
)
@click.option(
    "--format",
    "-f",
    "fmt",
    type=click.Choice(["single", "modular"], case_sensitive=False),
    default="single",
    help="Output format (default: single)",
)
@click.option(
    "--output",
    "-o",
    type=click.Path(),
    default="output",
    help="Output directory (default: output)",
)
@click.option(
    "--quality-gates/--no-quality-gates",
    default=True,
    help=(
        "Run geometry quality gates on packaged meshes; FAIL blocks "
        "conversion (default: --quality-gates)"
    ),
)
def convert_spec(spec_path, solver, fmt, output, quality_gates):
    """Convert a DiffractionSpec YAML to solver input files.

    SPEC_PATH: Path to a spec.yml file conforming to DiffractionSpec schema.

    Example:
        diffraction convert-spec analysis.yml --solver aqwa --format single
        diffraction convert-spec analysis.yml --solver all -o ./output
    """
    from digitalmodel.hydrodynamics.diffraction.spec_converter import SpecConverter

    click.echo("=" * 80)
    click.echo("Spec Converter")
    click.echo("=" * 80)
    click.echo(f"Spec file : {spec_path}")
    click.echo(f"Solver    : {solver}")
    click.echo(f"Format    : {fmt}")
    click.echo(f"Output    : {output}")
    click.echo()

    try:
        converter = SpecConverter(Path(spec_path))

        if solver == "all":
            results = converter.convert_all(
                format=fmt,
                output_dir=Path(output),
                quality_gates=quality_gates,
            )
            click.echo(click.style("[OK] Conversion complete:", fg="green"))
            for name, path in results.items():
                click.echo(f"  {name}: {path}")
        else:
            result_path = converter.convert(
                solver=solver,
                format=fmt,
                output_dir=Path(output),
                quality_gates=quality_gates,
            )
            click.echo(click.style("[OK] Conversion complete:", fg="green"))
            click.echo(f"  {solver}: {result_path}")
        for warning in converter.quality_warnings:
            click.echo(click.style(f"  [QUALITY] {warning}", fg="yellow"))

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {e}", fg="red", bold=True))
        sys.exit(1)


@cli.command("spec-info")
@click.argument("spec_path", type=click.Path(exists=True, dir_okay=False, path_type=Path))
def spec_info(spec_path):
    """List bodies, mesh references and grids without generating a deck."""
    from digitalmodel.hydrodynamics.diffraction.spec_converter import SpecConverter

    try:
        spec = SpecConverter(spec_path).spec
        for body in spec.get_bodies():
            click.echo(f"{body.vessel.name}: {body.vessel.geometry.mesh_file}")
        click.echo(f"Frequencies: {len(spec.frequencies.to_frequencies_rad_s())}")
        click.echo(f"Headings: {len(spec.wave_headings.to_heading_list())}")
    except Exception as exc:
        raise click.ClickException(str(exc)) from exc


@cli.command("mesh-validate")
@click.argument("mesh_path", type=click.Path(exists=True, dir_okay=False, path_type=Path))
@click.option("--report", is_flag=True, help="Show the full mesh quality report as JSON.")
def mesh_validate(mesh_path, report):
    """Check one GDF, DAT or STL panel mesh offline."""
    from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline

    pipeline = MeshPipeline()
    try:
        quality = pipeline.validate(pipeline.load(mesh_path))
        if report:
            click.echo(json.dumps(quality.to_dict(), indent=2, allow_nan=False))
        else:
            click.echo(f"{quality.n_panels} panels, {quality.n_vertices} vertices")
            for warning in quality.warnings:
                click.echo(f"Warning: {warning}")
            for error in quality.errors:
                click.echo(f"Error: {error}")
    except Exception as exc:
        raise click.ClickException(str(exc)) from exc
    if not quality.is_valid:
        raise click.exceptions.Exit(1)


@cli.command("mesh-convert")
@click.argument("source", type=click.Path(exists=True, dir_okay=False, path_type=Path))
@click.argument("destination", type=click.Path(dir_okay=False, path_type=Path))
def mesh_convert(source, destination):
    """Convert a panel mesh using the destination extension (GDF, DAT or STL)."""
    from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline

    if destination.exists() or destination.is_symlink():
        raise click.ClickException(f"Destination already exists: {destination}")
    pipeline = MeshPipeline()
    try:
        target = pipeline.detect_format(destination)
        mesh = pipeline.load(source)
        if mesh.symmetry_plane and target.value != "gdf":
            raise ValueError("Destination does not preserve symmetry. Supply a full mesh.")
        quality = pipeline.validate(mesh)
        if not quality.is_valid:
            raise ValueError("Invalid mesh: " + ", ".join(quality.errors))
        click.echo(pipeline.convert(mesh, target, destination))
    except Exception as exc:
        raise click.ClickException(str(exc)) from exc


@cli.command("validate-spec")
@click.argument("spec_path", type=click.Path(exists=True))
def validate_spec(spec_path):
    """Validate a DiffractionSpec YAML file and report issues.

    SPEC_PATH: Path to a spec.yml file conforming to DiffractionSpec schema.

    Example:
        diffraction validate-spec analysis.yml
    """
    from digitalmodel.hydrodynamics.diffraction.spec_converter import SpecConverter

    click.echo("=" * 80)
    click.echo("Spec Validator")
    click.echo("=" * 80)
    click.echo(f"Spec file: {spec_path}")
    click.echo()

    try:
        converter = SpecConverter(Path(spec_path))
        issues = converter.validate()

        if issues:
            click.echo(click.style(f"[WARN] {len(issues)} issue(s) found:", fg="yellow"))
            for issue in issues:
                click.echo(f"  - {issue}")
            sys.exit(1)

        # Mesh quality gates (#608): FAIL is blocking, warnings are not.
        quality_failed = False
        for gate in converter.check_mesh_quality():
            if gate.status == "FAIL":
                quality_failed = True
                click.echo(click.style(
                    f"[QUALITY FAIL] {gate.label} ('{gate.mesh}'):", fg="red"
                ))
                for issue in gate.blocking:
                    click.echo(f"  - {issue}")
            elif gate.status == "WARNING":
                click.echo(click.style(
                    f"[QUALITY WARN] {gate.label} ('{gate.mesh}'):", fg="yellow"
                ))
                for warning in gate.warnings:
                    click.echo(f"  - {warning}")
            elif gate.status == "PASS":
                click.echo(click.style(
                    f"[QUALITY PASS] {gate.label} ('{gate.mesh}')", fg="green"
                ))
        if quality_failed:
            sys.exit(1)
        from .mesh_preflight import check_seabed_clearance

        check_seabed_clearance(converter.spec, Path(spec_path).parent)
        click.echo(click.style("[OK] Spec is valid.", fg="green"))

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {e}", fg="red", bold=True))
        sys.exit(1)


def _resolve_partial_spec(template, mass, cog, radii):
    """Combine non-overlapping template and command-line inputs."""
    import yaml

    data = yaml.safe_load(template.read_text(encoding="utf-8")) if template else {}
    if not isinstance(data, dict):
        raise ValueError("--template must contain a YAML mapping")
    vessel = data.setdefault("vessel", {})
    if not isinstance(vessel, dict):
        raise ValueError("vessel must be a mapping")
    geometry = vessel.get("geometry", {})
    environment = data.get("environment", {})
    inertia = vessel.setdefault("inertia", {})
    if not all(isinstance(block, dict) for block in (geometry, environment, inertia)):
        raise ValueError("geometry, environment and inertia must be mappings")
    if "mesh_file" in geometry:
        raise ValueError("vessel.geometry.mesh_file conflicts with --mesh")
    if "water_depth" in environment:
        raise ValueError("environment.water_depth conflicts with --water-depth")
    if ("mode" in inertia and click.get_current_context().get_parameter_source("inertia_mode")
            == click.core.ParameterSource.COMMANDLINE):
        raise ValueError("vessel.inertia.mode supplied twice")
    for name, value in (
        ("mass", mass), ("centre_of_gravity", cog), ("radii_of_gyration", radii),
    ):
        if value is not None:
            if name in inertia:
                raise ValueError(f"vessel.inertia.{name} supplied twice")
            inertia[name] = value
    return data


@cli.command("plan-study")
@click.argument("study", type=click.Path(exists=True, dir_okay=False, path_type=Path))
@click.argument("spec", type=click.Path(exists=True, dir_okay=False, path_type=Path))
@click.option("--output", "-o", type=click.Path(path_type=Path), required=True)
@click.option("--max-cases", required=True, type=click.IntRange(min=1))
def plan_study(study, spec, output, max_cases):
    """Dry-run an OrcaWave mesh and grid study into a new output directory."""
    from .orcawave_convergence import prepare_study

    try:
        manifest = prepare_study(study, spec, output, max_cases=max_cases)
    except (OSError, ValueError) as exc:
        raise click.ClickException(str(exc)) from exc
    for case in manifest["cases"]:
        click.echo(f"{case['directory']} {case['deck']}")
        for warning in case["warnings"]:
            click.echo(f"  {warning}")
    click.echo(f"[DRY_RUN] {output / 'study.json'}")


@cli.command("compare-study")
@click.argument("directory", type=click.Path(exists=True, file_okay=False, path_type=Path))
def compare_study_cmd(directory):
    """Compare exported results.json files for a planned study and print JSON."""
    from .orcawave_convergence import compare_study

    try:
        click.echo(json.dumps(compare_study(directory), indent=2, allow_nan=False))
    except (OSError, ValueError, KeyError, TypeError) as exc:
        raise click.ClickException(str(exc)) from exc


@cli.command("resolve")
@click.option(
    "--outcome",
    type=click.Choice(
        ["ship_raos", "added_mass_damping", "qtf"], case_sensitive=False
    ),
    required=True,
    help="Target outcome to resolve.",
)
@click.option("--mesh", "mesh_file", type=click.Path(), required=True)
@click.option("--water-depth", required=True, help="Water depth or 'infinite'.")
@click.option("--out", "out_path", type=click.Path(), required=True)
@click.option("--loa", type=float, default=None)
@click.option("--beam", type=float, default=None)
@click.option("--draft", type=float, default=None)
@click.option("--displacement", type=float, default=None)
@click.option("--hull-id", type=str, default=None)
@click.option(
    "--inertia-mode",
    type=click.Choice(["free_floating", "explicit"], case_sensitive=False),
    default="free_floating",
    show_default=True,
)
@click.option("--mass", type=float, help="Body mass in kg.")
@click.option("--cog", nargs=3, type=float, help="Centre of gravity X Y Z in m.")
@click.option("--radii-of-gyration", nargs=3, type=float, help="Kxx Kyy Kzz in m about body axes.")
@click.option("--estimate-inertia", is_flag=True, help="Allow uncited estimates of missing inertia.")
@click.option("--template", type=click.Path(exists=True, dir_okay=False, path_type=Path),
              help="Partial YAML spec with inertia or frequency and heading grids.")
def resolve_cmd(
    outcome,
    mesh_file,
    water_depth,
    out_path,
    loa,
    beam,
    draft,
    displacement,
    hull_id,
    inertia_mode,
    mass,
    cog,
    radii_of_gyration,
    estimate_inertia,
    template,
):
    """Resolve a mesh into a DiffractionSpec YAML.

    Supply positive finite dimensions (m), mass (kg), displacement (t)
    and radii of gyration (m) when known. The centre of gravity is a
    finite coordinate triple (m). Use a positive water depth (m) or infinite.
    Displacement does not replace --mass. Use --estimate-inertia only
    for an uncited estimate.

    Defaults are 30 frequencies from 0.2 to 2.0 rad/s and headings from 0
    to 180 degrees every 15 degrees. Override in --template using angular
    frequencies (rad/s) or periods (s). Hz is unsupported.

    Check with diffraction validate-spec SPEC and package with
    diffraction run-orcawave SPEC --dry-run.

    --out must be distinct from the template and all referenced meshes.
    Relative meshes resolve beside the output spec. The overwrite check
    also protects inputs relative to the template and working directory.
    """
    from .mesh_packaging import iter_mesh_references, resolve_mesh_path
    from digitalmodel.hydrodynamics.diffraction.resolver import (
        INERTIA_ESTIMATE_TAG,
        MissingInertiaError,
        PrincipalDimensions,
        ResolverInputs,
        resolve,
    )

    dimensions = None
    supplied_dims = [loa is not None, beam is not None, draft is not None]
    if any(supplied_dims):
        if not all(supplied_dims):
            click.echo(
                click.style(
                    "[ERROR] --loa, --beam, and --draft must be supplied together",
                    fg="red",
                    bold=True,
                )
            )
            sys.exit(1)
        dimensions = PrincipalDimensions(
            loa=loa,
            beam=beam,
            draft=draft,
            displacement_t=displacement,
        )

    try:
        wd: float | str
        if water_depth.lower() in ("infinite", "inf", "deep"):
            wd = water_depth
        else:
            # Inside try so a malformed value yields the formatted [ERROR]
            # exit-1 path rather than an uncaught ValueError traceback.
            wd = float(water_depth)
        spec, ledger = resolve(
            outcome,
            ResolverInputs(
                dimensions=dimensions,
                displacement_t=displacement if dimensions is None else None,
                mesh_file=str(Path(mesh_file).resolve()),
                partial_spec=_resolve_partial_spec(template, mass, cog, radii_of_gyration),
                estimate_inertia=estimate_inertia,
                water_depth=wd,
                hull_id=hull_id,
                inertia_mode=inertia_mode,
            ),
        )
        out = Path(out_path)
        # Protect both input and output locations, including the directories
        # on either side of a symlink. Do this before creating directories.
        target = out.resolve()
        directories = {Path.cwd(), out.parent, target.parent}
        if template is not None:
            directories.update((template.parent, template.resolve().parent))
        sources = {
            resolve_mesh_path(ref.mesh_file, directory)
            for ref in iter_mesh_references(spec)
            for directory in directories
        }
        if template is not None:
            sources.add(template)
        for source in sources:
            if target == source.resolve() or (
                out.exists() and source.exists() and out.samefile(source)
            ):
                raise ValueError("--out must differ from every referenced mesh and the template")
        out.parent.mkdir(parents=True, exist_ok=True)
        spec.to_yaml(out)
        click.echo(click.style("[OK] Resolved diffraction spec.", fg="green"))
        click.echo(f"Spec: {out}")
        if INERTIA_ESTIMATE_TAG in spec.metadata.tags:
            click.echo("[UNCITED ESTIMATE] Vessel inertia includes estimates from "
                       "dimensions or hull lookup without a cited applicability range.")
        click.echo("Assumptions:")
        if not ledger:
            click.echo("  No assumed values — all inputs were user-supplied.")
        else:
            for record in ledger.rows():
                click.echo(
                    "  - "
                    f"{record.field}: {record.value} "
                    f"[{record.source.value}, {record.confidence.value}]"
                )
    except MissingInertiaError as exc:
        click.echo(f"[ERROR] {exc}")
        click.echo("Supply --mass, --cog and --radii-of-gyration or vessel.inertia "
                   "in --template, or pass --estimate-inertia for an uncited estimate.")
        sys.exit(1)
    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {e}", fg="red", bold=True))
        sys.exit(1)


# ---------------------------------------------------------------------------
# WRK-029: OrcaWave runner command
# ---------------------------------------------------------------------------


@cli.command("orcawave-doctor")
@click.option(
    "--output",
    "-o",
    type=click.Path(),
    default=None,
    help="Output directory to test for writability (default: cwd)",
)
@click.option(
    "--executable",
    type=click.Path(),
    default=None,
    help="Explicit OrcaWave executable path to verify.",
)
@click.option(
    "--require-solver",
    is_flag=True,
    default=False,
    help="Exit nonzero if the host cannot actually solve (dry-run only).",
)
def orcawave_doctor_cmd(output, executable, require_solver):
    """Diagnose OrcaWave runtime readiness on this host.

    Reports PASS/WARN/FAIL for the OrcFxAPI binding, executable detection,
    ORCAWAVE_PATH, output-directory writability, and thread/memory guidance,
    then states whether the host is solver-capable or dry-run only.

    Exit policy: 0 = host usable (dry-run-only is a supported mode);
    nonzero = any FAIL check, or dry-run-only with --require-solver.
    """
    from digitalmodel.hydrodynamics.diffraction.orcawave_doctor import run_doctor

    click.echo("=" * 80)
    click.echo("OrcaWave Doctor")
    click.echo("=" * 80)

    checks, capability = run_doctor(
        output_dir=Path(output) if output else None,
        executable=Path(executable) if executable else None,
    )
    colors = {"PASS": "green", "WARN": "yellow", "FAIL": "red"}
    for check in checks:
        click.echo(
            click.style(f"[{check.status:4}] ", fg=colors[check.status])
            + f"{check.name}: {check.detail}"
        )

    failed = any(c.status == "FAIL" for c in checks)
    if failed:
        click.echo(click.style("\n[FAIL] Hard failures present.", fg="red"))
        sys.exit(1)
    if require_solver and capability == "dry-run-only":
        click.echo(click.style(
            "\n[FAIL] --require-solver: host is dry-run only.", fg="red"
        ))
        sys.exit(1)
    click.echo(click.style(f"\n[OK] Host usable ({capability}).", fg="green"))


@cli.command("run-orcawave")
@click.argument("spec_path", type=click.Path(exists=True))
@click.option(
    "--output",
    "-o",
    type=click.Path(),
    default="output",
    help="Output directory (default: output)",
)
@click.option(
    "--dry-run",
    is_flag=True,
    default=False,
    help="Generate files only; do not invoke the solver.",
)
@click.option(
    "--timeout",
    "-t",
    type=int,
    default=7200,
    help="Solver timeout in seconds (default: 7200)",
)
@click.option(
    "--executable",
    type=click.Path(),
    default=None,
    help="Explicit path to OrcaWave executable.",
)
@click.option(
    "--modular/--no-modular",
    default=True,
    help="Generate modular section files alongside (default: --modular)",
)
@click.option(
    "--validate/--no-validate",
    default=True,
    help="Validate diffraction results after a successful run (default: --validate)",
)
@click.option(
    "--strict-validation/--no-strict-validation",
    default=False,
    help=(
        "Treat a FAIL/ERROR validation verdict as a run failure "
        "(default: --no-strict-validation)"
    ),
)
@click.option(
    "--quality-gates/--no-quality-gates",
    default=True,
    help=(
        "Run geometry quality gates on packaged meshes; FAIL blocks the "
        "run (default: --quality-gates)"
    ),
)
def run_orcawave_cmd(
    spec_path,
    output,
    dry_run,
    timeout,
    executable,
    modular,
    validate,
    strict_validation,
    quality_gates,
):
    """Run an OrcaWave diffraction analysis from a DiffractionSpec YAML.

    SPEC_PATH: Path to a spec.yml file conforming to DiffractionSpec schema.

    Example:\n
        diffraction run-orcawave analysis.yml --dry-run\n
        diffraction run-orcawave analysis.yml -o ./results --timeout 3600
    """
    from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (
        OrcaWaveRunner,
        RunConfig,
    )

    click.echo("=" * 80)
    click.echo("OrcaWave Runner")
    click.echo("=" * 80)
    click.echo(f"Spec file  : {spec_path}")
    click.echo(f"Output     : {output}")
    click.echo(f"Dry run    : {dry_run}")
    click.echo(f"Timeout    : {timeout}s")
    click.echo(f"Executable : {executable or 'auto-detect'}")
    click.echo(f"Modular    : {modular}")
    click.echo(f"Validate   : {validate}")
    click.echo(f"Strict     : {strict_validation}")
    click.echo()

    try:
        from digitalmodel.hydrodynamics.diffraction.input_schemas import (
            DiffractionSpec,
        )

        spec = DiffractionSpec.from_yaml(Path(spec_path))
        config = RunConfig(
            executable_path=Path(executable) if executable else None,
            output_dir=Path(output),
            dry_run=dry_run,
            timeout_seconds=timeout,
            generate_modular=modular,
            validate_outputs=validate,
            validation_strict=strict_validation,
            quality_gates=quality_gates,
        )
        runner = OrcaWaveRunner(config)
        result = runner.run(spec, spec_path=Path(spec_path))

        click.echo(click.style(f"[{result.status.value.upper()}]", fg="green" if result.status.value in ("completed", "dry_run") else "red"))
        click.echo(f"  Input file : {result.input_file}")
        click.echo(f"  Output dir : {result.output_dir}")
        if result.modular_files:
            click.echo(f"  Modular    : {len(result.modular_files)} section files")
        if result.mesh_files:
            click.echo(f"  Mesh files : {len(result.mesh_files)} copied")
        for warning in getattr(result, "quality_warnings", []):
            click.echo(click.style(f"  [QUALITY] {warning}", fg="yellow"))
        if result.duration_seconds is not None:
            click.echo(f"  Duration   : {result.duration_seconds:.2f}s")
        _echo_validation_block(result)
        if result.error_message:
            click.echo(click.style(f"  Error      : {result.error_message}", fg="red"))
        # A failed run must fail the command for scripting/CI callers (#740)
        if str(getattr(result.status, "value", result.status)).lower() == "failed":
            sys.exit(1)

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {e}", fg="red", bold=True))
        sys.exit(1)


# ---------------------------------------------------------------------------
# WRK-025: AQWA runner command
# ---------------------------------------------------------------------------


@cli.command("run-aqwa")
@click.argument("spec_path", type=click.Path(exists=True))
@click.option(
    "--output",
    "-o",
    type=click.Path(),
    default="output",
    help="Output directory (default: output)",
)
@click.option(
    "--dry-run",
    is_flag=True,
    default=False,
    help="Generate files only; do not invoke the solver.",
)
@click.option(
    "--timeout",
    "-t",
    type=int,
    default=7200,
    help="Solver timeout in seconds (default: 7200)",
)
@click.option(
    "--executable",
    type=click.Path(),
    default=None,
    help="Explicit path to AQWA executable.",
)
@click.option(
    "--nowind/--no-nowind",
    default=True,
    help="Pass /nowind flag for headless mode (default: --nowind)",
)
@click.option(
    "--validate/--no-validate",
    default=True,
    help="Validate diffraction results after a successful run (default: --validate)",
)
@click.option(
    "--strict-validation/--no-strict-validation",
    default=False,
    help=(
        "Treat a FAIL/ERROR validation verdict as a run failure "
        "(default: --no-strict-validation)"
    ),
)
def run_aqwa_cmd(
    spec_path,
    output,
    dry_run,
    timeout,
    executable,
    nowind,
    validate,
    strict_validation,
):
    """Run an AQWA diffraction analysis from a DiffractionSpec YAML.

    SPEC_PATH: Path to a spec.yml file conforming to DiffractionSpec schema.

    Example:\n
        diffraction run-aqwa analysis.yml --dry-run\n
        diffraction run-aqwa analysis.yml -o ./results --timeout 3600
    """
    from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
        AQWARunner,
        AQWARunConfig,
    )

    click.echo("=" * 80)
    click.echo("AQWA Runner")
    click.echo("=" * 80)
    click.echo(f"Spec file  : {spec_path}")
    click.echo(f"Output     : {output}")
    click.echo(f"Dry run    : {dry_run}")
    click.echo(f"Timeout    : {timeout}s")
    click.echo(f"Executable : {executable or 'auto-detect'}")
    click.echo(f"Nowind     : {nowind}")
    click.echo(f"Validate   : {validate}")
    click.echo(f"Strict     : {strict_validation}")
    click.echo()

    try:
        from digitalmodel.hydrodynamics.diffraction.input_schemas import (
            DiffractionSpec,
        )

        spec = DiffractionSpec.from_yaml(Path(spec_path))
        config = AQWARunConfig(
            executable_path=Path(executable) if executable else None,
            output_dir=Path(output),
            dry_run=dry_run,
            timeout_seconds=timeout,
            nowind=nowind,
            validate_outputs=validate,
            validation_strict=strict_validation,
        )
        runner = AQWARunner(config)
        result = runner.run(spec, spec_path=Path(spec_path))

        status_color = "green" if result.status.value in ("completed", "dry_run") else "red"
        click.echo(click.style(f"[{result.status.value.upper()}]", fg=status_color))
        click.echo(f"  Input file : {result.input_file}")
        click.echo(f"  Output dir : {result.output_dir}")
        if result.mesh_files:
            click.echo(f"  Mesh files : {len(result.mesh_files)} copied")
        for warning in getattr(result, "quality_warnings", []):
            click.echo(click.style(f"  [QUALITY] {warning}", fg="yellow"))
        if result.lis_file:
            click.echo(f"  LIS file   : {result.lis_file}")
        if result.ah1_file:
            click.echo(f"  AH1 file   : {result.ah1_file}")
        if result.log_file:
            click.echo(f"  Log        : {result.log_file}")
        if result.duration_seconds is not None:
            click.echo(f"  Duration   : {result.duration_seconds:.2f}s")
        _echo_validation_block(result)
        if result.error_message:
            click.echo(click.style(f"  Error      : {result.error_message}", fg="red"))
        # A failed run must fail the command for scripting/CI callers (#740)
        if str(getattr(result.status, "value", result.status)).lower() == "failed":
            sys.exit(1)

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {e}", fg="red", bold=True))
        sys.exit(1)


# ---------------------------------------------------------------------------
# WRK-027: AQWA batch runner command
# ---------------------------------------------------------------------------


@cli.command("batch-aqwa")
@click.argument("config_path", type=click.Path(exists=True))
@click.option(
    "--output",
    "-o",
    type=click.Path(),
    default=None,
    help="Override base output directory.",
)
@click.option(
    "--mode",
    type=click.Choice(["sequential", "parallel"], case_sensitive=False),
    default=None,
    help="Execution mode (default: from config or sequential).",
)
@click.option(
    "--dry-run",
    is_flag=True,
    default=False,
    help="Run all jobs in dry-run mode.",
)
@click.option(
    "--max-workers",
    "-w",
    type=int,
    default=None,
    help="Max parallel workers (default: from config or 4).",
)
def batch_aqwa_cmd(config_path, output, mode, dry_run, max_workers):
    """Run AQWA batch analysis from a YAML configuration file.

    CONFIG_PATH: Path to a batch configuration YAML file.

    Example:\n
        diffraction batch-aqwa batch.yml --dry-run\n
        diffraction batch-aqwa batch.yml --mode parallel --max-workers 8
    """
    from digitalmodel.hydrodynamics.diffraction.aqwa_batch_runner import (
        AQWABatchConfig,
        AQWABatchRunner,
        AQWAExecutionMode,
    )

    click.echo("=" * 80)
    click.echo("AQWA Batch Runner")
    click.echo("=" * 80)
    click.echo(f"Config     : {config_path}")
    click.echo(f"Output     : {output or 'from config'}")
    click.echo(f"Mode       : {mode or 'from config'}")
    click.echo(f"Dry run    : {dry_run}")
    click.echo(f"Workers    : {max_workers or 'from config'}")
    click.echo()

    try:
        cfg = AQWABatchConfig.from_yaml(Path(config_path))

        if output:
            cfg.base_output_dir = Path(output)
        if mode:
            cfg.execution_mode = AQWAExecutionMode(mode)
        if max_workers:
            cfg.max_workers = max_workers
        if dry_run:
            for job in cfg.jobs:
                job.dry_run = True
            cfg.run_config.dry_run = True

        runner = AQWABatchRunner(cfg)
        report = runner.run()

        click.echo("\n" + "=" * 80)
        click.echo("Batch Results")
        click.echo("=" * 80)
        click.echo(f"Total jobs  : {report.total_jobs}")
        click.echo(click.style(f"Successful  : {report.successful}", fg="green"))
        if report.failed > 0:
            click.echo(click.style(f"Failed      : {report.failed}", fg="red"))
        if report.skipped > 0:
            click.echo(f"Skipped     : {report.skipped}")
        click.echo(f"Duration    : {report.total_duration:.2f}s")

        # Export report
        report_path = cfg.base_output_dir / "batch_report.json"
        runner.export_report(report, report_path)
        click.echo(f"Report      : {report_path}")
        if report.failed:
            sys.exit(1)

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {e}", fg="red", bold=True))
        sys.exit(1)


# ---------------------------------------------------------------------------
# WRK-030: Batch runner + RAO plotter commands
# ---------------------------------------------------------------------------


@cli.command("batch-orcawave")
@click.argument("config_path", type=click.Path(exists=True))
@click.option(
    "--output",
    "-o",
    type=click.Path(),
    default=None,
    help="Override base output directory.",
)
@click.option(
    "--mode",
    type=click.Choice(["sequential", "parallel"], case_sensitive=False),
    default=None,
    help="Execution mode (default: from config or sequential).",
)
@click.option(
    "--dry-run",
    is_flag=True,
    default=False,
    help="Run all jobs in dry-run mode.",
)
@click.option(
    "--max-workers",
    "-w",
    type=int,
    default=None,
    help="Max parallel workers (default: from config or 4).",
)
def batch_orcawave_cmd(config_path, output, mode, dry_run, max_workers):
    """Run OrcaWave batch analysis from a YAML configuration file.

    CONFIG_PATH: Path to a batch configuration YAML file.

    Example:\n
        diffraction batch-orcawave batch.yml --dry-run\n
        diffraction batch-orcawave batch.yml --mode parallel --max-workers 8
    """
    from digitalmodel.hydrodynamics.diffraction.orcawave_batch_runner import (
        OrcaWaveBatchConfig,
        OrcaWaveBatchRunner,
        ExecutionMode,
    )

    click.echo("=" * 80)
    click.echo("OrcaWave Batch Runner")
    click.echo("=" * 80)
    click.echo(f"Config     : {config_path}")
    click.echo(f"Output     : {output or 'from config'}")
    click.echo(f"Mode       : {mode or 'from config'}")
    click.echo(f"Dry run    : {dry_run}")
    click.echo(f"Workers    : {max_workers or 'from config'}")
    click.echo()

    try:
        cfg = OrcaWaveBatchConfig.from_yaml(Path(config_path))

        if output:
            cfg.base_output_dir = Path(output)
        if mode:
            cfg.execution_mode = ExecutionMode(mode)
        if max_workers:
            cfg.max_workers = max_workers
        if dry_run:
            for job in cfg.jobs:
                job.dry_run = True
            cfg.run_config.dry_run = True

        runner = OrcaWaveBatchRunner(cfg)
        report = runner.run()

        click.echo("\n" + "=" * 80)
        click.echo("Batch Results")
        click.echo("=" * 80)
        click.echo(f"Total jobs  : {report.total_jobs}")
        click.echo(click.style(f"Successful  : {report.successful}", fg="green"))
        if report.failed > 0:
            click.echo(click.style(f"Failed      : {report.failed}", fg="red"))
        if report.skipped > 0:
            click.echo(f"Skipped     : {report.skipped}")
        click.echo(f"Duration    : {report.total_duration:.2f}s")

        # Export report
        report_path = cfg.base_output_dir / "batch_report.json"
        runner.export_report(report, report_path)
        click.echo(f"Report      : {report_path}")
        if report.failed:
            sys.exit(1)

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {e}", fg="red", bold=True))
        sys.exit(1)


@cli.command("plot-raos")
@click.argument("model_file", type=click.Path(exists=True))
@click.option(
    "--water-depth",
    "-d",
    type=float,
    required=True,
    help="Water depth in metres.",
)
@click.option(
    "--vessel-name",
    "-v",
    type=str,
    default=None,
    help="Vessel name (auto-detect if not specified).",
)
@click.option(
    "--output",
    "-o",
    type=click.Path(),
    default="plots",
    help="Output directory for HTML plots (default: plots).",
)
@click.option(
    "--x-axis",
    type=click.Choice(["period", "frequency"], case_sensitive=False),
    default="period",
    help="X-axis type (default: period).",
)
@click.option(
    "--headings",
    type=str,
    default=None,
    help="Comma-separated heading angles to plot, e.g. '0,45,90'.",
)
def plot_raos_cmd(model_file, water_depth, vessel_name, output, x_axis, headings):
    """Generate interactive RAO plots from an OrcaFlex model file.

    MODEL_FILE: Path to an OrcaFlex model file (.sim or .dat).

    Example:\n
        diffraction plot-raos model.sim -d 100\n
        diffraction plot-raos model.sim -d 100 --x-axis frequency --headings 0,45,90
    """
    converter_class = _orcawave_converter()
    if converter_class is None:
        click.echo(click.style(
            "[ERROR] OrcFxAPI not available. Install OrcaFlex with Python API.",
            fg="red", bold=True,
        ))
        sys.exit(1)

    click.echo("=" * 80)
    click.echo("RAO Plotter")
    click.echo("=" * 80)
    click.echo(f"Model file  : {model_file}")
    click.echo(f"Water depth : {water_depth} m")
    click.echo(f"Vessel      : {vessel_name or 'auto-detect'}")
    click.echo(f"Output      : {output}")
    click.echo(f"X-axis      : {x_axis}")
    click.echo(f"Headings    : {headings or 'all'}")
    click.echo()

    try:
        from digitalmodel.hydrodynamics.diffraction.rao_plotter import RAOPlotter

        converter = converter_class(
            model_file=Path(model_file),
            vessel_name=vessel_name,
        )
        results = converter.convert_to_unified_schema(water_depth=water_depth)
        click.echo(click.style(
            f"[OK] Loaded results for {results.vessel_name}", fg="green",
        ))

        heading_list = None
        if headings:
            heading_list = [float(h.strip()) for h in headings.split(",")]

        plotter = RAOPlotter(results, Path(output), x_axis=x_axis)
        paths = plotter.plot_all() if heading_list is None else [
            plotter.plot_amplitude(headings=heading_list),
            plotter.plot_phase(headings=heading_list),
            plotter.plot_combined(headings=heading_list),
        ]

        click.echo(click.style(f"\n[OK] Generated {len(paths)} plots:", fg="green"))
        for p in paths:
            click.echo(f"  - {p}")

    except Exception as e:
        click.echo(click.style(f"\n[ERROR] {e}", fg="red", bold=True))
        sys.exit(1)


# WRK-031: Multi-solver benchmark command
from digitalmodel.hydrodynamics.diffraction.benchmark_runner import benchmark_solvers_cmd
cli.add_command(benchmark_solvers_cmd)


# ---------------------------------------------------------------------------
# WRK-5091: mesh-build — generate panel meshes from geometry specs
# ---------------------------------------------------------------------------


@cli.command("mesh-build")
@click.argument("spec_file", type=click.Path(exists=True))
@click.option(
    "--output", "-o", type=click.Path(), default="./mesh_output",
    help="Output directory (default: ./mesh_output)",
)
@click.option(
    "--formats", "-f", multiple=True,
    type=click.Choice(["gdf", "dat", "msh"], case_sensitive=False),
    default=["gdf", "dat", "msh"],
    help="Output format(s). Repeat -f for multiple (default: all three).",
)
@click.option("--stem", type=str, default=None, help="Output filename stem (default: geometry type)")
@click.option("--dry-run/--no-dry-run", default=False, help="Validate spec only, skip mesh generation")
def mesh_build(spec_file, output, formats, stem, dry_run):
    """Generate panel meshes from a geometry spec YAML file.

    Reads SPEC_FILE (YAML with geometry_type, dimensions, mesh_size)
    and generates mesh files in GDF (OrcaWave/WAMIT), DAT (AQWA),
    and/or MSH v2.2 (BEMRosetta/Nemoh) formats.
    """
    import yaml

    try:
        spec_path = Path(spec_file)
        with open(spec_path) as f:
            spec_data = yaml.safe_load(f)

        from digitalmodel.hydrodynamics.diffraction.gmsh_mesh_builder import (
            GmshMeshBuilder,
            GmshMeshSpec,
            GMSH_AVAILABLE,
        )

        if not GMSH_AVAILABLE:
            click.echo("Error: gmsh Python package not installed. Install: pip install gmsh", err=True)
            sys.exit(1)

        spec = GmshMeshSpec.from_dict(spec_data)
        spec.validate_for_geometry()

        if dry_run:
            click.echo(f"Dry run: spec valid — {spec.geometry_type} ({spec.mesh_size}m mesh)")
            fmt_str = ", ".join(formats); click.echo(f"  Formats: {fmt_str}")
            click.echo(f"  Output: {output}")
            return

        builder = GmshMeshBuilder()
        output_dir = Path(output)
        result = builder.build(spec, output_dir=output_dir, formats=list(formats), output_stem=stem)

        click.echo(f"Mesh generated: {result.geometry_type}")
        click.echo(f"  Panels: {result.n_panels}, Nodes: {result.n_nodes}")
        for fmt, path in result.output_files.items():
            click.echo(f"  {fmt}: {path}")

    except Exception as e:
        click.echo(f"Error: {e}", err=True)
        sys.exit(1)


if __name__ == '__main__':
    cli()
