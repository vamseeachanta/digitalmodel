"""CLI Entry Point for Marine Analysis Module.

This module provides command-line interface for running marine analysis tools.

Usage:
    python -m digitalmodel.marine_ops.marine_analysis <command> [options]

Commands:
    profile         Run performance profiling
    extract         Extract data from an Excel workbook
    validate        Run the Phase 2 validation suite
    visualize       Generate visualizations
    analyze         Describe the structure of an Excel workbook

Examples:
    python -m digitalmodel.marine_ops.marine_analysis profile --module wave_spectra
    python -m digitalmodel.marine_ops.marine_analysis extract --type ocimf --input data.xlsm
    python -m digitalmodel.marine_ops.marine_analysis validate --phase 2
    python -m digitalmodel.marine_ops.marine_analysis visualize --type integration

Each command calls the module functions with keyword arguments (#6474). The
earlier version passed an argument list to ``main()`` functions that take
none, so every command raised ``TypeError``.
"""

import argparse
import json
import sys
from pathlib import Path

PROFILE_MODULES = ("all", "wave_spectra", "ocimf", "catenary", "hydro")

# PerformanceProfiler method for each single-module profile run.
_PROFILE_METHODS = {
    "wave_spectra": "profile_wave_spectrum",
    "ocimf": "profile_ocimf_lookup",
    "catenary": "profile_catenary_solver",
    "hydro": "profile_hydro_interpolation",
}

# Output CSV names written by ``extract --type mooring``.
MOORING_FILES = {
    "chain": "chain_properties.csv",
    "wire": "wire_properties.csv",
    "line": "line_properties.csv",
}


def build_parser() -> argparse.ArgumentParser:
    """Return the argument parser for the marine analysis CLI."""
    parser = argparse.ArgumentParser(
        prog="python -m digitalmodel.marine_ops.marine_analysis",
        description="Marine Analysis Module CLI",
        epilog="For detailed help on each command, use: <command> --help",
    )

    subparsers = parser.add_subparsers(dest="command", help="Available commands")

    profile_parser = subparsers.add_parser("profile", help="Run performance profiling")
    profile_parser.add_argument(
        "--module", choices=PROFILE_MODULES, default="all",
        help="Module to profile (default: all)",
    )
    profile_parser.add_argument(
        "--output", type=str, default="tests/outputs/profiling",
        help="Output directory for profiling results",
    )

    extract_parser = subparsers.add_parser(
        "extract", help="Extract data from an Excel workbook",
    )
    extract_parser.add_argument(
        "--type", type=str, required=True, choices=["ocimf", "hydro", "mooring"],
        help="Type of data to extract",
    )
    extract_parser.add_argument(
        "--input", type=str, required=True,
        help="Excel workbook to read (ocimf: 'OCIMF (raw)' sheet; hydro: "
             "'Damping' sheet; mooring: chain, wire and line sheets)",
    )
    extract_parser.add_argument(
        "--output", type=str, default="tests/outputs/extraction",
        help="Output directory for extracted data",
    )

    validate_parser = subparsers.add_parser(
        "validate", help="Run the Phase 2 validation suite",
    )
    validate_parser.add_argument(
        "--phase", type=int, choices=[2], default=2,
        help="Phase to validate; only Phase 2 has a suite (default: 2)",
    )
    validate_parser.add_argument(
        "--output", type=str, default="tests/outputs/validation",
        help="Output directory for validation results",
    )

    viz_parser = subparsers.add_parser("visualize", help="Generate visualizations")
    viz_parser.add_argument(
        "--type", type=str, required=True,
        choices=["integration", "ocimf", "performance"],
        help="Type of visualization to generate",
    )
    viz_parser.add_argument(
        "--input", type=str, default=None,
        help="ocimf: OCIMF CSV (default: the packaged database); performance: "
             "metrics JSON from 'profile' (required); integration: not used",
    )
    viz_parser.add_argument(
        "--output", type=str, default="tests/outputs/visualization",
        help="Output directory for charts",
    )

    analyze_parser = subparsers.add_parser(
        "analyze",
        help="Describe the structure of an Excel workbook; the JSON report is "
             "written beside the workbook as <stem>_analysis.json",
    )
    analyze_parser.add_argument(
        "--input", type=str, required=True, help="Excel workbook to analyze",
    )

    return parser


def _require_file(parser: argparse.ArgumentParser, path: str, option: str) -> None:
    if not Path(path).is_file():
        parser.error(f"{option} file not found: {path}")


def _run_profile(args) -> int:
    from .profiling.profile_modules import PerformanceProfiler

    profiler = PerformanceProfiler(output_dir=args.output)
    if args.module == "all":
        profiler.run_all()
    else:
        getattr(profiler, _PROFILE_METHODS[args.module])()
        profiler.save_metrics()
    return 0


def _run_extract(args) -> int:
    output_dir = Path(args.output)
    if args.type == "ocimf":
        from .extraction.extract_ocimf import extract_ocimf_database

        output_dir.mkdir(parents=True, exist_ok=True)
        extract_ocimf_database(args.input, str(output_dir / "ocimf_database.csv"))
    elif args.type == "hydro":
        from .extraction.extract_hydro import HydrodynamicCoefficientExtractor

        extractor = HydrodynamicCoefficientExtractor(
            excel_path=args.input, output_dir=str(output_dir),
        )
        extractor.run_complete_extraction()
    else:
        from .extraction import extract_mooring

        output_dir.mkdir(parents=True, exist_ok=True)
        extract_mooring.extract_chain_database(
            args.input, output_dir / MOORING_FILES["chain"])
        extract_mooring.extract_wire_database(
            args.input, output_dir / MOORING_FILES["wire"])
        extract_mooring.extract_line_database(
            args.input, output_dir / MOORING_FILES["line"])
    return 0


def _run_validate(args) -> int:
    from .validation.validate_phase2 import Phase2Validator

    Phase2Validator(output_dir=args.output).run_complete_validation()
    return 0


def _run_visualize(args) -> int:
    if args.type == "integration":
        from .visualization.integration_charts import IntegrationChartGenerator

        generator = IntegrationChartGenerator(output_dir=args.output)
        generator.generate_all_charts()
        metrics_file = generator.data_dir / "generation_metrics.json"
        with open(metrics_file, "w", encoding="utf-8") as f:
            json.dump(generator.metrics, f, indent=2)
        print(f"\nMetrics saved to: {metrics_file}")
    elif args.type == "ocimf":
        from .visualization import ocimf_charts

        ocimf_charts.main(csv_file=args.input, output_dir=args.output)
    else:
        from .profiling.performance_charts import PerformanceVisualizer

        PerformanceVisualizer(args.input, args.output).generate_all_charts()
    return 0


def _run_analyze(args) -> int:
    from .analysis.excel_analyzer import analyze_excel_file

    # analyze_excel_file returns None after reporting its own error.
    return 0 if analyze_excel_file(args.input) is not None else 1


_RUNNERS = {
    "profile": _run_profile,
    "extract": _run_extract,
    "validate": _run_validate,
    "visualize": _run_visualize,
    "analyze": _run_analyze,
}


def main(argv=None) -> int:
    """Main CLI entry point; ``argv`` defaults to ``sys.argv[1:]``."""
    parser = build_parser()
    args = parser.parse_args(argv)

    if not args.command:
        parser.print_help()
        return 1

    # Input checks are usage errors (exit 2), raised before any import.
    if args.command in ("extract", "analyze"):
        _require_file(parser, args.input, "--input")
    elif args.command == "visualize":
        if args.type == "integration" and args.input is not None:
            parser.error("--input is not used by --type integration")
        if args.type == "performance" and args.input is None:
            parser.error("--type performance requires --input <metrics JSON>")
        if args.input is not None:
            _require_file(parser, args.input, "--input")

    try:
        return _RUNNERS[args.command](args)
    except Exception as e:
        print(f"Error executing command '{args.command}': {e}", file=sys.stderr)
        import traceback
        traceback.print_exc()
        return 1


if __name__ == "__main__":
    sys.exit(main())
