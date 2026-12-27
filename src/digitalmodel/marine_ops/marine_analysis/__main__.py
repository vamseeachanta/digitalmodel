"""CLI Entry Point for Marine Analysis Module.

This module provides command-line interface for running marine analysis tools.

Usage:
    python -m digitalmodel.marine_ops.marine_analysis <command> [options]

Commands:
    profile         Run performance profiling
    extract         Extract data from various sources
    validate        Run validation tests
    visualize       Generate visualizations
    analyze         Run general analysis

Examples:
    python -m digitalmodel.marine_ops.marine_analysis profile --module wave_spectra
    python -m digitalmodel.marine_ops.marine_analysis extract --type ocimf --input book.xlsm
    python -m digitalmodel.marine_ops.marine_analysis validate --phase 2
    python -m digitalmodel.marine_ops.marine_analysis visualize --type integration
    python -m digitalmodel.marine_ops.marine_analysis analyze --input book.xlsx
"""

import sys
import argparse
import operator
import numbers
from pathlib import Path


PROFILE_MODULES = ['all', 'wave_spectra', 'ocimf', 'catenary', 'hydro']


def _profile(args):
    from .profiling import profile_modules
    profile_modules.main(['--module', args.module, '--output', args.output])
    return 0


def _status(code):
    """0 only for an explicit integer 0 (NumPy integers too); anything else is 1."""
    if isinstance(code, bool) or not isinstance(code, numbers.Integral):
        return 1
    try:
        return 0 if operator.index(code) == 0 else 1
    except TypeError:  # NumPy durations register as Integral but lack an integer index.
        return 1


def _extract(args):
    if args.type == 'ocimf':
        from .extraction import extract_ocimf
        extract_ocimf.extract_ocimf_database(
            args.input, str(Path(args.output) / 'ocimf_database.csv'))
        return 0
    if args.type == 'hydro':
        from .extraction import extract_hydro
        # --no-sample: an unreadable workbook fails, never becomes sample data.
        return _status(extract_hydro.main(
            ['--excel', args.input, '--output', args.output, '--no-sample']))
    from .extraction import extract_mooring
    return _status(extract_mooring.main(excel_path=args.input,
                                        output_dir=args.output))


def _validate(args):
    from .validation import validate_phase2
    return _status(validate_phase2.main(['--output', args.output]))


def _visualize(args):
    if args.type == 'integration':
        from .visualization import integration_charts
        integration_charts.main(output_dir=args.output)
    elif args.type == 'ocimf':
        from .visualization import ocimf_charts
        ocimf_charts.main(csv_file=args.input, output_dir=args.output)
    else:
        from .profiling import performance_charts
        performance_charts.main(['--input', args.input, '--output', args.output])
    return 0


def _analyze(args):
    from .analysis import excel_analyzer
    # The analyzer writes <filename>_analysis.json beside the workbook.
    return 0 if excel_analyzer.analyze_excel_file(args.input) is not None else 1


COMMANDS = {
    'profile': _profile,
    'extract': _extract,
    'validate': _validate,
    'visualize': _visualize,
    'analyze': _analyze,
}


def main(argv=None):
    """Main CLI entry point.

    Returns 0 on success, 1 when the command fails and 2 for a usage error
    (missing input file, or ``--input`` absent where the command needs it).
    """
    parser = argparse.ArgumentParser(
        prog='python -m digitalmodel.marine_ops.marine_analysis',
        description='Marine Analysis Module CLI',
        epilog='For detailed help on each command, use: <command> --help'
    )

    subparsers = parser.add_subparsers(dest='command', help='Available commands')

    profile_parser = subparsers.add_parser('profile', help='Run performance profiling')
    profile_parser.add_argument('--module', choices=PROFILE_MODULES, default='all',
                                help='Module to profile (default: all)')
    profile_parser.add_argument('--output', type=str, default='tests/outputs/profiling',
                                help='Output directory for profiling results')

    extract_parser = subparsers.add_parser('extract', help='Extract data from sources')
    extract_parser.add_argument('--type', type=str, required=True,
                                choices=['ocimf', 'hydro', 'mooring'],
                                help='Type of data to extract')
    extract_parser.add_argument('--input', type=str, required=True,
                                help='Input Excel workbook')
    extract_parser.add_argument('--output', type=str, default='tests/outputs/extraction',
                                help='Output directory for extracted data')

    validate_parser = subparsers.add_parser('validate', help='Run validation tests')
    validate_parser.add_argument('--phase', type=int, choices=[2], default=2,
                                 help='Phase to validate; only 2 has a suite (default: 2)')
    validate_parser.add_argument('--output', type=str, default='tests/outputs/validation',
                                 help='Output directory for validation results')

    viz_parser = subparsers.add_parser('visualize', help='Generate visualizations')
    viz_parser.add_argument('--type', type=str, required=True,
                            choices=['integration', 'ocimf', 'performance'],
                            help='Type of visualization to generate')
    viz_parser.add_argument('--input', type=str, default=None,
                            help='ocimf: database CSV (optional); performance: '
                                 'metrics JSON (required); integration: unused')
    viz_parser.add_argument('--output', type=str, default='tests/outputs/visualization',
                            help='Output directory for charts')

    analyze_parser = subparsers.add_parser('analyze', help='Analyze an Excel workbook')
    analyze_parser.add_argument('--input', type=str, required=True,
                                help='Excel workbook; the JSON report is written beside it')

    args = parser.parse_args(argv)

    if not args.command:
        parser.print_help()
        return 1

    if args.command == 'visualize' and args.type == 'performance' and not args.input:
        print("error: visualize --type performance needs --input", file=sys.stderr)
        return 2
    used_input = getattr(args, 'input', None)
    if args.command == 'visualize' and args.type == 'integration':
        used_input = None
    # An empty string or a folder is not an input file (exit 2, not "not given").
    if used_input is not None and not Path(used_input).is_file():
        print(f"error: input not found: {used_input}", file=sys.stderr)
        return 2

    try:
        return COMMANDS[args.command](args)
    except Exception as e:
        print(f"Error executing command '{args.command}': {e}", file=sys.stderr)
        import traceback
        traceback.print_exc()
        return 1


if __name__ == '__main__':
    sys.exit(main())
