"""
Validate CALM Buoy OrcaFlex modular YAML files.

Usage:
    python scripts/validate_calm_buoy_files.py FILE [FILE ...] [--skip-orcaflex]

Exit status (as the package CLI, #4955):
    0  every file passed (warnings allowed)
    1  a file failed, or nothing was validated
    2  no file failed but a level was not checked for at least one file
       (INCOMPLETE); the unchecked levels are named in the output.
"""

import argparse
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent.parent / "src"))

from digitalmodel.solvers.orcaflex.modular_input_validation import (  # noqa: E402
    ModularInputValidator,
    ValidationConfig,
    ValidationStatus,
)

EXIT_PASS = 0
EXIT_FAIL = 1
EXIT_INCOMPLETE = 2
CHECKED_OK = (ValidationStatus.PASS, ValidationStatus.WARN)


def unchecked_report(results):
    """One line per file with a level that gave no verdict, naming the levels."""
    lines = []
    for result in results:
        if result.overall_status in CHECKED_OK:
            continue
        levels = list(result.levels_not_checked)
        if not levels and result.overall_status == ValidationStatus.FAIL:
            continue
        names = ", ".join(str(level) for level in levels) or "1, 2, 3"
        verdict = result.verdict or result.overall_status.value.upper()
        lines.append(f"{Path(result.file_path).name}: level(s) {names} not checked - {verdict}")
    return lines


def exit_status(results):
    """0 only when every file passed; 1 on any failure; 2 when not fully checked."""
    if not results:
        return EXIT_FAIL
    if any(r.overall_status == ValidationStatus.FAIL for r in results):
        return EXIT_FAIL
    if any(r.overall_status not in CHECKED_OK for r in results):
        return EXIT_INCOMPLETE
    return EXIT_PASS


def build_parser(skip_orcaflex_default=False):
    parser = argparse.ArgumentParser(description=__doc__.strip().splitlines()[0])
    parser.add_argument("files", nargs="*", type=Path, help="OrcaFlex modular YAML files")
    parser.add_argument(
        "--skip-orcaflex", action="store_true", default=skip_orcaflex_default,
        help="do not run level 2 (OrcaFlex API); files are then reported INCOMPLETE",
    )
    parser.add_argument("--data-dir", type=Path, default=Path("data"),
                        help="CALM buoy reference data folder (default: data)")
    parser.add_argument("--reports-dir", type=Path,
                        default=Path("reports/validation/calm_buoy"),
                        help="report folder (default: reports/validation/calm_buoy)")
    return parser


def print_details(results):
    print()
    print("DETAILED RESULTS:")
    print()
    for result in results:
        print(f"File: {result.file_path.name}")
        print(f"  Status: {result.overall_status.value}")
        if result.verdict:
            print(f"  Verdict: {result.verdict}")
        print(f"  Validation time: {result.validation_time_seconds:.2f}s")

        if result.level_1:
            print(f"  Level 1: {result.level_1.status.value}")
            print(f"    - YAML valid: {result.level_1.yaml_valid}")
            print(f"    - Includes resolved: {result.level_1.includes_resolved}")
            print(f"    - Total modules: {result.level_1.total_modules}")

        if result.level_2:
            print(f"  Level 2: {result.level_2.status.value}")
            print(f"    - OrcaFlex available: {result.level_2.orcaflex_available.value}")
            print(f"    - File loadable: {result.level_2.orcaflex_loadable}")
            if result.level_2.orcaflex_version:
                print(f"    - OrcaFlex version: {result.level_2.orcaflex_version}")

        if result.level_3:
            print(f"  Level 3: {result.level_3.status.value}")
            print(f"    - Parameters validated: {result.level_3.parameters_validated}")
            print(f"    - Critical issues: {result.level_3.critical_issues}")
            print(f"    - Warnings: {result.level_3.warnings}")

        print()


def main(argv=None, skip_orcaflex=False):
    """Validate the given CALM buoy YAML files and return the exit status."""
    parser = build_parser(skip_orcaflex_default=skip_orcaflex)
    args = parser.parse_args(argv)
    if not args.files:
        parser.error("no input files given; pass the OrcaFlex modular YAML files to validate")
    missing = [f for f in args.files if not f.is_file()]
    if missing:
        for path in missing:
            print(f"Input file not found: {path}", file=sys.stderr)
        return EXIT_FAIL

    config = ValidationConfig(
        tolerance_percent=10.0,
        enable_orcaflex=not args.skip_orcaflex,
        calm_buoy_data_dir=args.data_dir,
        reports_dir=args.reports_dir,
        skip_levels=[2] if args.skip_orcaflex else [],
        generate_reports=True,
        report_formats=['console', 'csv', 'markdown', 'html'],
        enable_color=True
    )

    validator = ModularInputValidator(config)

    print("=" * 80)
    print("Starting CALM Buoy Validation")
    print("=" * 80)
    print(f"Files to validate: {len(args.files)}")
    for f in args.files:
        print(f"  - {f}")
    if args.skip_orcaflex:
        print("Level 2 (OrcaFlex API) is skipped: no file can be reported as passed.")
    print()

    results = validator.validate_files(args.files)
    validator.generate_reports(results)
    summary = validator.get_validation_summary(results)

    print()
    print("=" * 80)
    print("VALIDATION SUMMARY")
    print("=" * 80)
    print(f"Total files: {summary['total_files']}")
    print(f"Passed: {summary['passed']}")
    print(f"Warnings: {summary['warnings']}")
    print(f"Failed: {summary['failed']}")
    print(f"Incomplete (levels not checked): {summary['incomplete']}")
    print(f"Pass rate: {summary['pass_rate']:.1f}%")
    print()
    print(f"Total issues: {summary['total_issues']}")
    print(f"Critical issues: {summary['critical_issues']}")
    print(f"Warning issues: {summary['warning_issues']}")
    print("=" * 80)

    print_details(results)

    status = exit_status(results)
    if status == EXIT_FAIL:
        print("VALIDATION FAILED" if results else "NOTHING WAS VALIDATED")
    elif status == EXIT_INCOMPLETE:
        print("VALIDATION INCOMPLETE: some levels were not checked")
    else:
        print("VALIDATION PASSED")
    for line in unchecked_report(results):
        print(f"  {line}")
    return status


if __name__ == '__main__':
    sys.exit(main())
