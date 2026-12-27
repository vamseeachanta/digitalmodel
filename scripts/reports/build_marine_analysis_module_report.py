"""Compatibility entry point for the marine_analysis module report."""

from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
from scripts.reusable.report_from_config import Report, kit, main  # noqa: E402,F401

CONFIG = ROOT / "examples/reporting/modules/marine_analysis.yaml"
report = Report(CONFIG)
SPEC = report.spec


def calculate(scratch):
    """Run the configured report; a top-level def so oracle_tests can resolve it."""
    return report.calculate(scratch)


def build(scratch, output_dir):
    report.write(calculate(scratch), output_dir)


if __name__ == "__main__":
    main(config=CONFIG)
