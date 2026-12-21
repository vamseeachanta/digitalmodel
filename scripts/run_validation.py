#!/usr/bin/env python
"""Validate CALM Buoy YAML files without the OrcaFlex API (level 2 skipped).

Usage:
    python scripts/run_validation.py FILE [FILE ...]

Level 2 never runs here, so a file is at best INCOMPLETE and the script exits
2, naming the unchecked levels; 1 means a file failed or nothing was given.
Use scripts/validate_calm_buoy_files.py where OrcaFlex is installed.
"""

import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from validate_calm_buoy_files import main as validate_main  # noqa: E402


def main(argv=None):
    """Run CALM buoy validation with level 2 (OrcaFlex API) skipped."""
    return validate_main(argv, skip_orcaflex=True)


if __name__ == '__main__':
    sys.exit(main())
