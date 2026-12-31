"""Cross-check the Eca-Hoekstra least-squares grid uncertainty against cfdverify.

Runs scripts/oss_pilots/openfoam_cfdverify_eh_crosscheck.py, which compares
digitalmodel.verification_uncertainty.least_squares_uncertainty with the optional
cfdverify 0.0.3 package (MIT) on the ITTC JBC/KCS families, the committed
five-grid sloshing record and two manufactured families. Without cfdverify it
prints the repository values only. Issue #9688.

    uv pip install cfdverify==0.0.3
    PYTHONPATH=src python scripts/reusable/cfdverify_eh_crosscheck.py [--json]
"""

import runpy
import sys
from pathlib import Path

PILOT = Path(__file__).resolve().parents[1] / "oss_pilots/openfoam_cfdverify_eh_crosscheck.py"


def main(argv=None):
    return runpy.run_path(str(PILOT), run_name="pilot")["main"](argv)


if __name__ == "__main__":
    sys.exit(main())
