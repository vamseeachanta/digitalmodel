# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Pin what importing process_diagrams loads, so the package text cannot drift.

The package docstring and the module report (section 2) say the package uses
the standard library plus NumPy, which digitalmodel.common.validate loads for
the tag input checks, and no plotting or CAD library (#8459, #8505).
"""
import json
import os
import subprocess
import sys
from pathlib import Path

import digitalmodel.process_diagrams as pd

ROOT = Path(__file__).resolve().parents[2]
PROBE = (
    "import json, sys\n"
    "import digitalmodel.process_diagrams\n"
    "print(json.dumps(sorted({m.split('.')[0] for m in sys.modules})))\n"
)


def loaded_top_level_modules():
    env = dict(os.environ)
    env["PYTHONPATH"] = os.pathsep.join(
        [str(ROOT / "src")] + [p for p in [env.get("PYTHONPATH")] if p])
    out = subprocess.run([sys.executable, "-c", PROBE], check=True,
                         capture_output=True, text=True, cwd=ROOT, env=env)
    return set(json.loads(out.stdout.strip().splitlines()[-1]))


def test_import_loads_numpy_and_no_plotting_or_cad_library():
    loaded = loaded_top_level_modules()
    assert "numpy" in loaded
    assert not loaded & {"matplotlib", "plotly", "cadquery", "OCP", "ezdxf", "pandas"}


def test_docstring_names_numpy():
    assert "Standard library plus NumPy" in pd.__doc__
    assert "Pure standard library" not in pd.__doc__


def test_report_section_2_names_numpy():
    html = (ROOT / "docs/reports/modules/process_diagrams/index.html").read_text(encoding="utf-8")
    assert "standard library plus NumPy" in html
    assert "standard library only" not in html
