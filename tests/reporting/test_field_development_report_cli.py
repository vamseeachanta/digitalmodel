# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Rebuild the two field reports from outside the checkout, including their styles."""

import json
import os
from pathlib import Path
import subprocess
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]


@pytest.mark.parametrize("module", ["stranded_barrels", "water_production"])
def test_cli_rebuild_matches_committed_bytes(module, tmp_path):
    report = f"field_development_{module}"
    expected = ROOT / "docs/reports/modules" / report
    script = ROOT / "scripts/reports" / f"build_{report}_module_report.py"
    output = tmp_path / report
    subprocess.run(
        [sys.executable, str(script), "--output-dir", report],
        cwd=tmp_path,
        env={**os.environ, "PYTHONPATH": str(ROOT / "src")},
        check=True,
    )

    manifest = json.loads((output / "manifest.json").read_bytes())
    assert "docs/api/_assets/brand.css" in manifest["sources"]
    assert "docs/api/cfd/turbulent-flat-plate-verification.html" in manifest["sources"]
    names = {"README.md", "index.html", "results.json", "changes.json", "manifest.json"}
    assert {path.name for path in output.iterdir()} == names
    for name in sorted(names):
        assert (output / name).read_bytes() == (expected / name).read_bytes(), name
